#include <algorithm>
#include <cstdio>
#include <cstring>
#include <exception>
#include <fstream>
#include <memory>
#include <string>
#include <unordered_map>
#include <unordered_set>
#include <vector>
#include "swipe_decoder/engine.hpp"
#include "swipe_decoder/itrie.h"
#include "swipe_decoder/layout.hpp"
#include "swipe_decoder/model_metadata.hpp"
#include "swipe_decoder/trie.hpp"
#include "swipe_decoder/unicode_case.hpp"

namespace sd = swipe_decoder;

namespace {

struct spelling {
    std::string text;
    float frequency;
};

}

struct chez_futo_swipe_dictionary {
    sd::Trie trie;
    std::unordered_map<std::string, std::vector<spelling>> spellings;
    ITrie itrie;

    explicit chez_futo_swipe_dictionary(const std::string &letters) : trie(letters) {}
};

struct candidate {
    std::vector<std::string> spellings;
    float score;
    float model_score;
    std::string letters;
};

struct chez_futo_swipe {
    sd::SwipeEngine engine;
    int decoder_key_count = 0;
    std::vector<candidate> candidates;
};

namespace {

struct failure {
    std::string message;
};

void report(char *message, int message_size, const std::string &text)
{
    snprintf(message, message_size, "%s", text.c_str());
}

const sd::TrieNode *node(void *dictionary, TrieId id)
{
    return static_cast<chez_futo_swipe_dictionary *>(dictionary)->trie.get_node(id);
}

int dictionary_letter_count(void *dictionary)
{
    return static_cast<chez_futo_swipe_dictionary *>(dictionary)->trie.num_chars();
}

TrieId dictionary_root(void *) { return 0; }

int dictionary_letter(void *dictionary, TrieId id) { return node(dictionary, id)->parent_char; }

uint32_t dictionary_child_count(void *dictionary, TrieId id)
{
    const sd::TrieNode *n = node(dictionary, id);
    uint32_t count = 0;
    for (int i = 0; i < sd::MAX_CHARS; i++)
        if (n->children[i] != 0) count++;
    return count;
}

TrieId dictionary_child(void *dictionary, TrieId id, uint32_t index)
{
    const sd::TrieNode *n = node(dictionary, id);
    uint32_t count = 0;
    for (int i = 0; i < sd::MAX_CHARS; i++) {
        if (n->children[i] != 0) {
            if (count == index) return n->children[i];
            count++;
        }
    }
    return 0;
}

bool dictionary_is_word(void *dictionary, TrieId id) { return node(dictionary, id)->is_word; }

float dictionary_frequency(void *dictionary, TrieId id) { return node(dictionary, id)->log_frequency; }

uint16_t dictionary_depth(void *dictionary, TrieId id) { return node(dictionary, id)->depth; }

// The built-in dictionary returns its letters through one static buffer;
// this one returns a spelling it owns, so dictionaries need no lock.
const char *dictionary_word(void *dictionary, TrieId id)
{
    auto *d = static_cast<chez_futo_swipe_dictionary *>(dictionary);
    return d->spellings.at(d->trie.reconstruct_word(id)).front().text.c_str();
}

void dictionary_end_search(void *) {}

const ITrieVTable dictionary_vtable = {
    dictionary_letter_count, dictionary_root, dictionary_letter, dictionary_child_count,
    dictionary_child, dictionary_is_word, dictionary_frequency, dictionary_depth,
    dictionary_word, dictionary_end_search,
};

// to_alpha_form counts every non-ASCII character as a letter, so the
// apostrophes swipe-library's own parser normalises would make a word
// untypeable: U+2018, U+2019, U+00B4 and the backtick.
std::string letters_of(const std::string &word)
{
    std::string plain;
    for (size_t i = 0; i < word.size();) {
        if (word.compare(i, 3, "\u2018") == 0 || word.compare(i, 3, "\u2019") == 0) {
            i += 3;
        } else if (word.compare(i, 2, "\u00b4") == 0) {
            i += 2;
        } else if (word[i] == '`') {
            i += 1;
        } else {
            plain += word[i++];
        }
    }
    return sd::to_alpha_form(plain);
}

void add_spelling(chez_futo_swipe_dictionary &d, const std::string &word, float frequency)
{
    std::string letters = letters_of(word);
    if (letters.empty()) return;
    auto &group = d.spellings[letters];
    for (auto &s : group) {
        if (s.text == word) {
            s.frequency = std::max(s.frequency, frequency);
            return;
        }
    }
    group.push_back({word, frequency});
}

bool typeable(const sd::Trie &trie, const std::string &letters)
{
    for (int c : sd::utf8_to_codepoints(letters))
        if (trie.lookup_codepoint(c) < 0) return false;
    return true;
}

// The trie would keep the nodes of a word's typeable start even when a later
// letter is no key, so such a word is dropped before it is inserted.
void finish(chez_futo_swipe_dictionary &d)
{
    for (auto group = d.spellings.begin(); group != d.spellings.end();) {
        if (!typeable(d.trie, group->first)) {
            group = d.spellings.erase(group);
            continue;
        }
        std::stable_sort(group->second.begin(), group->second.end(),
                         [](const spelling &a, const spelling &b) { return a.frequency > b.frequency; });
        d.trie.insert(group->first, group->second.front().frequency, true);
        ++group;
    }
    d.itrie.userdata = &d;
    d.itrie.vtable = &dictionary_vtable;
}

bool has_field(const char *field, const char *end, const char *name)
{
    size_t n = strlen(name);
    return static_cast<size_t>(end - field) >= n && memcmp(field, name, n) == 0;
}

// An AOSP word list marks with not_a_word a misspelling it keeps only to
// point at its correction, so that line is no word to offer.
void read_word_list(chez_futo_swipe_dictionary &d, const char *path)
{
    std::ifstream file(path);
    if (!file) throw failure{std::string("cannot read the dictionary ") + path};
    std::string line;
    while (std::getline(file, line)) {
        size_t start = line.find_first_not_of(" \t");
        if (start == std::string::npos || line.compare(start, 5, "word=") != 0) continue;
        const char *text = line.c_str() + start + 5;
        const char *end = line.c_str() + line.size();
        const char *comma = std::find(text, end, ',');
        std::string word(text, comma);
        float frequency = -1;
        bool not_a_word = false;
        for (const char *field = comma; field < end; field = std::find(field + 1, end, ',')) {
            if (has_field(field, end, ",f=")) frequency = strtof(field + 3, nullptr);
            if (has_field(field, end, ",not_a_word=true")) not_a_word = true;
        }
        if (!word.empty() && frequency >= 0 && !not_a_word) add_spelling(d, word, frequency);
    }
    if (file.bad()) throw failure{std::string("cannot read the dictionary ") + path};
}

void check_readable(const std::string &what, const std::string &path)
{
    std::ifstream file(path);
    if (!file.good()) throw failure{"cannot read the " + what + " " + path};
}

std::string checked_metadata(const std::string &what, const std::string &model)
{
    check_readable(what, model);
    std::string metadata = sd::metadata_path_for(model);
    check_readable(what + "'s metadata", metadata);
    return metadata;
}

void check_kind(const std::string &metadata, const std::string &kind, const std::string &expected)
{
    if (kind != expected)
        throw failure{metadata + ": the model's kind is " + (kind.empty() ? "unstated" : kind) +
                      ", not " + expected};
}

// swipe-library reports a bad model only on standard error, so each file is
// checked first and named in the error.
int check_models(const char *encoder, const char *decoder, const char *context_model,
                 const char *context_vocabulary, const char *scoring)
{
    int decoder_key_count = 0;
    {
        std::string metadata = checked_metadata("encoder", encoder);
        sd::EncoderMetadata encoder_metadata;
        if (!sd::load_encoder_metadata(metadata, encoder_metadata))
            throw failure{"cannot parse the encoder's metadata " + metadata};
        check_kind(metadata, encoder_metadata.kind, "encoder");
    }
    if (decoder) {
        std::string metadata = checked_metadata("decoder", decoder);
        sd::DecoderMetadata decoder_metadata;
        if (!sd::load_decoder_metadata(metadata, decoder_metadata))
            throw failure{"cannot parse the decoder's metadata " + metadata};
        check_kind(metadata, decoder_metadata.kind, "decoder");
        decoder_key_count = decoder_metadata.num_chars;
    }
    if (context_model) {
        std::string metadata = checked_metadata("context model", context_model);
        sd::ContextLMMetadata context_metadata;
        if (!sd::load_contextlm_metadata(metadata, context_metadata))
            throw failure{"cannot parse the context model's metadata " + metadata};
        check_kind(metadata, context_metadata.kind, "contextlm");
        check_readable("context vocabulary", context_vocabulary);
    }
    if (scoring) check_readable("scoring table", scoring);
    return decoder_key_count;
}

}

// An exception must not unwind into Scheme's frames, so each entry that can
// throw catches everything and reports it through the caller's buffer.
#define CATCH_ALL(message, message_size)                                                      \
    catch (const failure &f) { report(message, message_size, f.message); }                   \
    catch (const std::exception &e) { report(message, message_size, std::string("swipe-library failed: ") + e.what()); } \
    catch (...) { report(message, message_size, "swipe-library failed with an unknown exception"); }

extern "C" void chez_futo_swipe_set_case_mapping(const int *from, const int *to, int count)
{
    sd::set_case_mapping(from, to, static_cast<std::size_t>(count));
}

extern "C" chez_futo_swipe_dictionary *chez_futo_swipe_dictionary_load(
    const char *path, const char *letters, char *message, int message_size)
{
    try {
        auto d = std::make_unique<chez_futo_swipe_dictionary>(letters);
        read_word_list(*d, path);
        finish(*d);
        if (d->spellings.empty())
            throw failure{std::string("no word of the dictionary ") + path + " can be typed on the layout"};
        return d.release();
    }
    CATCH_ALL(message, message_size)
    return nullptr;
}

extern "C" chez_futo_swipe_dictionary *chez_futo_swipe_dictionary_make(
    const char *letters, const char *words, const float *frequencies, int word_count,
    char *message, int message_size)
{
    try {
        auto d = std::make_unique<chez_futo_swipe_dictionary>(letters);
        for (int i = 0; i < word_count; i++) {
            std::string word(words);
            add_spelling(*d, word, frequencies[i]);
            words += word.size() + 1;
        }
        finish(*d);
        return d.release();
    }
    CATCH_ALL(message, message_size)
    return nullptr;
}

extern "C" int chez_futo_swipe_dictionary_word_count(chez_futo_swipe_dictionary *d)
{
    size_t count = 0;
    for (const auto &group : d->spellings) count += group.second.size();
    return static_cast<int>(count);
}

extern "C" void chez_futo_swipe_dictionary_close(chez_futo_swipe_dictionary *d) { delete d; }

extern "C" chez_futo_swipe *chez_futo_swipe_open(
    const char *encoder, const char *decoder, const char *context_model,
    const char *context_vocabulary, const char *scoring, int beam_width,
    char *message, int message_size)
{
    try {
        auto swipe = std::make_unique<chez_futo_swipe>();
        swipe->decoder_key_count =
            check_models(encoder, decoder, context_model, context_vocabulary, scoring);
        sd::SwipeEngine::Config config;
        config.encoder_path = encoder;
        config.decoder_path = decoder ? decoder : "";
        config.lm_model_path = context_model ? context_model : "";
        config.lm_vocab_path = context_vocabulary ? context_vocabulary : "";
        config.scoring_path = scoring ? scoring : "";
        config.beam_width = beam_width;
        if (!swipe->engine.init(config))
            throw failure{"swipe-library could not load the models; it wrote why to standard error"};
        // A scoring table with no entry for the context model falls back to
        // one without it, whose weight for the model is 0.
        if (swipe->engine.hasLm() && swipe->engine.scoring().alpha == 0.0f)
            throw failure{std::string("the scoring table gives the context model no weight; ") +
                          (scoring ? "it has no entry for that model" : "pass the table that names it")};
        return swipe.release();
    }
    CATCH_ALL(message, message_size)
    return nullptr;
}

extern "C" int chez_futo_swipe_decoder_key_count(chez_futo_swipe *swipe)
{
    return swipe->decoder_key_count;
}

extern "C" int chez_futo_swipe_recognize(
    chez_futo_swipe *swipe, const char *letters, const float *key_xs, const float *key_ys, int key_count,
    chez_futo_swipe_dictionary *const *dictionaries, int dictionary_count,
    const float *xs, const float *ys, const float *times, int point_count,
    const char *context, int context_count, int candidate_count,
    char *message, int message_size)
{
    try {
        sd::SwipeEngine::Mode mode;
        mode.layout = sd::make_layout(letters, key_xs, key_ys, key_count);
        std::vector<ITrie *> itries;
        for (int i = 0; i < dictionary_count; i++) itries.push_back(&dictionaries[i]->itrie);
        mode.dictionaries = itries;
        if (!swipe->engine.setMode(mode))
            throw failure{"swipe-library refused the layout; it wrote why to standard error"};

        std::vector<std::string> context_words;
        for (int i = 0; i < context_count; i++) {
            context_words.emplace_back(context);
            context += context_words.back().size() + 1;
        }
        // Two dictionaries can each find the same letters, as "Tuna" and
        // "tuna"; that is one candidate with the spellings of both. A word may
        // come once from each dictionary, so the count times the dictionaries
        // are asked for and the merged list is cut to the count.
        auto found = swipe->engine.recognize(xs, ys, times, point_count, context_words,
                                             candidate_count * dictionary_count);
        swipe->candidates.clear();
        std::unordered_set<std::string> seen;
        for (const auto &word : found) {
            std::string letters_form = letters_of(word.word);
            if (!seen.insert(letters_form).second) continue;
            std::vector<spelling> merged;
            for (int i = 0; i < dictionary_count; i++) {
                auto group = dictionaries[i]->spellings.find(letters_form);
                if (group == dictionaries[i]->spellings.end()) continue;
                for (const auto &s : group->second) {
                    auto same = std::find_if(merged.begin(), merged.end(),
                                             [&](const spelling &m) { return m.text == s.text; });
                    if (same == merged.end())
                        merged.push_back(s);
                    else
                        same->frequency = std::max(same->frequency, s.frequency);
                }
            }
            std::stable_sort(merged.begin(), merged.end(),
                             [](const spelling &a, const spelling &b) { return a.frequency > b.frequency; });
            candidate c{{}, word.final_score, word.ctc_score, letters_form};
            for (const auto &s : merged) c.spellings.push_back(s.text);
            swipe->candidates.push_back(std::move(c));
        }
        if (swipe->candidates.size() > static_cast<size_t>(candidate_count)) {
            // With context, swipe-library keeps the word the models alone
            // rank best in the last place it returns; the cut must too.
            auto model_best = std::max_element(
                swipe->candidates.begin(), swipe->candidates.end(),
                [](const candidate &a, const candidate &b) { return a.model_score < b.model_score; });
            candidate kept = *model_best;
            bool reranked = swipe->engine.hasLm() && !context_words.empty();
            swipe->candidates.resize(candidate_count);
            if (reranked && std::none_of(swipe->candidates.begin(), swipe->candidates.end(),
                                         [&](const candidate &c) { return c.letters == kept.letters; }))
                swipe->candidates.back() = std::move(kept);
        }
        return static_cast<int>(swipe->candidates.size());
    }
    CATCH_ALL(message, message_size)
    return -1;
}

extern "C" int chez_futo_swipe_spelling_count(chez_futo_swipe *swipe, int i)
{
    return static_cast<int>(swipe->candidates[i].spellings.size());
}

extern "C" const char *chez_futo_swipe_spelling(chez_futo_swipe *swipe, int i, int j)
{
    return swipe->candidates[i].spellings[j].c_str();
}

extern "C" float chez_futo_swipe_score(chez_futo_swipe *swipe, int i)
{
    return swipe->candidates[i].score;
}

extern "C" void chez_futo_swipe_close(chez_futo_swipe *swipe) { delete swipe; }
