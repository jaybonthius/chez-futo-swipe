#include <cstdio>
#include <exception>
#include <fstream>
#include <mutex>
#include <string>
#include <vector>
#include "swipe_decoder/engine.hpp"
#include "swipe_decoder/layout.hpp"
#include "swipe_decoder/model_metadata.hpp"
#include "swipe_decoder/trie.hpp"

namespace sd = swipe_decoder;

struct chez_futo_swipe {
    sd::Trie dictionary;
    sd::SwipeEngine engine;
    std::vector<sd::DecodedWord> candidates;

    explicit chez_futo_swipe(const std::string &letters) : dictionary(letters) {}
};

// Each engine load resets ExecuTorch's process-wide thread pool, and the
// built-in dictionary hands every word back through one static buffer, so
// two engines must never load or recognize at the same time.
static std::mutex native_mutex;

namespace {

struct failure {
    std::string message;
};

bool readable(const std::string &path)
{
    std::ifstream file(path);
    return file.good();
}

void check_readable(const std::string &what, const std::string &path)
{
    if (!readable(path)) throw failure{"cannot read the " + what + " " + path};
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

void check_models(const char *encoder, const char *decoder, const char *context_model,
                  const char *context_vocabulary, const char *scoring, int key_count)
{
    {
        std::string metadata = checked_metadata("encoder", encoder);
        sd::EncoderMetadata encoder_metadata;
        if (!sd::load_encoder_metadata(metadata, encoder_metadata))
            throw failure{"cannot parse the encoder's metadata " + metadata};
        check_kind(metadata, encoder_metadata.kind, "encoder");
        if (key_count > encoder_metadata.max_keys)
            throw failure{"the layout has " + std::to_string(key_count) + " keys; the encoder reads at most " +
                          std::to_string(encoder_metadata.max_keys)};
    }
    if (decoder) {
        std::string metadata = checked_metadata("decoder", decoder);
        sd::DecoderMetadata decoder_metadata;
        if (!sd::load_decoder_metadata(metadata, decoder_metadata))
            throw failure{"cannot parse the decoder's metadata " + metadata};
        check_kind(metadata, decoder_metadata.kind, "decoder");
        if (decoder_metadata.num_chars > 0 && decoder_metadata.num_chars != key_count)
            throw failure{"the decoder reads a layout of " + std::to_string(decoder_metadata.num_chars) +
                          " keys (" + decoder_metadata.layout + "); the layout has " +
                          std::to_string(key_count)};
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
}

void report(char *error, int error_size, const std::string &message)
{
    snprintf(error, error_size, "%s", message.c_str());
}

}

// An exception must not unwind into Scheme's frames, so each entry that can
// throw catches everything and reports it through the caller's buffer.
extern "C" chez_futo_swipe *chez_futo_swipe_open(
    const char *encoder, const char *decoder, const char *context_model,
    const char *context_vocabulary, const char *scoring, const char *letters,
    const float *xs, const float *ys, int key_count, const char *dictionary, int beam_width,
    char *error, int error_size)
{
    chez_futo_swipe *swipe = nullptr;
    try {
        std::lock_guard<std::mutex> lock(native_mutex);
        check_models(encoder, decoder, context_model, context_vocabulary, scoring, key_count);
        check_readable("dictionary", dictionary);
        swipe = new chez_futo_swipe(letters);
        sd::ParsedCombined words;
        if (!sd::parse_combined_vocab(dictionary, "f", words))
            throw failure{std::string("cannot read the dictionary ") + dictionary};
        sd::apply_parsed_to_trie(words, swipe->dictionary);
        if (swipe->dictionary.size() == 0)
            throw failure{std::string("no word of the dictionary ") + dictionary +
                          " can be typed on the layout"};

        sd::SwipeEngine::Config config;
        config.encoder_path = encoder;
        config.decoder_path = decoder ? decoder : "";
        config.lm_model_path = context_model ? context_model : "";
        config.lm_vocab_path = context_vocabulary ? context_vocabulary : "";
        config.scoring_path = scoring ? scoring : "";
        config.beam_width = beam_width;
        config.layout = sd::make_layout(letters, xs, ys, key_count);
        config.dictionaries = {swipe->dictionary.itrie()};
        if (!swipe->engine.init(config))
            throw failure{"swipe-library could not load the models; it wrote why to standard error"};
        return swipe;
    } catch (const failure &f) {
        report(error, error_size, f.message);
    } catch (const std::exception &e) {
        report(error, error_size, std::string("swipe-library failed: ") + e.what());
    } catch (...) {
        report(error, error_size, "swipe-library failed with an unknown exception");
    }
    delete swipe;
    return nullptr;
}

extern "C" int chez_futo_swipe_recognize(
    chez_futo_swipe *swipe, const float *xs, const float *ys, const float *times, int point_count,
    const char *context, int context_count, int candidate_count, int beam_width,
    char *error, int error_size)
{
    try {
        std::vector<std::string> context_words;
        for (int i = 0; i < context_count; i++) {
            context_words.emplace_back(context);
            context += context_words.back().size() + 1;
        }
        std::lock_guard<std::mutex> lock(native_mutex);
        swipe->candidates = swipe->engine.recognize(xs, ys, times, point_count, context_words,
                                                    candidate_count, beam_width);
        return static_cast<int>(swipe->candidates.size());
    } catch (const std::exception &e) {
        report(error, error_size, std::string("swipe-library failed: ") + e.what());
    } catch (...) {
        report(error, error_size, "swipe-library failed with an unknown exception");
    }
    return -1;
}

extern "C" const char *chez_futo_swipe_word(chez_futo_swipe *swipe, int i)
{
    return swipe->candidates[i].word.c_str();
}

extern "C" float chez_futo_swipe_score(chez_futo_swipe *swipe, int i)
{
    return swipe->candidates[i].final_score;
}

extern "C" void chez_futo_swipe_close(chez_futo_swipe *swipe)
{
    std::lock_guard<std::mutex> lock(native_mutex);
    delete swipe;
}
