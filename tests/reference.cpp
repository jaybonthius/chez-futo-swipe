#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <fstream>
#include <string>
#include <vector>
#include "swipe_decoder/engine.hpp"
#include "swipe_decoder/layout.hpp"
#include "swipe_decoder/trie.hpp"

// swipe-library called directly, as its own command-line targets call it, so
// the tests and the bench can hold the binding against it. Usage:
// reference ENCODER DECODER CONTEXT-MODEL CONTEXT-VOCABULARY SCORING DICTIONARY
//           PATH-FILE COUNT ROUNDS [CONTEXT-WORD ...], with "-" for a model left out.

namespace sd = swipe_decoder;

static std::string optional(const char *argument)
{
    return std::string(argument) == "-" ? "" : argument;
}

int main(int argc, char **argv)
{
    if (argc < 10) {
        fprintf(stderr, "reference: expected at least 9 arguments\n");
        return 2;
    }
    auto dictionary = sd::load_trie_simple(argv[6]);
    if (!dictionary) {
        fprintf(stderr, "reference: cannot read %s\n", argv[6]);
        return 1;
    }
    sd::SwipeEngine::Config config;
    config.encoder_path = argv[1];
    config.decoder_path = optional(argv[2]);
    config.lm_model_path = optional(argv[3]);
    config.lm_vocab_path = optional(argv[4]);
    config.scoring_path = optional(argv[5]);
    config.layout = sd::default_en_qwerty();
    config.dictionaries = {dictionary->itrie()};
    sd::SwipeEngine engine;
    if (!engine.init(config)) return 1;

    std::vector<float> xs, ys, times;
    std::ifstream path(argv[7]);
    float x, y, t;
    while (path >> x >> y >> t) {
        xs.push_back(x);
        ys.push_back(y);
        times.push_back(t);
    }
    int count = atoi(argv[8]);
    int rounds = atoi(argv[9]);
    std::vector<std::string> context(argv + 10, argv + argc);

    if (rounds == 0) {
        for (const auto &word : engine.recognize(xs.data(), ys.data(), times.data(), xs.size(), context, count))
            printf("%s %.9g\n", word.word.c_str(), word.final_score);
        return 0;
    }
    auto start = std::chrono::steady_clock::now();
    for (int i = 0; i < rounds; i++)
        engine.recognize(xs.data(), ys.data(), times.data(), xs.size(), context, count);
    std::chrono::duration<double, std::milli> elapsed = std::chrono::steady_clock::now() - start;
    printf("%.4f\n", elapsed.count() / rounds);
    return 0;
}
