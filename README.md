# chez-futo-swipe

Swipe typing for threaded Chez Scheme 10.4.1, on FUTO Swipe: turns a finger's path over a keyboard into ranked words.

```scheme
(import (futo-swipe))

(define engine
  (open-swipe-engine
    (swipe-models
      [encoder "models/honorable_sturgeon/model_fp32.pte"]
      [decoder "models/magic_macaw/model_fp32.pte"]
      [context-model "models/chosen_planarian/context_lm.pte"]
      [context-vocabulary "models/chosen_planarian/vocab.txt"]
      [scoring "models/scoring.json"])))
(define english (load-swipe-dictionary "models/en_wordlist.combined" qwerty-layout))
(define mine (make-swipe-dictionary qwerty-layout '(("Tuna" 200) ("Chez" 180))))

;; Points are (x y milliseconds), x and y from 0 to 1 across the keys.
(map swipe-candidate-word
     (recognize-swipe engine qwerty-layout (list english mine) path '("going" "to" "the")))
```

```sh
git submodule update --init --recursive --depth 1   # about 320 MB fetched, 750 MB checked out
make SCHEME=/path/to/chez-10.4.1/scheme build       # needs cc, c++, git, curl, python3 with venv
make models                                         # 17 MB into ~/.cache/chez-futo-swipe/models
make SCHEME=/path/to/chez-10.4.1/scheme test
make SCHEME=/path/to/chez-10.4.1/scheme test-asan
make SCHEME=/path/to/chez-10.4.1/scheme bench
```

The build downloads about 110 MB into `build/venv`, as upstream's build does, each file checked against its sha256: CMake, PyYAML and typing_extensions from PyPI, and PyTorch 2.10.0's wheel, from which only `torchgen` is kept, to generate ExecuTorch's operator code.

Upstream: `vendor/swipe-library` is gitlab.futo.org/keyboard/swipe-library at `e8ade0e`, unmodified; it builds ExecuTorch v1.2.0 from its own submodule. `make models` fetches huggingface.co/futo-org/futo-swipe at `0a9a44b` and the English word list of AOSP's LatinIME at `127336e`.

## Licences

- swipe-library: GPL-3.0. A program that loads this binding is a combined work under the GPL.
- Compiled in with it: ExecuTorch, XNNPACK, cpuinfo and pthreadpool, BSD; FlatBuffers and flatcc, Apache-2.0; FXdiv, MIT.
- The models: FUTO Model Weights License 1.0 (`LICENSE.md` beside the fetched models). It allows any use, commercial included, on condition that end users see a notice that the product is powered by "FUTO Swipe", in its settings, about screen or the like. FUTO's name, trademarks and logos may be used for nothing else, and the licence's notices may not be altered or removed.
- The word list: Apache-2.0, from the Android Open Source Project.
