(import (chezscheme) (futo-swipe))

(unless (key-layout? qwerty-layout) (exit 1))
(printf "tests/consumer.sps: (futo-swipe) loads from ~a\n" (current-directory))
