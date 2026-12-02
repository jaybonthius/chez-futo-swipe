(library (futo-swipe native)
  (export shim-open shim-recognize shim-word shim-score shim-close)
  (import (chezscheme) (futo-swipe shim))

  (define shim (load-shared-object shim-path))

  ;; Opening reads models and a dictionary, recognizing runs the models, and
  ;; closing waits for another engine's call to finish, so these are
  ;; collect-safe: other Scheme threads keep running and collecting
  ;; meanwhile. Such a call must be passed only locked bytevectors.
  (define shim-open
    (foreign-procedure __collect_safe "chez_futo_swipe_open"
      (u8* u8* u8* u8* u8* u8* u8* u8* int u8* int u8* int) uptr))
  (define shim-recognize
    (foreign-procedure __collect_safe "chez_futo_swipe_recognize"
      (uptr u8* u8* u8* int u8* int int int u8* int) int))
  (define shim-close (foreign-procedure __collect_safe "chez_futo_swipe_close" (uptr) void))

  (define shim-word (foreign-procedure "chez_futo_swipe_word" (uptr int) utf-8))
  (define shim-score (foreign-procedure "chez_futo_swipe_score" (uptr int) float)))
