(library (futo-swipe native)
  (export
    shim-open shim-close shim-decoder-key-count
    shim-dictionary-load shim-dictionary-make shim-dictionary-word-count shim-dictionary-close
    shim-recognize shim-spelling-count shim-spelling shim-score)
  (import (chezscheme) (futo-swipe shim))

  (define shim (load-shared-object shim-path))

  ;; Opening reads models, loading reads a word list, recognizing runs the
  ;; models and closing frees them, each for milliseconds or more, so these
  ;; are collect-safe: other Scheme threads keep running and collecting
  ;; meanwhile. Such a call must be passed only locked bytevectors.
  (define shim-open
    (foreign-procedure __collect_safe "chez_futo_swipe_open" (u8* u8* u8* u8* u8* int u8* int) uptr))
  (define shim-close (foreign-procedure __collect_safe "chez_futo_swipe_close" (uptr) void))
  (define shim-dictionary-load
    (foreign-procedure __collect_safe "chez_futo_swipe_dictionary_load" (u8* u8* u8* int) uptr))
  (define shim-dictionary-make
    (foreign-procedure __collect_safe "chez_futo_swipe_dictionary_make" (u8* u8* u8* int u8* int) uptr))
  (define shim-dictionary-close
    (foreign-procedure __collect_safe "chez_futo_swipe_dictionary_close" (uptr) void))
  (define shim-recognize
    (foreign-procedure __collect_safe "chez_futo_swipe_recognize"
      (uptr u8* u8* u8* int u8* int u8* u8* u8* int u8* int int u8* int) int))

  (define shim-decoder-key-count (foreign-procedure "chez_futo_swipe_decoder_key_count" (uptr) int))
  (define shim-dictionary-word-count
    (foreign-procedure "chez_futo_swipe_dictionary_word_count" (uptr) int))
  (define shim-spelling-count (foreign-procedure "chez_futo_swipe_spelling_count" (uptr int) int))
  (define shim-spelling (foreign-procedure "chez_futo_swipe_spelling" (uptr int int) utf-8))
  (define shim-score (foreign-procedure "chez_futo_swipe_score" (uptr int) float))

  ;; swipe-library lowers a non-ASCII letter only through a table its host
  ;; installs, so a word list's capitals would otherwise miss their keys.
  ;; No character above #x1FFFF has a lower case.
  (let-values ([(from-port from-bytes) (open-bytevector-output-port)]
               [(to-port to-bytes) (open-bytevector-output-port)])
    (define (put-int port n)
      (let ([b (make-bytevector 4)])
        (bytevector-s32-native-set! b 0 n)
        (put-bytevector port b)))
    (let loop ([n #x80] [count 0])
      (cond
        [(fx= n #x20000)
         ((foreign-procedure "chez_futo_swipe_set_case_mapping" (u8* u8* int) void)
          (from-bytes) (to-bytes) count)]
        [(fx= n #xD800) (loop #xE000 count)]
        [else
         (let* ([c (integer->char n)] [lower (char-downcase c)])
           (cond
             [(char=? c lower) (loop (fx+ n 1) count)]
             [else
              (put-int from-port n)
              (put-int to-port (char->integer lower))
              (loop (fx+ n 1) (fx+ count 1))]))]))))
