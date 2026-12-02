(import (chezscheme) (futo-swipe) (fixtures))

(define (now-ms)
  (let ([t (current-time 'time-monotonic)])
    (+ (* 1000.0 (time-second t)) (/ (time-nanosecond t) 1e6))))

(define (time-ms thunk)
  (let ([start (now-ms)])
    (thunk)
    (- (now-ms) start)))

(define (resident-mb)
  (call-with-input-file "/proc/self/status"
    (lambda (port)
      (let loop ()
        (let ([line (get-line port)])
          (cond
            [(eof-object? line) 0]
            [(and (> (string-length line) 6) (string=? "VmRSS:" (substring line 0 6)))
             (/ (string->number (car (filter (lambda (s) (string->number s))
                                              (split line))))
                1024.)]
            [else (loop)]))))))

(define (split line)
  (let loop ([chars (string->list line)] [word '()] [words '()])
    (define (flush) (if (null? word) words (cons (list->string (reverse word)) words)))
    (cond
      [(null? chars) (reverse (flush))]
      [(char-whitespace? (car chars)) (loop (cdr chars) '() (flush))]
      [else (loop (cdr chars) (cons (car chars) word) words)])))

(define words '("hello" "world" "keyboard" "the" "quick" "brown" "swipe" "scheme" "computer"))
(define paths (cons computer-path (map word-path words)))
(define rounds 20)

(define narrow-keys
  (map (lambda (key) (list (car key) (+ 0.2 (* 0.6 (cadr key))) (caddr key))) qwerty-centers))
(define narrow (make-key-layout narrow-keys))
(define narrow-english (load-swipe-dictionary dictionary-path narrow))

(define (per-word engine layouts context)
  (let ([times (map (lambda (round)
                      (/ (time-ms
                           (lambda ()
                             (let loop ([paths paths] [layouts layouts])
                               (unless (null? paths)
                                 (let ([layout (car layouts)])
                                   (recognize-swipe engine layout (list (if (eq? layout narrow) narrow-english english))
                                     (car paths) context))
                                 (loop (cdr paths) (append (cdr layouts) (list (car layouts))))))))
                         (length paths)))
                    (iota rounds))])
    (values (apply min times) (/ (apply + times) rounds))))

(define (float32 x)
  (let ([b (make-bytevector 4)])
    (bytevector-ieee-single-native-set! b 0 x)
    (bytevector-ieee-single-native-ref b 0)))

(define path-file (string-append (or (getenv "TMPDIR") "/tmp") "/futo-swipe-bench-path"))

;; swipe-library's own per-call time, through the reference program.
(define (direct models context)
  (/ (apply +
       (map (lambda (path)
              (let ([start (caddr (car path))])
                (call-with-output-file path-file
                  (lambda (port)
                    (for-each (lambda (p) (fprintf port "~a ~a ~a\n" (float32 (car p)) (float32 (cadr p))
                                            (float32 (- (caddr p) start))))
                      path))
                  'replace))
              (system (format "build/tests/reference ~{~a ~}4 ~a~{ ~a~} > ~a.out 2> /dev/null"
                        (append models (list dictionary-path path-file)) rounds context path-file))
              (call-with-input-file (string-append path-file ".out") read))
            paths))
     (length paths)))

(define encoder (model-path "honorable_sturgeon/model_fp32.pte"))
(define decoder (model-path "magic_macaw/model_fp32.pte"))
(define context-arguments
  (list decoder (model-path "chosen_planarian/context_lm.pte") (model-path "chosen_planarian/vocab.txt")
        (model-path "scoring.json")))

(printf "~a paths, ~a rounds, beam 100; ms per word, best and mean\n" (length paths) rounds)
(for-each
  (lambda (name models arguments context)
    (collect (collect-maximum-generation))
    (let* ([before (resident-mb)] [engine #f]
           [open (time-ms (lambda () (set! engine (open-swipe-engine models))))]
           [after (resident-mb)])
      (for-each (lambda (path) (recognize-swipe engine qwerty-layout (list english) path context)) paths)
      (let-values ([(best mean) (per-word engine (list qwerty-layout) context)]
                   [(alternating-best alternating-mean) (per-word engine (list qwerty-layout narrow) context)])
        (printf "~a: open ~a ms, ~a MB; binding ~,2f / ~,2f; direct ~,2f; two layouts in turn ~,2f / ~,2f\n"
          name (exact (round open)) (exact (round (- after before))) best mean
          (direct (cons encoder arguments) context) alternating-best alternating-mean))
      (close-swipe-engine engine)))
  '("encoder" "encoder and decoder" "all three, three words of context")
  (list encoder-only with-decoder with-context)
  (list '("-" "-" "-" "-") (list decoder "-" "-" "-") context-arguments)
  '(() () ("this" "is" "a")))

(collect (collect-maximum-generation))
(let* ([before (resident-mb)] [dictionary #f]
       [load (time-ms (lambda () (set! dictionary (load-swipe-dictionary dictionary-path qwerty-layout))))])
  (collect (collect-maximum-generation))
  (printf "load the word list: ~a ms, ~a MB\n" (exact (round load)) (exact (round (- (resident-mb) before)))))

(let ([engine (open-swipe-engine with-decoder 300)])
  (let-values ([(best mean) (per-word engine (list qwerty-layout) '())])
    (printf "encoder and decoder, beam 300: binding ~,2f / ~,2f\n" best mean))
  (close-swipe-engine engine))
