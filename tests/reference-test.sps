(import (chezscheme) (futo-swipe) (check) (fixtures))

(define (float32 x)
  (let ([b (make-bytevector 4)])
    (bytevector-ieee-single-native-set! b 0 x)
    (bytevector-ieee-single-native-ref b 0)))

(define path-file (string-append (or (getenv "TMPDIR") "/tmp") "/futo-swipe-reference-path"))
(define output-file (string-append path-file ".out"))

(define (write-path path)
  (let ([start (caddr (car path))])
    (call-with-output-file path-file
      (lambda (port)
        (for-each
          (lambda (point)
            (fprintf port "~a ~a ~a\n" (float32 (car point)) (float32 (cadr point))
              (float32 (- (caddr point) start))))
          path))
      'replace)))

(define (model-argument path) (or path "-"))

(define (reference models path context)
  (write-path path)
  (let ([command (format "build/tests/reference ~{~a ~}4 0~{ ~a~} > ~a 2> /dev/null"
                   (list (model-path "honorable_sturgeon/model_fp32.pte")
                         (model-argument (models 'decoder))
                         (model-argument (models 'context-model))
                         (model-argument (models 'context-vocabulary))
                         (model-argument (models 'scoring))
                         dictionary-path path-file)
                   context output-file)])
    (check-equal? 0 (system command))
    (call-with-input-file output-file
      (lambda (port)
        (let loop ([candidates '()])
          (let ([word (read port)])
            (if (eof-object? word)
                (reverse candidates)
                (loop (cons (list (symbol->string word) (float32 (read port))) candidates)))))))))

(define (letters spelling)
  (list->string (filter char-alphabetic? (string->list (string-downcase spelling)))))

;; swipe-library's own dictionary returns a word's letters, not its spelling.
(define (binding engine path context)
  (map (lambda (c) (list (letters (swipe-candidate-word c)) (swipe-candidate-score c)))
       (recognize-swipe engine qwerty-layout (list english) path context)))

(define (model-set . paths)
  (lambda (name) (cond [(assq name paths) => cdr] [else #f])))

(define decoder (model-path "magic_macaw/model_fp32.pte"))

;; swipe-library's own parser keeps a word list's not_a_word lines, which the
;; binding drops, so these paths are of words near none of them.
(define model-sets
  (list
    (list encoder-only (model-set) '())
    (list with-decoder (model-set (cons 'decoder decoder)) '())
    (list with-context
      (model-set (cons 'decoder decoder)
        (cons 'context-model (model-path "chosen_planarian/context_lm.pte"))
        (cons 'context-vocabulary (model-path "chosen_planarian/vocab.txt"))
        (cons 'scoring (model-path "scoring.json")))
      '("this" "is" "a"))))

(test "the binding's candidates and scores are swipe-library's own, called directly"
  (for-each
    (lambda (set)
      (with-engine (car set)
        (lambda (engine)
          (for-each
            (lambda (path)
              (let ([direct (reference (cadr set) path (caddr set))])
                (check-equal? 4 (length direct))
                (check-equal? direct (binding engine path (caddr set)))))
            (list computer-path (word-path "keyboard") (word-path "scheme"))))))
    model-sets))

(test-exit)
