(import (chezscheme) (futo-swipe) (check) (fixtures))

(define (swipe-error-saying? text)
  (lambda (c)
    (and (swipe-error? c) (who-condition? c) (eq? (condition-who c) 'open-swipe-engine)
         (string=? (condition-message c) text))))

(define (open models layout dictionary)
  (close-swipe-engine (open-swipe-engine models layout dictionary)))

(define missing (model-path "missing/model_fp32.pte"))

(define cyrillic-layout
  (make-key-layout
    (map (lambda (c i) (list c (/ (+ i 1/2) 32) 1/2))
         (string->list "абвгдежзийклмнопрстуфхцчшщъыьэюя") (iota 32))))

(test "a missing or mismatched model is a swipe error naming it"
  (check-raises (swipe-error-saying? (string-append "cannot read the encoder " missing))
    (open (swipe-models [encoder missing]) qwerty-layout dictionary-path))
  (check-raises (swipe-error-saying? (string-append "cannot read the decoder " missing))
    (open (swipe-models [encoder (model-path "honorable_sturgeon/model_fp32.pte")] [decoder missing])
      qwerty-layout dictionary-path))
  (check-raises (swipe-error-saying? (string-append "cannot read the context vocabulary " missing))
    (open (swipe-models [encoder (model-path "honorable_sturgeon/model_fp32.pte")]
            [context-model (model-path "chosen_planarian/context_lm.pte")]
            [context-vocabulary missing])
      qwerty-layout dictionary-path))
  (check-raises (swipe-error-saying? (string-append "cannot read the scoring table " missing))
    (open (swipe-models [encoder (model-path "honorable_sturgeon/model_fp32.pte")] [scoring missing])
      qwerty-layout dictionary-path))
  (check-raises
    (swipe-error-saying?
      (string-append "cannot parse the encoder's metadata " (model-path "magic_macaw/metadata.json")))
    (open (swipe-models [encoder (model-path "magic_macaw/model_fp32.pte")]) qwerty-layout dictionary-path))
  (check-raises
    (swipe-error-saying?
      (string-append (model-path "magic_macaw/metadata.json") ": the model's kind is decoder, not contextlm"))
    (open (swipe-models [encoder (model-path "honorable_sturgeon/model_fp32.pte")]
            [context-model (model-path "magic_macaw/model_fp32.pte")]
            [context-vocabulary (model-path "chosen_planarian/vocab.txt")])
      qwerty-layout dictionary-path))
  (check-raises
    (swipe-error-saying? "the decoder reads a layout of 26 keys (en_qwerty); the layout has 32")
    (open with-decoder cyrillic-layout dictionary-path)))

(test "a missing or untypeable dictionary is a swipe error naming it"
  (check-raises (swipe-error-saying? (string-append "cannot read the dictionary " missing))
    (open encoder-only qwerty-layout missing))
  (check-raises
    (swipe-error-saying?
      (string-append "no word of the dictionary " dictionary-path " can be typed on the layout"))
    (open encoder-only cyrillic-layout dictionary-path)))

(test "a closed engine refuses use, and closing twice does nothing"
  (let ([engine (open-swipe-engine encoder-only qwerty-layout dictionary-path)])
    (check (swipe-engine-open? engine))
    (close-swipe-engine engine)
    (close-swipe-engine engine)
    (check (not (swipe-engine-open? engine)))
    (check-equal? "#<swipe-engine closed>" (format "~s" engine))
    (check-raises assertion-violation? (recognize-swipe engine computer-path))))

(test "an engine dropped without closing is closed by the next open"
  (let ([dropped (weak-cons (open-swipe-engine encoder-only qwerty-layout dictionary-path) '())])
    (collect (collect-maximum-generation))
    (with-engine encoder-only
      (lambda (engine)
        (check (swipe-engine? (car dropped)))
        (check (not (swipe-engine-open? (car dropped))))))))

(define (spawn thunk)
  (let ([mutex (make-mutex)] [done (make-condition)] [outcome #f])
    (fork-thread
      (lambda ()
        (let ([result (guard (c [#t (cons 'raised c)]) (cons 'returned (thunk)))])
          (with-mutex mutex
            (set! outcome result)
            (condition-broadcast done)))))
    (lambda ()
      (with-mutex mutex
        (let wait () (unless outcome (condition-wait done mutex) (wait))))
      (if (eq? (car outcome) 'raised) (raise (cdr outcome)) (cdr outcome)))))

(define (words engine path) (map swipe-candidate-word (recognize-swipe engine path)))

(test "threads may share an engine or use their own at once"
  (with-engine with-decoder
    (lambda (shared)
      (with-engine encoder-only
        (lambda (other)
          (let ([paths (map word-path '("hello" "world" "keyboard" "scheme"))])
            (let ([expected (map (lambda (path) (list (words shared path) (words other path))) paths)]
                  [waits (map (lambda (path)
                                (spawn (lambda ()
                                         (let loop ([i 0] [last #f])
                                           (if (= i 20)
                                               last
                                               (loop (+ i 1)
                                                 (list (words shared path) (words other path))))))))
                              paths)])
              (check-equal? expected (map (lambda (wait) (wait)) waits)))))))))

(test-exit)
