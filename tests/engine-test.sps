(import (chezscheme) (futo-swipe) (check) (fixtures))

(define (swipe-error-saying? text)
  (lambda (c)
    (and (swipe-error? c) (who-condition? c) (eq? (condition-who c) 'open-swipe-engine)
         (string=? (condition-message c) text))))

(define (open models) (close-swipe-engine (open-swipe-engine models)))

(define missing (model-path "missing/model_fp32.pte"))
(define encoder (model-path "honorable_sturgeon/model_fp32.pte"))
(define context-model (model-path "chosen_planarian/context_lm.pte"))
(define context-vocabulary (model-path "chosen_planarian/vocab.txt"))

(test "a missing or mismatched model is a swipe error naming it"
  (check-raises (swipe-error-saying? (string-append "cannot read the encoder " missing))
    (open (swipe-models [encoder missing])))
  (check-raises (swipe-error-saying? (string-append "cannot read the decoder " missing))
    (open (swipe-models [encoder encoder] [decoder missing])))
  (check-raises (swipe-error-saying? (string-append "cannot read the context vocabulary " missing))
    (open (swipe-models [encoder encoder] [context-model context-model] [context-vocabulary missing])))
  (check-raises (swipe-error-saying? (string-append "cannot read the scoring table " missing))
    (open (swipe-models [encoder encoder] [scoring missing])))
  (check-raises
    (swipe-error-saying?
      (string-append "cannot parse the encoder's metadata " (model-path "magic_macaw/metadata.json")))
    (open (swipe-models [encoder (model-path "magic_macaw/model_fp32.pte")])))
  (check-raises
    (swipe-error-saying?
      (string-append (model-path "magic_macaw/metadata.json") ": the model's kind is decoder, not contextlm"))
    (open (swipe-models [encoder encoder] [context-model (model-path "magic_macaw/model_fp32.pte")]
            [context-vocabulary context-vocabulary]))))

(test "a context model the scoring table gives no weight is a swipe error"
  (check-raises
    (swipe-error-saying? "the scoring table gives the context model no weight; pass the table that names it")
    (open (swipe-models [encoder encoder] [context-model context-model]
            [context-vocabulary context-vocabulary])))
  (open (swipe-models [encoder encoder] [context-model context-model]
          [context-vocabulary context-vocabulary] [scoring (model-path "scoring.json")])))

(test "a closed engine refuses use, and closing twice does nothing"
  (let ([engine (open-swipe-engine encoder-only)])
    (check (swipe-engine-open? engine))
    (close-swipe-engine engine)
    (close-swipe-engine engine)
    (check (not (swipe-engine-open? engine)))
    (check-equal? "#<swipe-engine closed>" (format "~s" engine))
    (check-raises assertion-violation? (recognize-swipe engine qwerty-layout (list english) computer-path))))

(test "an engine dropped without closing is closed by the next open"
  (let ([dropped (weak-cons (open-swipe-engine encoder-only) '())])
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

(define (words engine path) (candidate-words (recognize-swipe engine qwerty-layout (list english) path)))

(test "threads may share engines and a dictionary at once"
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
