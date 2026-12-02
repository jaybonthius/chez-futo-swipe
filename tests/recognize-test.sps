(import (chezscheme) (futo-swipe) (check) (fixtures))

(define words '("hello" "world" "keyboard" "the" "quick" "brown" "swipe" "scheme" "computer"))

(define (candidate-words candidates) (map swipe-candidate-word candidates))

(define (shift-times path by)
  (map (lambda (point) (list (car point) (cadr point) (+ (caddr point) by))) path))

(test "each model set ranks the word of a synthesised path in its top four"
  (for-each
    (lambda (models)
      (with-engine models
        (lambda (engine)
          (for-each
            (lambda (word)
              (let ([found (candidate-words (recognize-swipe engine (word-path word)))])
                (check-equal? 4 (length found))
                (check-equal? word (if (member word found) word found))))
            words))))
    (list encoder-only with-decoder with-context)))

(test "each model set ranks the word of a recorded swipe first"
  (for-each
    (lambda (models)
      (with-engine models
        (lambda (engine)
          (check-equal? "computer" (car (candidate-words (recognize-swipe engine computer-path)))))))
    (list encoder-only with-decoder with-context)))

(test "the words before a swipe rerank its candidates"
  (with-engine with-context
    (lambda (engine)
      (let ([path (word-path "quick")])
        (check-equal? "wick" (car (candidate-words (recognize-swipe engine path))))
        (check-equal? "quick" (car (candidate-words (recognize-swipe engine path '("a" "very")))))))))

(test "candidates carry scores and come in the number asked for"
  (with-engine with-decoder
    (lambda (engine)
      (let ([candidates (recognize-swipe engine (word-path "keyboard") '() 8)])
        (check-equal? 8 (length candidates))
        (check (for-all flonum? (map swipe-candidate-score candidates)))
        (check (apply >= (map swipe-candidate-score candidates))))
      (check-equal? 1 (length (recognize-swipe engine (word-path "keyboard") '() 1))))))

(test "a path's times may start anywhere"
  (with-engine encoder-only
    (lambda (engine)
      (check-equal? (candidate-words (recognize-swipe engine computer-path))
        (candidate-words (recognize-swipe engine (shift-times computer-path 86400000)))))))

(test "a touch without movement still yields candidates"
  (with-engine encoder-only
    (lambda (engine)
      (check (pair? (recognize-swipe engine '((0.45 0.167 0)))))
      (check (pair? (recognize-swipe engine '((0.45 0.167 0) (0.45 0.167 0))))))))

(test-exit)
