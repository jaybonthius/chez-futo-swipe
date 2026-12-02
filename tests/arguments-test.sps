(import (chezscheme) (futo-swipe) (check) (fixtures))

(define (raises-message? text)
  (lambda (c)
    (and (assertion-violation? c) (message-condition? c)
         (let ([message (if (irritants-condition? c)
                            (format "~?" (condition-message c) (condition-irritants c))
                            (condition-message c))])
           (string=? message text)))))

(define (letters-layout letters)
  (make-key-layout
    (map (lambda (c i) (list c (/ (+ i 1/2) (string-length letters)) 1/2))
         (string->list letters) (iota (string-length letters)))))

(test "a bad key layout is refused"
  (check-raises (raises-message? "() is not a non-empty list of keys") (make-key-layout '()))
  (check-raises (raises-message? "#\\a names two keys")
    (make-key-layout '((#\a 0.1 0.5) (#\b 0.2 0.5) (#\a 0.3 0.5))))
  (check-raises (raises-message? "#\\A is not a lower-case letter") (make-key-layout '((#\A 0.1 0.5))))
  (check-raises (raises-message? "(#\\a 1.5 0.5) is not a key: (character x y), with x and y from 0 to 1")
    (make-key-layout '((#\a 1.5 0.5))))
  (check-raises assertion-violation? (make-key-layout '((#\a 0.1))))
  (check-raises assertion-violation? (make-key-layout '(("a" 0.1 0.5))))
  (check-raises assertion-violation? (make-key-layout '((#\a +nan.0 0.5))))
  (check-raises assertion-violation? (make-key-layout 'qwerty))
  (check-raises (raises-message? "49 keys are more than the 48 a layout may have")
    (letters-layout (list->string (map (lambda (i) (integer->char (+ #x4e00 i))) (iota 49)))))
  (check (key-layout? (letters-layout "абвгдежзийклмнопрстуфхцчшщъыьэюя")))
  (check (key-layout? qwerty-layout)))

(define (expand-models form)
  (eval form (environment '(chezscheme) '(futo-swipe))))

(test "a bad model set is refused"
  (check-raises syntax-violation? (expand-models '(swipe-models [decoder "d"])))
  (check-raises syntax-violation? (expand-models '(swipe-models [encoder "e"] [encoder "f"])))
  (check-raises syntax-violation? (expand-models '(swipe-models [encoder "e"] [vocabulary "v"])))
  (check-raises syntax-violation? (expand-models '(swipe-models encoder)))
  (check-raises (raises-message? "a context model and its vocabulary go together, not \"c\" and #f")
    (swipe-models [encoder "e"] [context-model "c"]))
  (check-raises (raises-message? "e is not a path string") (swipe-models [encoder 'e]))
  (check (swipe-models? (swipe-models [scoring "s"] [encoder "e"]))))

(test "the paths of a model set are evaluated in the order written"
  (let ([order '()])
    (swipe-models
      [scoring (begin (set! order (cons 'scoring order)) "s")]
      [encoder (begin (set! order (cons 'encoder order)) "e")])
    (check-equal? '(encoder scoring) order)))

(test "a bad path is refused"
  (with-engine encoder-only
    (lambda (engine)
      (check-raises (raises-message? "() is not a non-empty list of points") (recognize-swipe engine '()))
      (check-raises (raises-message? "#() is not a non-empty list of points") (recognize-swipe engine '#()))
      (check-raises (raises-message? "(0.1 0.2) is not a point: (x y time), all finite reals")
        (recognize-swipe engine '((0.1 0.2))))
      (check-raises assertion-violation? (recognize-swipe engine '((0.1 0.2 +inf.0))))
      (check-raises (raises-message? "point (0.2 0.2 5) goes back in time")
        (recognize-swipe engine '((0.1 0.2 10) (0.2 0.2 5))))
      (check-raises (raises-message? "(\"a\" b) is not a list of words")
        (recognize-swipe engine computer-path '("a" b)))
      (check-raises assertion-violation? (recognize-swipe engine computer-path (list (string #\a #\nul))))
      (check-raises (raises-message? "0 is not a valid candidate count")
        (recognize-swipe engine computer-path '() 0))
      (check-raises (raises-message? "#f is not a swipe engine") (recognize-swipe #f computer-path)))))

(test "bad arguments to open are refused"
  (check-raises (raises-message? "#f is not a swipe-models value")
    (open-swipe-engine #f qwerty-layout dictionary-path))
  (check-raises (raises-message? "#f is not a key layout")
    (open-swipe-engine encoder-only #f dictionary-path))
  (check-raises (raises-message? "#f is not a path string")
    (open-swipe-engine encoder-only qwerty-layout #f))
  (check-raises (raises-message? "0 is not a valid beam width")
    (open-swipe-engine encoder-only qwerty-layout dictionary-path 0)))

(test-exit)
