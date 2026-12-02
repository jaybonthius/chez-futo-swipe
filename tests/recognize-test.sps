(import (chezscheme) (futo-swipe) (check) (fixtures))

(define words '("hello" "world" "keyboard" "the" "quick" "brown" "swipe" "scheme" "computer"))

(define (recognize engine path . rest)
  (apply recognize-swipe engine qwerty-layout (list english) path rest))

(define (shift-times path by)
  (map (lambda (point) (list (car point) (cadr point) (+ (caddr point) by))) path))

(define model-sets (list encoder-only with-decoder with-context))

(test "each model set ranks the word of a synthesised path in its top four"
  (for-each
    (lambda (models)
      (with-engine models
        (lambda (engine)
          (for-each
            (lambda (word)
              (let ([found (candidate-words (recognize engine (word-path word)))])
                (check-equal? 4 (length found))
                (check-equal? word (if (member word found) word found))))
            words))))
    model-sets))

(test "each model set ranks the word of a recorded swipe first"
  (for-each
    (lambda (models)
      (with-engine models
        (lambda (engine)
          (check-equal? "computer" (car (candidate-words (recognize engine computer-path)))))))
    model-sets))

(test "a layout written row by row reads as the same layout written a to z"
  (let ([rows (make-key-layout qwerty-centers)]
        [alphabetical (make-key-layout (sort (lambda (a b) (char<? (car a) (car b))) qwerty-centers))])
    (for-each
      (lambda (models)
        (with-engine models
          (lambda (engine)
            (for-each
              (lambda (path)
                (let ([by-rows (recognize-swipe engine rows (list english) path)])
                  (check-equal? (candidate-words (recognize-swipe engine alphabetical (list english) path))
                    (candidate-words by-rows))
                  (check (member "keyboard" (candidate-words (recognize-swipe engine rows (list english)
                                                               (word-path "keyboard")))))))
              (list computer-path (word-path "world"))))))
      model-sets)))

;; The same letters, with the keys drawn closer together.
(define narrow-keys
  (map (lambda (key) (list (car key) (+ 0.2 (* 0.6 (cadr key))) (caddr key))) qwerty-centers))

(test "one engine serves two layouts, in turn"
  (let ([narrow (make-key-layout narrow-keys)])
    (with-engine with-decoder
      (lambda (engine)
        (let ([before (recognize engine (word-path "keyboard"))]
              [on-narrow (recognize-swipe engine narrow (list english) (keys-path narrow-keys "keyboard"))]
              [after (recognize engine (word-path "keyboard"))])
          (check-equal? "keyboard" (car (candidate-words on-narrow)))
          (check-equal? (map swipe-candidate-score before) (map swipe-candidate-score after))
          (check-equal? (candidate-words before) (candidate-words after)))))))

(define cyrillic-keys
  '((#\й 0.05 0.167) (#\ц 0.14 0.167) (#\у 0.23 0.167) (#\к 0.32 0.167) (#\е 0.41 0.167)
    (#\н 0.50 0.167) (#\г 0.59 0.167) (#\ш 0.68 0.167) (#\щ 0.77 0.167) (#\з 0.86 0.167)
    (#\х 0.95 0.167) (#\ф 0.05 0.500) (#\ы 0.14 0.500) (#\в 0.23 0.500) (#\а 0.32 0.500)
    (#\п 0.41 0.500) (#\р 0.50 0.500) (#\о 0.59 0.500) (#\л 0.68 0.500) (#\д 0.77 0.500)
    (#\ж 0.86 0.500) (#\э 0.95 0.500) (#\я 0.14 0.833) (#\ч 0.23 0.833) (#\с 0.32 0.833)
    (#\м 0.41 0.833) (#\и 0.50 0.833) (#\т 0.59 0.833) (#\ь 0.68 0.833) (#\б 0.77 0.833)
    (#\ю 0.86 0.833)))

(test "the encoder reads a layout and dictionary of other letters, capitals included"
  (let* ([layout (make-key-layout cyrillic-keys)]
         [russian (make-swipe-dictionary layout
                    '(("мир" 200) ("Москва" 180) ("мама" 150) ("рим" 120) ("мыло" 90) ("сок" 140)))])
    (check-equal? 6 (swipe-dictionary-size russian))
    (with-engine encoder-only
      (lambda (engine)
        (check-equal? "мир"
          (car (candidate-words (recognize-swipe engine layout (list russian) (keys-path cyrillic-keys "мир")))))
        (check-equal? "Москва"
          (car (candidate-words
                 (recognize-swipe engine layout (list russian) (keys-path cyrillic-keys "москва")))))))
    (close-swipe-dictionary russian)))

(test "the words before a swipe rerank its candidates"
  (with-engine with-context
    (lambda (engine)
      (let ([path (word-path "quick")])
        (check-equal? "wick" (car (candidate-words (recognize engine path))))
        (check-equal? "quick" (car (candidate-words (recognize engine path '("a" "very")))))))))

(test "candidates carry scores and come in the number asked for"
  (with-engine with-decoder
    (lambda (engine)
      (let ([candidates (recognize engine (word-path "keyboard") '() 8)])
        (check-equal? 8 (length candidates))
        (check (for-all flonum? (map swipe-candidate-score candidates)))
        (check (apply >= (map swipe-candidate-score candidates))))
      (check-equal? 1 (length (recognize engine (word-path "keyboard") '() 1))))))

(test "a path's times may start anywhere"
  (with-engine encoder-only
    (lambda (engine)
      (check-equal? (candidate-words (recognize engine computer-path))
        (candidate-words (recognize engine (shift-times computer-path 86400000)))))))

(test "a touch without movement still yields candidates"
  (with-engine encoder-only
    (lambda (engine)
      (check (pair? (recognize engine '((0.45 0.167 0)))))
      (check (pair? (recognize engine '((0.45 0.167 0) (0.45 0.167 0))))))))

(test-exit)
