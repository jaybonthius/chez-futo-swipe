(import (chezscheme) (futo-swipe) (check) (fixtures))

(define (raises-message? text)
  (lambda (c)
    (and (assertion-violation? c) (message-condition? c)
         (string=? text (if (irritants-condition? c)
                            (format "~?" (condition-message c) (condition-irritants c))
                            (condition-message c))))))

(define (swipe-error-saying? who text)
  (lambda (c)
    (and (swipe-error? c) (eq? (condition-who c) who) (string=? (condition-message c) text))))

(define (spellings-of engine dictionaries word letters)
  (let ([found (find (lambda (c) (member letters (map string-downcase (swipe-candidate-spellings c))))
                     (recognize-swipe engine qwerty-layout dictionaries (word-path word)))])
    (and found (swipe-candidate-spellings found))))

(define (letters-only spelling)
  (list->string (filter char-alphabetic? (string->list (string-downcase spelling)))))

(test "recognition returns the dictionary's spellings, most frequent first"
  (with-engine with-decoder
    (lambda (engine)
      (let ([recognize (lambda (word) (recognize-swipe engine qwerty-layout (list english) (word-path word)))])
        (check-equal? "don't" (swipe-candidate-word (car (recognize "dont"))))
        (check-equal? '("don't") (swipe-candidate-spellings (car (recognize "dont"))))
        (check-equal? "I'm" (swipe-candidate-word (car (recognize "im"))))
        (check-equal? '("it's" "its") (swipe-candidate-spellings (car (recognize "its"))))
        (check-equal? '("well" "we'll")
          (swipe-candidate-spellings
            (find (lambda (c) (string=? "well" (swipe-candidate-word c))) (recognize "well"))))))))

(test "a word list's misspellings are not offered"
  (check-equal? 146684 (swipe-dictionary-size english))
  (with-engine encoder-only
    (lambda (engine)
      (for-each
        (lambda (candidate)
          (check (not (member "im" (swipe-candidate-spellings candidate))))
          (check (not (string=? "alot" (swipe-candidate-word candidate)))))
        (append (recognize-swipe engine qwerty-layout (list english) (word-path "im") '() 8)
                (recognize-swipe engine qwerty-layout (list english) (word-path "alot") '() 8))))))

(test "a user's own words are found beside the word list's"
  (let ([mine (make-swipe-dictionary qwerty-layout '(("Zorblax" 200) ("Tuna" 250)))])
    (with-engine with-decoder
      (lambda (engine)
        (check (not (member "Zorblax"
                      (candidate-words (recognize-swipe engine qwerty-layout (list english) (word-path "zorblax"))))))
        (check-equal? "Zorblax"
          (swipe-candidate-word
            (car (recognize-swipe engine qwerty-layout (list english mine) (word-path "zorblax")))))
        (let ([candidates (recognize-swipe engine qwerty-layout (list english mine) (word-path "tuna"))])
          (check-equal? '("Tuna" "tuna") (swipe-candidate-spellings (car candidates)))
          (check-equal? 1 (length (filter (lambda (c) (string=? "tuna" (letters-only (swipe-candidate-word c))))
                                          candidates))))
        (check-equal? '("Tuna") (spellings-of engine (list mine) "tuna" "tuna"))))
    (close-swipe-dictionary mine)))

(test "a dictionary keeps only the words its layout can type"
  (let ([mine (make-swipe-dictionary qwerty-layout
                '(("hello" 10) ("Hello" 5) ("héllo" 10) ("123" 5) ("can't" 50) ("cant" 20)))])
    (check-equal? 2 (swipe-dictionary-size mine))
    (with-engine encoder-only
      (lambda (engine)
        (check-equal? '("can't" "cant") (spellings-of engine (list mine) "cant" "cant"))
        (check-equal? '("hello" "Hello") (spellings-of engine (list mine) "hello" "hello"))))
    (close-swipe-dictionary mine))
  (let ([empty (make-swipe-dictionary qwerty-layout '())])
    (check-equal? 0 (swipe-dictionary-size empty))
    (with-engine encoder-only
      (lambda (engine)
        (check-equal? '() (recognize-swipe engine qwerty-layout (list empty) computer-path))))
    (close-swipe-dictionary empty)))

(define abc-layout (make-key-layout '((#\a 0.1 0.5) (#\b 0.5 0.5) (#\c 0.9 0.5))))

(test "a dictionary built for other letters is refused"
  (let ([abc (make-swipe-dictionary abc-layout '(("cab" 100)))])
    (with-engine encoder-only
      (lambda (engine)
        (check-raises (raises-message? "#<swipe-dictionary> was built for other letters than the layout's")
          (recognize-swipe engine qwerty-layout (list english abc) computer-path))
        (check-raises assertion-violation? (recognize-swipe engine abc-layout (list english) computer-path))
        (check (pair? (recognize-swipe engine abc-layout (list abc) '((0.9 0.5 0) (0.1 0.5 50) (0.5 0.5 100)))))))
    (close-swipe-dictionary abc)))

(test "a missing or untypeable word list is a swipe error naming it"
  (let ([missing (model-path "missing.combined")])
    (check-raises (swipe-error-saying? 'load-swipe-dictionary (string-append "cannot read the dictionary " missing))
      (load-swipe-dictionary missing qwerty-layout)))
  (check-raises
    (swipe-error-saying? 'load-swipe-dictionary
      (string-append "no word of the dictionary " dictionary-path " can be typed on the layout"))
    (load-swipe-dictionary dictionary-path (make-key-layout '((#\я 0.5 0.5))))))

(test "bad words and paths are refused"
  (check-raises (raises-message? "(\"a\" 300) is not a word: (spelling frequency), frequency from 0 to 255")
    (make-swipe-dictionary qwerty-layout '(("a" 300))))
  (check-raises assertion-violation? (make-swipe-dictionary qwerty-layout '(("a"))))
  (check-raises assertion-violation? (make-swipe-dictionary qwerty-layout '((a 1))))
  (check-raises assertion-violation? (make-swipe-dictionary qwerty-layout (list (list (string #\a #\nul) 1))))
  (check-raises (raises-message? "words is not a list of words") (make-swipe-dictionary qwerty-layout 'words))
  (check-raises (raises-message? "#f is not a key layout") (make-swipe-dictionary #f '()))
  (check-raises (raises-message? "#f is not a path string") (load-swipe-dictionary #f qwerty-layout))
  (check-raises (raises-message? "#f is not a key layout") (load-swipe-dictionary dictionary-path #f)))

(test "a closed dictionary refuses use, and closing twice does nothing"
  (let ([mine (make-swipe-dictionary qwerty-layout '(("word" 100)))])
    (check (swipe-dictionary-open? mine))
    (close-swipe-dictionary mine)
    (close-swipe-dictionary mine)
    (check (not (swipe-dictionary-open? mine)))
    (check-equal? "#<swipe-dictionary closed>" (format "~s" mine))
    (with-engine encoder-only
      (lambda (engine)
        (check-raises (raises-message? "#<swipe-dictionary closed> is closed")
          (recognize-swipe engine qwerty-layout (list english mine) (word-path "word")))
        (check (pair? (recognize-swipe engine qwerty-layout (list english) (word-path "word"))))))))

(test "a dictionary dropped without closing is closed by the next load"
  (let ([dropped (weak-cons (make-swipe-dictionary qwerty-layout '(("word" 100))) '())])
    (collect (collect-maximum-generation))
    (let ([next (make-swipe-dictionary qwerty-layout '())])
      (check (swipe-dictionary? (car dropped)))
      (check (not (swipe-dictionary-open? (car dropped))))
      (close-swipe-dictionary next))))

(test-exit)
