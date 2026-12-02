(library (futo-swipe)
  (export
    ;; Keyboards
    make-key-layout key-layout? qwerty-layout

    ;; Models
    swipe-models swipe-models?

    ;; Engines and recognition
    open-swipe-engine swipe-engine? swipe-engine-open? close-swipe-engine
    recognize-swipe swipe-candidate? swipe-candidate-word swipe-candidate-score

    ;; Errors
    &swipe-error swipe-error?)
  (import (chezscheme) (futo-swipe native))

  (define-condition-type &swipe-error &error make-swipe-error swipe-error?)

  (define (raise-swipe-error who message)
    (raise (condition (make-swipe-error) (make-who-condition who)
             (make-message-condition message))))

  (define int-max #x7fffffff)

  (define (count? x) (and (fixnum? x) (fx<= 1 x int-max)))
  (define (finite-real? x) (and (real? x) (finite? x)))
  (define (unit-real? x) (and (finite-real? x) (<= 0 x 1)))

  (define (string->c who s)
    (cond
      [(not s) #f]
      [(not (string? s)) (assertion-violationf who "~s is not a string" s)]
      [else
       (let loop ([i 0])
         (when (fx< i (string-length s))
           (when (char=? (string-ref s i) #\nul)
             (assertion-violationf who "~s contains a NUL character" s))
           (loop (fx+ i 1))))
       (let* ([utf8 (string->utf8 s)] [n (bytevector-length utf8)]
              [c (make-bytevector (fx+ n 1) 0)])
         (bytevector-copy! utf8 0 c 0 n)
         c)]))

  (define (c-buffer->string buffer)
    (let loop ([n 0])
      (if (fx= (bytevector-u8-ref buffer n) 0)
          (let ([text (make-bytevector n)])
            (bytevector-copy! buffer 0 text 0 n)
            (utf8->string text))
          (loop (fx+ n 1)))))

  (define (make-floats n) (make-bytevector (fx* 4 n)))
  (define (floats-set! floats i x) (bytevector-ieee-single-native-set! floats (fx* 4 i) x))

  ;; lock-object counts, so one object may be named twice.
  (define-syntax with-locked
    (syntax-rules ()
      [(_ (x ...) e1 e2 ...)
       (dynamic-wind
         (lambda () (lock-object x) ...)
         (lambda () e1 e2 ...)
         (lambda () (unlock-object x) ...))]))

  ;; swipe-library's dictionary indexes each node's children by key in a
  ;; fixed array of 48.
  (define maximum-key-count 48)

  (define-record-type (key-layout make-key-layout-record key-layout?)
    (nongenerative) (sealed #t)
    (fields letters xs ys count))

  (define (make-key-layout keys)
    (define who 'make-key-layout)
    (define (key? key)
      (and (list? key) (fx= (length key) 3)
           (char? (car key)) (unit-real? (cadr key)) (unit-real? (caddr key))))
    (unless (and (list? keys) (pair? keys)) (assertion-violationf who "~s is not a non-empty list of keys" keys))
    (for-each
      (lambda (key)
        (unless (key? key)
          (assertion-violationf who "~s is not a key: (character x y), with x and y from 0 to 1" key))
        (unless (char=? (car key) (char-downcase (car key)))
          (assertion-violationf who "~s is not a lower-case letter" (car key))))
      keys)
    (let ([n (length keys)])
      (unless (fx<= n maximum-key-count)
        (assertion-violationf who "~s keys are more than the ~s a layout may have" n maximum-key-count))
      (let loop ([keys keys] [seen '()])
        (unless (null? keys)
          (let ([c (caar keys)])
            (when (memv c seen) (assertion-violationf who "~s names two keys" c))
            (loop (cdr keys) (cons c seen)))))
      (let ([xs (make-floats n)] [ys (make-floats n)])
        (let loop ([keys keys] [i 0])
          (unless (null? keys)
            (floats-set! xs i (cadr (car keys)))
            (floats-set! ys i (caddr (car keys)))
            (loop (cdr keys) (fx+ i 1))))
        (make-key-layout-record (string->c who (list->string (map car keys))) xs ys n))))

  ;; The letters in alphabetical order, as the English decoder model reads
  ;; them; the coordinates are swipe-library's own default.
  (define qwerty-layout
    (make-key-layout
      '((#\a 0.10 0.500) (#\b 0.60 0.833) (#\c 0.40 0.833) (#\d 0.30 0.500) (#\e 0.25 0.167)
        (#\f 0.40 0.500) (#\g 0.50 0.500) (#\h 0.60 0.500) (#\i 0.75 0.167) (#\j 0.70 0.500)
        (#\k 0.80 0.500) (#\l 0.90 0.500) (#\m 0.80 0.833) (#\n 0.70 0.833) (#\o 0.85 0.167)
        (#\p 0.95 0.167) (#\q 0.05 0.167) (#\r 0.35 0.167) (#\s 0.20 0.500) (#\t 0.45 0.167)
        (#\u 0.65 0.167) (#\v 0.50 0.833) (#\w 0.15 0.167) (#\x 0.30 0.833) (#\y 0.55 0.167)
        (#\z 0.20 0.833))))

  (define-record-type swipe-models-record
    (nongenerative) (sealed #t)
    (fields encoder decoder context-model context-vocabulary scoring))

  (define (swipe-models? x) (swipe-models-record? x))

  (define (checked-swipe-models encoder decoder context-model context-vocabulary scoring)
    (define who 'swipe-models)
    (for-each
      (lambda (path)
        (unless (or (not path) (string? path)) (assertion-violationf who "~s is not a path string" path)))
      (list encoder decoder context-model context-vocabulary scoring))
    (unless (eq? (not context-model) (not context-vocabulary))
      (assertion-violationf who "a context model and its vocabulary go together, not ~s and ~s"
        context-model context-vocabulary))
    (make-swipe-models-record encoder decoder context-model context-vocabulary scoring))

  ;; The paths are evaluated in the order written.
  (define-syntax swipe-models
    (lambda (x)
      (define names '(encoder decoder context-model context-vocabulary scoring))
      (syntax-case x ()
        [(_ [name path] ...)
         (for-all identifier? #'(name ...))
         (let ([given (syntax->datum #'(name ...))])
           (let loop ([given given] [seen '()])
             (unless (null? given)
               (unless (memq (car given) names)
                 (syntax-violation 'swipe-models (format "unknown model ~s" (car given)) x))
               (when (memq (car given) seen)
                 (syntax-violation 'swipe-models (format "model ~s given twice" (car given)) x))
               (loop (cdr given) (cons (car given) seen))))
           (unless (memq 'encoder given)
             (syntax-violation 'swipe-models "an encoder is required" x))
           (with-syntax ([(temporary ...) (generate-temporaries #'(name ...))])
             (with-syntax ([(argument ...)
                            (map (lambda (wanted)
                                   (let loop ([given given] [temporaries #'(temporary ...)])
                                     (cond
                                       [(null? given) #'#f]
                                       [(eq? (car given) wanted) (car temporaries)]
                                       [else (loop (cdr given) (cdr temporaries))])))
                                 names)])
               #'(let* ([temporary path] ...) (checked-swipe-models argument ...)))))]
        [_ (syntax-violation 'swipe-models "expected (swipe-models [encoder path] [name path] ...)" x)])))

  ;; Calls on one engine are serialised: swipe-library's engine is not safe
  ;; for concurrent use.
  (define-record-type swipe-engine
    (nongenerative) (sealed #t)
    (fields (mutable address) mutex))

  (define engines (make-guardian))

  (define (close-dropped-engines!)
    (let ([engine (engines)])
      (when engine
        (close-swipe-engine engine)
        (close-dropped-engines!))))

  (define message-size 1024)

  (define open-swipe-engine
    (case-lambda
      [(models layout dictionary) (open-swipe-engine models layout dictionary 100)]
      [(models layout dictionary beam-width)
       (define who 'open-swipe-engine)
       (unless (swipe-models-record? models) (assertion-violationf who "~s is not a swipe-models value" models))
       (unless (key-layout? layout) (assertion-violationf who "~s is not a key layout" layout))
       (unless (string? dictionary) (assertion-violationf who "~s is not a path string" dictionary))
       (unless (count? beam-width) (assertion-violationf who "~s is not a valid beam width" beam-width))
       (close-dropped-engines!)
       (let ([encoder (string->c who (swipe-models-record-encoder models))]
             [decoder (string->c who (swipe-models-record-decoder models))]
             [context-model (string->c who (swipe-models-record-context-model models))]
             [context-vocabulary (string->c who (swipe-models-record-context-vocabulary models))]
             [scoring (string->c who (swipe-models-record-scoring models))]
             [letters (key-layout-letters layout)]
             [xs (key-layout-xs layout)]
             [ys (key-layout-ys layout)]
             [c-dictionary (string->c who dictionary)]
             [message (make-bytevector message-size 0)])
         (let ([address (with-locked (encoder decoder context-model context-vocabulary scoring
                                       letters xs ys c-dictionary message)
                          (shim-open encoder decoder context-model context-vocabulary scoring
                            letters xs ys (key-layout-count layout) c-dictionary beam-width
                            message message-size))])
           (when (eqv? address 0) (raise-swipe-error who (c-buffer->string message)))
           (let ([engine (make-swipe-engine address (make-mutex))])
             (engines engine)
             engine)))]))

  (define (check-engine who engine)
    (unless (swipe-engine? engine) (assertion-violationf who "~s is not a swipe engine" engine)))

  (define (swipe-engine-open? engine)
    (check-engine 'swipe-engine-open? engine)
    (with-mutex (swipe-engine-mutex engine) (not (eqv? (swipe-engine-address engine) 0))))

  (define (close-swipe-engine engine)
    (check-engine 'close-swipe-engine engine)
    (with-mutex (swipe-engine-mutex engine)
      (let ([address (swipe-engine-address engine)])
        (unless (eqv? address 0)
          (swipe-engine-address-set! engine 0)
          (shim-close address)))))

  (define-record-type swipe-candidate
    (nongenerative) (sealed #t)
    (fields word score))

  (define (point? point)
    (and (list? point) (fx= (length point) 3) (for-all finite-real? point)))

  ;; Times may start anywhere; swipe-library counts them from the first.
  (define (path-floats who path)
    (unless (and (list? path) (pair? path))
      (assertion-violationf who "~s is not a non-empty list of points" path))
    (let* ([n (length path)] [xs (make-floats n)] [ys (make-floats n)] [times (make-floats n)])
      (let loop ([points path] [i 0] [start #f] [previous #f])
        (unless (null? points)
          (let ([point (car points)])
            (unless (point? point)
              (assertion-violationf who "~s is not a point: (x y time), all finite reals" point))
            (let ([stamp (caddr point)])
              (when (and previous (< stamp previous))
                (assertion-violationf who "point ~s goes back in time" point))
              (let ([start (or start stamp)])
                (floats-set! xs i (car point))
                (floats-set! ys i (cadr point))
                (floats-set! times i (- stamp start))
                (loop (cdr points) (fx+ i 1) start stamp))))))
      (values n xs ys times)))

  (define (context-bytes who context)
    (unless (and (list? context) (for-all string? context))
      (assertion-violationf who "~s is not a list of words" context))
    (call-with-bytevector-output-port
      (lambda (port)
        (for-each (lambda (word) (put-bytevector port (string->c who word))) context))))

  (define recognize-swipe
    (case-lambda
      [(engine path) (recognize-swipe engine path '() 4)]
      [(engine path context) (recognize-swipe engine path context 4)]
      [(engine path context count)
       (define who 'recognize-swipe)
       (check-engine who engine)
       (unless (count? count) (assertion-violationf who "~s is not a valid candidate count" count))
       (let-values ([(n xs ys times) (path-floats who path)])
         (let ([words (context-bytes who context)] [message (make-bytevector message-size 0)])
           (with-mutex (swipe-engine-mutex engine)
             (let ([address (swipe-engine-address engine)])
               (when (eqv? address 0) (assertion-violationf who "~s is closed" engine))
               (let ([found (with-locked (xs ys times words message)
                              (shim-recognize address xs ys times n words (length context) count 0
                                message message-size))])
                 (when (fx< found 0) (raise-swipe-error who (c-buffer->string message)))
                 (let loop ([i (fx- found 1)] [candidates '()])
                   (if (fx< i 0)
                       candidates
                       (loop (fx- i 1)
                         (cons (make-swipe-candidate (shim-word address i) (shim-score address i))
                               candidates)))))))))]))

  (record-writer (record-type-descriptor swipe-engine)
    (lambda (engine port write)
      (display (if (eqv? (swipe-engine-address engine) 0) "#<swipe-engine closed>" "#<swipe-engine>")
        port))))
