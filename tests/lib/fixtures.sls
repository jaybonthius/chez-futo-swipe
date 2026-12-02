(library (fixtures)
  (export model-path dictionary-path encoder-only with-decoder with-context with-engine
          english qwerty-centers keys-path word-path computer-path candidate-words)
  (import (chezscheme) (futo-swipe))

  (define (model-path name)
    (let ([directory (getenv "FUTO_SWIPE_MODELS")])
      (unless directory (error 'model-path "FUTO_SWIPE_MODELS is not set; run the tests with make"))
      (string-append directory "/" name)))

  (define dictionary-path (model-path "en_wordlist.combined"))

  (define encoder-only
    (swipe-models [encoder (model-path "honorable_sturgeon/model_fp32.pte")]))

  (define with-decoder
    (swipe-models
      [encoder (model-path "honorable_sturgeon/model_fp32.pte")]
      [decoder (model-path "magic_macaw/model_fp32.pte")]))

  (define with-context
    (swipe-models
      [encoder (model-path "honorable_sturgeon/model_fp32.pte")]
      [decoder (model-path "magic_macaw/model_fp32.pte")]
      [context-model (model-path "chosen_planarian/context_lm.pte")]
      [context-vocabulary (model-path "chosen_planarian/vocab.txt")]
      [scoring (model-path "scoring.json")]))

  (define (with-engine models proc)
    (let ([engine (open-swipe-engine models)])
      (dynamic-wind void (lambda () (proc engine)) (lambda () (close-swipe-engine engine)))))

  (define english (load-swipe-dictionary dictionary-path qwerty-layout))

  (define (candidate-words candidates) (map swipe-candidate-word candidates))

  (define qwerty-centers
    '((#\q 0.05 0.167) (#\w 0.15 0.167) (#\e 0.25 0.167) (#\r 0.35 0.167) (#\t 0.45 0.167)
      (#\y 0.55 0.167) (#\u 0.65 0.167) (#\i 0.75 0.167) (#\o 0.85 0.167) (#\p 0.95 0.167)
      (#\a 0.10 0.500) (#\s 0.20 0.500) (#\d 0.30 0.500) (#\f 0.40 0.500) (#\g 0.50 0.500)
      (#\h 0.60 0.500) (#\j 0.70 0.500) (#\k 0.80 0.500) (#\l 0.90 0.500)
      (#\z 0.20 0.833) (#\x 0.30 0.833) (#\c 0.40 0.833) (#\v 0.50 0.833) (#\b 0.60 0.833)
      (#\n 0.70 0.833) (#\m 0.80 0.833)))

  ;; The finger slows at each key as a hand does: at a steady speed the
  ;; decoder model misreads some words.
  (define (keys-path keys word)
    (let* ([centers (map (lambda (c) (cdr (assv c keys))) (string->list word))]
           [speed 0.002] [step 8] [start 1000000])
      (let loop ([from (car centers)] [rest (cdr centers)] [stamp start]
                 [points (list (list (car (car centers)) (cadr (car centers)) start))])
        (if (null? rest)
            (reverse points)
            (let* ([to (car rest)]
                   [dx (- (car to) (car from))] [dy (- (cadr to) (cadr from))]
                   [steps (max 1 (exact (ceiling (/ (sqrt (+ (* dx dx) (* dy dy))) speed step))))])
              (let segment ([i 1] [stamp stamp] [points points])
                (if (> i steps)
                    (loop to (cdr rest) stamp points)
                    (let* ([u (/ i steps)] [f (* u u (- 3 (* 2 u)))] [stamp (+ stamp step)])
                      (segment (+ i 1) stamp
                        (cons (list (+ (car from) (* f dx)) (+ (cadr from) (* f dy)) stamp) points))))))))))

  (define (word-path word) (keys-path qwerty-centers word))

  ;; A recorded swipe of "computer", from the FUTO Swipe model card's example.
  (define computer-path
    (map list
      '(0.4141 0.4478 0.5 0.5741 0.6599 0.7256 0.7744 0.8098 0.8485 0.867
        0.8737 0.8653 0.8418 0.8182 0.8098 0.7963 0.7946 0.8081 0.8418 0.8704
        0.9057 0.9259 0.9545 0.9697 0.968 0.9529 0.9141 0.8468 0.7811 0.7273
        0.6869 0.6616 0.6582 0.6431 0.6061 0.5572 0.5067 0.4663 0.4495 0.4461
        0.4411 0.4192 0.3872 0.362 0.3283 0.2795 0.2391 0.2323 0.2407 0.2593
        0.2879 0.3249 0.3468 0.3569)
      '(0.8991 0.858 0.7876 0.6702 0.5352 0.4237 0.3357 0.2653 0.1655 0.142
        0.142 0.2183 0.3709 0.588 0.7347 0.8462 0.8697 0.811 0.6115 0.4707
        0.3122 0.2066 0.1303 0.1068 0.1068 0.1068 0.1185 0.1596 0.1772 0.1772
        0.1772 0.189 0.189 0.189 0.1831 0.189 0.189 0.189 0.189 0.189
        0.1831 0.1831 0.1831 0.1831 0.1831 0.1948 0.189 0.1948 0.189 0.189
        0.189 0.1831 0.1831 0.1831)
      '(0 100 149 197 246 297 348 399 449 498 548 598 648 698 749 799
        849 949 999 1047 1100 1152 1197 1248 1314 1364 1414 1465 1515 1565
        1614 1666 1715 1851 1898 1951 1998 2049 2097 2165 2231 2279 2331
        2382 2431 2481 2532 2584 2649 2700 2751 2798 2848 2899))))
