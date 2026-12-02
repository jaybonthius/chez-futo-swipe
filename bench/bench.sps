(import (chezscheme) (futo-swipe) (fixtures))

(define (now-ms)
  (let ([t (current-time 'time-monotonic)])
    (+ (* 1000.0 (time-second t)) (/ (time-nanosecond t) 1e6))))

(define (time-ms thunk)
  (let ([start (now-ms)])
    (thunk)
    (- (now-ms) start)))

(define words '("hello" "world" "keyboard" "the" "quick" "brown" "swipe" "scheme" "computer"))
(define paths (cons computer-path (map word-path words)))
(define context '("this" "is" "a"))
(define rounds 20)

(define (bench name models beam-width context)
  (let* ([engine #f]
         [load (time-ms (lambda () (set! engine (open-swipe-engine models qwerty-layout dictionary-path beam-width))))])
    (for-each (lambda (path) (recognize-swipe engine path context)) paths)
    (let ([times (map (lambda (round)
                        (/ (time-ms (lambda () (for-each (lambda (path) (recognize-swipe engine path context)) paths)))
                           (length paths)))
                      (iota rounds))])
      (printf "~a, beam ~a: open ~a ms; per word best ~,2f ms, mean ~,2f ms\n" name beam-width (exact (round load))
        (apply min times) (/ (apply + times) rounds)))
    (close-swipe-engine engine)))

(printf "~a paths, ~a rounds\n" (length paths) rounds)
(for-each
  (lambda (beam-width)
    (bench "encoder" encoder-only beam-width '())
    (bench "encoder and decoder" with-decoder beam-width '())
    (bench "all three, three words of context" with-context beam-width context))
  '(100 300))
