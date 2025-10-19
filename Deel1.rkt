#lang racket
(require "raspi-gpio.rkt")
(gpio-setup)
(gpio-mcp23017-setup 100 #x20)

(gpio-set-pin-mode 106 'output)
(gpio-set-pin-mode 104 'output)
(gpio-set-pin-mode 102 'output)
(gpio-set-pin-mode 109 'output)
(gpio-set-pin-mode 112 'output)
(gpio-set-pin-mode 114 'output)



(define pat1 #(#(1 0 1)
               #(0 1 0)
               #(1 0 1)))

(define pat2 #(#(1 1 1)
               #(1 0 1)
               #(1 1 1)))

(define pat3 #(#(0 1 0)
               #(1 1 1)
               #(0 1 0)))


(define i-pins (vector 106 104 102))
(define j-pins (vector 109 112 114))

; This function displays a 3x3 pattern. It works row per row. It checks if there is a light that must be turned off, for that light it sends a 0 signal through the corresponding column of that light.
(define (3x3-display pat)
  (define (outer-loop i)
    (define (inner-loop j)
      (cond ((< j 3)
	     (if (= (vector-ref (vector-ref pat i) j) 1)
	         (gpio-digital-write (vector-ref j-pins j) 0)
	         (gpio-digital-write (vector-ref j-pins j) 1))
                 (inner-loop (+ j 1)))
            (else
(gpio-digital-write (vector-ref i-pins i) 1)
 (outer-loop (+ i 1)))))
    (cond ((< i 3)
           (gpio-digital-write (vector-ref i-pins 0) 0)
           (gpio-digital-write (vector-ref i-pins 1) 0)
           (gpio-digital-write (vector-ref i-pins 2) 0)
           (gpio-digital-write (vector-ref j-pins 0) 0)
           (gpio-digital-write (vector-ref j-pins 1) 0)
           (gpio-digital-write (vector-ref j-pins 2) 0)
           (inner-loop 0))
          (else #f)))
    (outer-loop 0))


(define (display-pat pat)
(do ((i 0 (+ i 1)))
  ((= i 250))   
  (3x3-display pat)
  (gpio-digital-write (vector-ref i-pins 0) 0)
  (gpio-digital-write (vector-ref i-pins 1) 0)
  (gpio-digital-write (vector-ref i-pins 2) 0)
  (gpio-digital-write (vector-ref j-pins 0) 0)
  (gpio-digital-write (vector-ref j-pins 1) 0)
  (gpio-digital-write (vector-ref j-pins 2) 0)))


(begin
	(display-pat pat1)
	(display-pat pat2)
	(display-pat pat3))
