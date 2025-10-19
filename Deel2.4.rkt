#lang racket
(require "raspi-gpio-taak.rkt")
(gpio-setup)
(define fd (gpio-i2c-setup #x1d))
(lsm303d-setup fd)		


; This function displays the temperature in °C
(define (lsm303d-temperature)
  (define (loop i)
    (when (< i 500)
      (let ((temp (+ (* (modulo (gpio-i2c-read-reg8 fd #x6) 16) 256) (gpio-i2c-read-reg8 fd #x5))))
       (display (+ (/ (round (* (/ temp 8) 100.0)) 100.0) 25))
	(display " °C")
	(newline))
	 (gpio-delay-ms 50)
      (loop (+ i 1))))
  (loop 0))

(lsm303d-temperature)
