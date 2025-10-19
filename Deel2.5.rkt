#lang racket
(require "raspi-gpio-taak.rkt")
(gpio-setup)
(define fd (gpio-i2c-setup #x1d))
(lsm303d-setup fd)


(define LSM303D_OUT_X_L_A       #x28)    ; X-axis acceleration data register (r>
(define LSM303D_OUT_X_H_A       #x29)    ; X-axis acceleration data register (r>
(define LSM303D_OUT_Y_L_A       #x2A)    ; Y-axis acceleration data register (r>
(define LSM303D_OUT_Y_H_A       #x2B)    ; Y-axis acceleration data register (r>
(define LSM303D_OUT_Z_L_A       #x2C)    ; Z-axis acceleration data register (r>
(define LSM303D_OUT_Z_H_A       #x2D)    ; Z-axis acceleration data register (r>

; This function combines the most-significant bits with the least-significant bits. it also accounts for the 2's complement and turns the number negative if needed.
(define (combine high low)
  (let ((value (+ (* high 256) low)))
    (if (> value 32767)
        (- value 65536)
        value)))

; This function rounds number to a number with 'dec' decimals.
(define (round-dec number dec)
	(/ (round (* number (expt 10 dec))) (expt 10 dec)))

; This is the function that displays a list of the x, y and z accelerations
(define (lsm303d-acceleration)
  (let loop ((i 0))
  (when (< i 200)a
    (let  ((x-accel (round-dec (/ (combine (gpio-i2c-read-reg8 fd LSM303D_OUT_X_H_A) (gpio-i2c-read-reg8 fd LSM303D_OUT_X_L_A)) 16384.0) 2))
          (y-accel (round-dec (/ (combine (gpio-i2c-read-reg8 fd LSM303D_OUT_Y_H_A) (gpio-i2c-read-reg8 fd LSM303D_OUT_Y_L_A)) 16384.0) 2))
          (z-accel (round-dec (/ (combine (gpio-i2c-read-reg8 fd LSM303D_OUT_Z_H_A) (gpio-i2c-read-reg8 fd LSM303D_OUT_Z_L_A)) 16384.0) 2)))
      (display (list x-accel y-accel z-accel))
      (newline)
      (gpio-delay-ms 100))
    (loop (+ i 1)))))

(lsm303d-acceleration)
