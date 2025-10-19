#lang racket
(require "raspi-gpio-taak.rkt")
(gpio-setup)
(gpio-mcp23017-setup 100 #x20)
(define fd (gpio-i2c-setup #x1d))
(lsm303d-setup fd)


(define LSM303D_OUT_X_L_A       #x28)    ; X-axis acceleration data register (r>
(define LSM303D_OUT_X_H_A       #x29)    ; X-axis acceleration data register (r>
(define LSM303D_OUT_Y_L_A       #x2A)    ; Y-axis acceleration data register (r>
(define LSM303D_OUT_Y_H_A       #x2B)    ; Y-axis acceleration data register (r>
(define LSM303D_OUT_Z_L_A       #x2C)    ; Z-axis acceleration data register (r>
(define LSM303D_OUT_Z_H_A       #x2D)    ; Z-axis acceleration data register (r>
(define i-pins (vector 106 104 102))
(define j-pins (vector 109 112 114))

; Set all the necessary pins to output mode
(gpio-set-pin-mode 106 'output)
(gpio-set-pin-mode 104 'output)
(gpio-set-pin-mode 102 'output)
(gpio-set-pin-mode 109 'output)
(gpio-set-pin-mode 112 'output)
(gpio-set-pin-mode 114 'output)



; This let all the different procedures needed for the 'game' to work. It also containt both the accels (which is a list of the current x, y and z acceleration values) and the grid (that is used in the 3x3-display to turn the right light on) 
(let ((accels 0)
      (grid (vector (make-vector 3 0)
                    (make-vector 3 0)
		    (make-vector 3 0))))


; This function resets the grid so all lights are turned off again
(define (reset-grid!)
	(set! grid (vector (make-vector 3 0)
                           (make-vector 3 0)
                           (make-vector 3 0)))) 


; This function combines the most significant bits and the least significant bits to 16-bits. It also uses the 2's complement to turn the number negative or positive
(define (combine high low)
  (let ((value (+ (* high 256) low)))
    (if (> value 32767)
        (- value 65536)
        value)))

(define (round-dec number dec)
        (/ (round (* number (expt 10 dec))) 100.0))



(define (loop i)
  (when (< i 1000)
    (let  ((x-accel (round-dec (/ (combine (gpio-i2c-read-reg8 fd LSM303D_OUT_X_H_A) (gpio-i2c-read-reg8 fd LSM303D_OUT_X_L_A)) 16384.0) 2))
          (y-accel (round-dec (/ (combine (gpio-i2c-read-reg8 fd LSM303D_OUT_Y_H_A) (gpio-i2c-read-reg8 fd LSM303D_OUT_Y_L_A)) 16384.0) 2))
          (z-accel (round-dec (/ (combine (gpio-i2c-read-reg8 fd LSM303D_OUT_Z_H_A) (gpio-i2c-read-reg8 fd LSM303D_OUT_Z_L_A)) 16384.0) 2)))
      (set! accels (list x-accel y-accel z-accel))
      (reset-grid!)
      (make-drawing accels)
      (3x3-display grid)      
    (loop (+ i 1)))))


(define (make-drawing accels)
  (let ((position (cons (cond ((> (car accels) 0.25) 'left)
                              ((< (car accels) -0.25) 'right)
                              (else 'middle-column))
                        (cond ((> (cadr accels) 0.25) 'bottom)
                              ((< (cadr accels) -0.25) 'top)
                              (else 'middle-row)))))
    (vector-set! grid (cond ((eq? (cdr position) 'top) 0)
                            ((eq? (cdr position) 'middle-row) 1)
                            ((eq? (cdr position) 'bottom) 2))
                      (cond ((eq? (car position) 'left) #(1 0 0))
                            ((eq? (car position) 'middle-column) #(0 1 0))
                            ((eq? (car position) 'right) #(0 0 1))))))

; This function is an adapted version of the original 3x3-display I wrote for Deel1. This display stops checking for lights that should be turned on when it has found the 1 light that must be turned on. 
; This way I avoid unnecessary searching through the vector and flickering. I use the lampOff boolean for this.
(define (3x3-display pat)
  (gpio-digital-write (vector-ref i-pins 0) 0)
  (gpio-digital-write (vector-ref i-pins 1) 0)
  (gpio-digital-write (vector-ref i-pins 2) 0)
  (gpio-digital-write (vector-ref j-pins 0) 0)
  (gpio-digital-write (vector-ref j-pins 1) 0)
  (gpio-digital-write (vector-ref j-pins 2) 0)

  (define (outer-loop i)
    (let ((lampOn #f))
      (define (inner-loop j)
        (cond ((< j 3)
               (if (= (vector-ref (vector-ref pat i) j) 1)
                   (begin (gpio-digital-write (vector-ref j-pins j) 0)
                          (set! lampOn #t))
                   (gpio-digital-write (vector-ref j-pins j) 1))
                 (inner-loop (+ j 1)))
              (else
               (if lampOn
                     (gpio-digital-write (vector-ref i-pins i) 1)
                     #f)
               (outer-loop (+ i 1)))))

      (cond ((and (< i 3) (not lampOn))
             (inner-loop 0))
            (else #f)) ))
    (outer-loop 0))

(loop 0))
