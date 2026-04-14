; Kamile Vaicekonis
; CSC 3310
; fourpoints.scm

; POINT
; This function defines an x-coordinate and a y-coordinate to represent a point
(define (make-point x-cor y-cor)
    (cons x-cor y-cor))

; GET X
; This function returns the x-coordinate of a point
(define (get-x-point point)
    (car point))

; GET Y
; This function returns the y-coordinate of a point
(define (get-y-point point)
    (cdr point))

; IS LINE
; This function checks to see if the three points lie on the same line.
; It does so by checking if the slope of the two lines are equal.
; This function returns #t if colinear and #f if not.
(define (is-line point1 point2 point3)
    (equal? (* (- (get-y-point point2) (get-y-point point1)) (- (get-x-point point3) (get-x-point point2)))
        (* (- (get-y-point point3) (get-y-point point2)) (- (get-x-point point2) (get-x-point point1)))))

; DISTANCE
; This function represents the distance formula, rewritten to handle division by zero.
; It calculates the distance between the two parameter points and returns the value.
(define (distance point1 point2)
    (sqrt(+ (* (- (get-x-point point2) (get-x-point point1)) (- (get-x-point point2) (get-x-point point1)))
    (* (- (get-y-point point2) (get-y-point point1)) (- (get-y-point point2) (get-y-point point1))))))

; TRIANGLE PERIMETER
; This function calculates the perimeter of a triangle by adding the distance between the 3 points and returning
; the result.
(define (triangle-perimeter point1 point2 point3)
    (+ (+ (distance point1 point2) (distance point2 point3)) (distance point1 point3)))

; TRIANGLE AREA
; This function calculates the area of a triangle by using the formula A = 1/2 * |(x1(y2-y3) + x2(y3-y1) + x3(y1-y2))|
; It returns the area of the triangle.
(define (triangle-area point1 point2 point3)
    (* 0.5 (abs (+ (* (get-x-point point1) (- (get-y-point point2) (get-y-point point3)))
        (* (get-x-point point2) (- (get-y-point point3) (get-y-point point1)))
        (* (get-x-point point3) (- (get-y-point point1) (get-y-point point2)))))))

; SQUARE PERIMETER
; This function calculates the perimeter of a square by adding together the distance between the provided points.
(define (square-perimeter point1 point2 point3 point4)
    (+ (+ (+ (distance point1 point2) (distance point2 point3)) (distance point3 point4)) (distance point1 point4)))

; SQUARE AREA
; The area of a square is calculated by multiplying a side by another side, this is returned by the function.
(define (square-area point1 point2 point3 point4)
    (* (distance point1 point2) (distance point3 point4)))

; IS SQUARE
; This function checks to make sure the distance between all of the points are the same and that their diagonals
; are equivalent to determine if the points create a square. If this is true, the function returns #t, if false #f.
(define (is-square point1 point2 point3 point4)
    (and (= (distance point1 point2) (distance point2 point3))
    (= (distance point2 point3) (distance point3 point4))
    (= (distance point3 point4) (distance point1 point4))
    (= (distance point2 point4) (distance point1 point3))))

; PROCESS SQUARE
; This function checks to make sure that the four points form a square. If so, it calculates the distance of a side
; length of a square, perimeter, and area.
; #!unspecific error, unsure why
(define (process-square point1 point2 point3 point4)
    (if (is-square point1 point2 point3 point4)
        (begin
        (display "Side = ")
        (display (/ (round (* (distance point1 point2) 100000)) 100000.0))
        (newline)
        (display "Perimeter = ")
        (display (/ (round (* (square-perimeter point1 point2 point3 point4) 100000)) 100000.0))
        (newline)
        (display "Area = ")
        (display (/ (round (* (square-area point1 point2 point3 point4) 100000)) 100000.0))
        (newline))
        (begin
        (display "Not a Square."))))

; TRIANGLE ANGLE
; This function calculates the angle of a triangle. I made it becuase it is necessary for process-triangle.
; It uses the cosine law to determine the angle. I also made the side lengths of the triangle abc so that it
; would be a little easier to read.
(define (triangle-angle point1 point2 point3)
  (define a (distance point1 point2))
  (define b (distance point2 point3))
  (define c (distance point1 point3))
  (acos (/ (- (+ (* b b) (* c c)) (* a a)) (* 2 (* b c)))))

; PROCESS TRIANGLE
; This function checks to make sure three points form a triangle by checking if they form a line. If they form
; a line, it is a triangle and the side lengths, permiter, area, and angles are calculated and displayed by
; using the previously defined functions. The angles are displayed in radians and degrees.
; If the points don't form a triangle, a message is displayed.
; I had a hard time with the significant figures of the float numbers, I am unsure if I did it correctly.
(define (process-triangle point1 point2 point3)
    (if (is-line point1 point2 point3)
        (begin
        (display "Not a Triangle.")
        (newline))
        (begin
        (display "Side 1 = ")
        (display (/ (round (* (distance point1 point2) 1000)) 1000))
        (newline)
        (display "Side 2 = ")
        (display (/ (round (* (distance point2 point3) 1000)) 1000.0))
        (newline)
        (display "Side 3 = ")
        (display (/ (round (* (distance point1 point3) 1000)) 1000.0))
        (newline)
        (display "Perimeter = ")
        (display (/ (round (* (triangle-perimeter point1 point2 point3) 1000)) 1000.0))
        (newline)
        (display "Area = ")
        (display (triangle-area point1 point2 point3))
        (newline)
        (display "Angle 1 = ")
        (display  (/ (round (* (triangle-angle point1 point2 point3) 100000)) 100000.0))
        (display "   ")
        (display (/ (round (* (/ (* 180 (triangle-angle point1 point2 point3)) 3.14159265359) 100000)) 100000.0))
        (newline)
        (display "Angle 2 = ")
        (display  (/ (round (* (triangle-angle point2 point3 point1) 100000)) 100000.0))
        (display "   ")
        (display (/ (round (* (/ (* 180 (triangle-angle point2 point3 point1)) 3.14159265359) 100000)) 100000.0))
        (newline)
        (display "Angle 3 = ")
        (display  (/ (round (* (triangle-angle point3 point1 point2) 100000)) 100000.0))
        (display "   ")
        (display (/ (round (* (/ (* 180 (triangle-angle point3 point1 point2)) 3.14159265359) 100000)) 100000.0))
        (newline))))

(display "TEST 1: ----- make-point			(2 . 3)")
(newline)
(display (make-point 2 3))
(newline)

(display "TEST 2: ----- is-line				#t")
(newline)
(display (is-line (make-point 1 3) (make-point 2 6) (make-point 3 9)))
(newline)

(display "TEST 3: ----- is-line				#f")
(newline)
(display (is-line (make-point 2 2) (make-point 5 2) (make-point 3.5 -2)))
(newline)

(display "TEST 4: ----- distance			3.1622")
(newline)
(display (distance (make-point 1 3) (make-point 2 6)))
(newline)

(display "TEST 5: ----- perimeter			11.5440")
(newline)
(display (triangle-perimeter (make-point 2 2) (make-point 5 2) (make-point 3.5 -2)))
(newline)

(display "TEST 6: ----- area				5.9999")
(newline)
(display (triangle-area (make-point 2 2) (make-point 5 2) (make-point 3.5 -2)))
(newline)

(display "TEST 7: ----- process-triangle	5.9999")
(newline)
(process-triangle (make-point 2 2) (make-point 5 2) (make-point 3.5 -2))

(display "TEST 8: ----- is-square       	#t")
(newline)
(display (is-square (make-point 3 1) (make-point 2 4) (make-point 5 5) (make-point 6 2)))
(newline)

(display "TEST 9: ----- is-square       	#f")
(newline)
(display (is-square (make-point 2 4) (make-point 5 7) (make-point 8 4) (make-point 5 0)))
(newline)

(display "TEST 10: ----- square-perimeter  	12.64911")
(newline)
(display (square-perimeter (make-point 3 1) (make-point 2 4) (make-point 5 5) (make-point 6 2)))
(newline)

(display "TEST 11: ----- square-area    	10")
(newline)
(display (square-area (make-point 3 1) (make-point 2 4) (make-point 5 5) (make-point 6 2)))
(newline)

(display "TEST 12: ----- process-square	    side=3.16228")
(newline)
(display (process-square (make-point 3 1) (make-point 2 4) (make-point 5 5) (make-point 6 2)))
(newline)

(display "TEST 13: ----- Infinite Slope		#t")
(newline)
(display (is-line (make-point 2 2) (make-point 2 3) (make-point 2 -2)))
(newline)


(newline)
(newline)

(exit)