(defun makef ()
  (labels ((next (i prev)
             (cond
               ((= i 10)
                (cons 1 (next (1+ i) 1)))   

               ((<= 2 i 9)
                (let ((fi (- (* 2 prev) (cos i))))
                  (cons fi (next (1+ i) fi))))

               ((<= 11 i 20)
                (let ((fi (+ (* 5 prev) (sin i))))
                  (cons fi (next (1+ i) fi))))

               ((> i 20)
                nil)))  

           )

  
    (cons 1 (next 2 1))))



(defun check-sequence-positions (generated expected-map
                                 &key (tolerance 0.001))

  (dolist (pair expected-map)
    (let* ((pos (car pair))
           (expected (cdr pair))
           (actual (nth (1- pos) generated))
           (delta (abs (- expected actual)))
           (allowed (* tolerance (abs expected))))
      (format t "~&position ~a: ~:[FAILED~;PASSED~]  expected=~a  actual=~a  delta=~g~%"
              pos
              (<= delta allowed)
              expected actual delta))))


(let ((seq (makef)))
  (check-sequence-positions
   seq
   '(
     (1  . 1)
     (2  . 2.41614683654714262)
     (9  . 379.5094747796125)
     (10 . 1)
     (11 . 4.000009793449297)
     (20 . 7652939.044312773)
     )))

