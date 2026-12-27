;; the queen attempts an attack
(defun left-is-safe (x xs &optional (n 1))
  (cond ((null xs) t)
        ((= (abs (- (car xs) x)) n) nil)
        (t (left-is-safe x (cdr xs) (1+ n)))))

;; check if the board has been solved
(defun check-solved (ls)
  (cond ((null ls) t)
        ((left-is-safe (car ls) (cdr ls))
         (check-solved (cdr ls)))
        (t nil)))

;; n queens solution
(defun solve-n-queens (nums &optional board)
  (if (null nums)
      (if (check-solved board) (print board))
      (dolist (x nums)
        (solve-n-queens (remove x nums) (cons x board)))))

(time (solve-n-queens '(1 2 3 4 5 6 7 8)))

(defun solve-n-queens-fast (&optional (nums '(1 2 3 4 5 6 7 8)) board)
  (if (consp nums)
      (dolist (x nums)
        (if (left-is-safe x board)
            (solve-n-queens-fast (remove x nums) (cons x board))))
      (incf *answer-count*)))

(time (solve-n-queens-fast))

(defun bit-for-each (func n)
  (loop for x = 1 then (ash x 1)
        until (not (plusp n))
        when (plusp (logand x n))
        do (funcall func x)
        (setq n (logxor n x))))

(bit-for-each 'print 334)

(defun bit-for-each-complement (func n)
  (loop until (not (plusp n))
        for m = (logand n (- n))
        do (funcall func m)
        (setq n (logxor n m))))

(bit-for-each-complement 'print 334)

(bit-for-each-complement (lambda (x) (format t "~d, ~d~%" x (logcount (- x)))) 255)

(defmacro dobit ((var num &optional result) &body body)
  (let ((temp-num (gensym "DOBIT")))
    `(do ((,temp-num ,num))
         ((not (plusp ,temp-num)) ,result)
       (let ((,var (logand (- ,temp-num) ,temp-num)))
         ,@body
         (setq ,temp-num (logxor ,temp-num ,var))))))

(dobit (x 255) (format t "~d, ~d~%" x (logcount (- x))))

(defmacro dobit-loop ((var num &optional result &aux (temp-num (gensym "dobit-loop"))) &body body)
  `(loop for ,temp-num = ,num then (logxor ,temp-num ,var)
         for ,var = (logand (- ,temp-num) ,temp-num)
         when (plusp ,temp-num) do ,@body
         else return ,result))

(dobit-loop (x 255 'end) (format t "~d, ~d~%" x (logcount (1- x))))

(defun permutations0 (func ls &optional a)
  (if (null ls)
      (funcall func (reverse a))
      (dolist (x ls)
        (permutations0 func (remove x ls) (cons x a)))))

(defun permutations1 (func n &optional a)
  (if (zerop n)
      (funcall func (reverse a))
      (bit-for-each-complement
        (lambda (x)
          (permutations1 func (logxor x n) (cons x a)))
        n)))

(defun permutations2 (func n &optional a)
  (if (zerop n)
      (funcall func (reverse a))
      (dobit-loop (x n)
        (permutations2 func (logxor x n) (cons x a)))))

(time (permutations0 'identity '(1 2 3 4 5 6 7 8 9 10)))
(time (permutations1 'identity 1023))
(time (permutations2 'identity 1023))

(format t "~@{~a ~a ~}" 3 5)

(defvar *answer-count* 0)

;;; used complement
(defun queen1 (nums left right)
  (if (zerop nums)
      (incf *answer-count*)
      (bit-for-each-complement
        (lambda (x)
          (if (zerop (logand (logior left right) x)) ;;pruning
              (queen1 (logxor nums x)
                      (ash (logior left x) 1)
                      (ash (logior right x) -1))))
        nums)))

;;; used macro
(defun queen2 (nums left right)
  (if (zerop nums)
      (incf *answer-count*)
      (dobit-loop (x nums)
        (if (zerop (logand (logior left right) x))
            (queen2 (logxor nums x)
                    (ash (logior left x) 1)
                    (ash (logior right x) -1))))))

(setq *answer-count* 0)
(time (solve-n-queens-fast '(1 2 3 4 5 6 7 8 9 10 11 12 13 14)))
(time (queen1 16383 0 0)) ;; faster as 3 times
(time (queen2 16383 0 0)) ;; faster as 4 times
(print *answer-count*)


