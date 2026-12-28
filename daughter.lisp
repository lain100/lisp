(require :queue "~/lisp/queue.lisp") 
(use-package :queue) 
;;; 駒の移動

;;; 盤面はベクタ (4 * 6)
;;;
;;;  0  1  2  3     M1 L1 L2 M1
;;;  4  5  6  7     M2 L2 L2 M2
;;;  8  9 10 11     M1 N1 N2 M1
;;; 12 13 14 15     M2 O  O  M2
;;; 16 17 18 19     O  S  S  O

;;; L1, L2 の移動
(defun move-l1-up (board x)
  (let ((x1 (- x 4))
        (x2 (- x 3)))
    (if (and (<= 0 x1)
             (eq (aref board x1) 'S)
             (eq (aref board x2) 'S))
        (let ((new-board (copy-seq board)))
          (setf (aref new-board x1) 'L1
                (aref new-board x2) 'L2
                (aref new-board x)  'L2
                (aref new-board (+ x 1)) 'L2
                (aref new-board (+ x 4)) 'S
                (aref new-board (+ x 5)) 'S)
          (values new-board x1)))))

(defun move-l1-down (board x)
  (let ((x1 (+ x 8))
        (x2 (+ x 9)))
    (if (and (< x1 20)
             (eq (aref board x1) 'S)
             (eq (aref board x2) 'S))
        (let ((new-board (copy-seq board)))
          (setf (aref new-board x1) 'L2
                (aref new-board x2) 'L2
                (aref new-board (+ x 4)) 'L1
                (aref new-board (+ x 5)) 'L2
                (aref new-board x) 'S
                (aref new-board (+ x 1)) 'S)
          (values new-board (+ x 4))))))

(defun move-l1-right (board x)
  (let ((x1 (+ x 2))
        (x2 (+ x 6)))
    (if (and (/= (mod x1 4) 0)
             (eq (aref board x1) 'S)
             (eq (aref board x2) 'S))
        (let ((new-board (copy-seq board)))
          (setf (aref new-board x1) 'L2
                (aref new-board x2) 'L2
                (aref new-board (+ x 1)) 'L1
                (aref new-board (+ x 5)) 'L2
                (aref new-board x) 'S
                (aref new-board (+ x 4)) 'S)
          (values new-board (+ x 1))))))

(defun move-l1-left (board x)
  (let ((x1 (- x 1))
        (x2 (+ x 3)))
    (if (and (/= (mod x1 4) 3)
             (eq (aref board x1) 'S)
             (eq (aref board x2) 'S))
        (let ((new-board (copy-seq board)))
          (setf (aref new-board x1) 'L1
                (aref new-board x2) 'L2
                (aref new-board x) 'L2
                (aref new-board (+ x 4)) 'L2
                (aref new-board (+ x 1)) 'S
                (aref new-board (+ x 5)) 'S)
          (values new-board x1)))))

;;; M1, M2 の移動
(defun move-m1-up (board x)
  (let ((x1 (- x 4)))
    (if (and (<= 0 x1)
             (eq (aref board x1) 'S))
        (let ((new-board (copy-seq board)))
          (setf (aref new-board x1) 'M1
                (aref new-board x) 'M2
                (aref new-board (+ x 4)) 'S)
          (values new-board x1)))))

(defun move-m1-down (board x)
  (let ((x1 (+ x 8)))
    (if (and (< x1 20)
             (eq (aref board x1) 'S))
        (let ((new-board (copy-seq board)))
          (setf (aref new-board x1) 'M2
                (aref new-board (+ x 4)) 'M1
                (aref new-board x) 'S)
          (values new-board (+ x 4))))))

(defun move-m1-right (board x)
  (let ((x1 (+ x 1))
        (x2 (+ x 5)))
    (if (and (/= (mod x1 4) 0)
             (eq (aref board x1) 'S)
             (eq (aref board x2) 'S))
        (let ((new-board (copy-seq board)))
          (setf (aref new-board x1) 'M1
                (aref new-board x2) 'M2
                (aref new-board x) 'S
                (aref new-board (+ x 4)) 'S)
          (values new-board x1)))))

(defun move-m1-left (board x)
  (let ((x1 (- x 1))
        (x2 (+ x 3)))
    (if (and (/= (mod x1 4) 3)
             (eq (aref board x1) 'S)
             (eq (aref board x2) 'S))
        (let ((new-board (copy-seq board)))
          (setf (aref new-board x1) 'M1
                (aref new-board x2) 'M2
                (aref new-board x) 'S
                (aref new-board (+ x 4)) 'S)
          (values new-board x1)))))

;;; N1, N2 の移動
(defun move-n1-up (board x)
  (let ((x1 (- x 4))
        (x2 (- x 3)))
    (if (and (<= 0 x1)
             (eq (aref board x1) 'S)
             (eq (aref board x2) 'S))
        (let ((new-board (copy-seq board)))
          (setf (aref new-board x1) 'N1
                (aref new-board x2) 'N2
                (aref new-board x) 'S
                (aref new-board (+ x 1)) 'S)
          (values new-board x1)))))

(defun move-n1-down (board x)
  (let ((x1 (+ x 4))
        (x2 (+ x 5)))
    (if (and (< x1 20)
             (eq (aref board x1) 'S)
             (eq (aref board x2) 'S))
        (let ((new-board (copy-seq board)))
          (setf (aref new-board x1) 'N1
                (aref new-board x2) 'N2
                (aref new-board x) 'S
                (aref new-board (+ x 1)) 'S)
          (values new-board x1)))))

(defun move-n1-right (board x)
  (let ((x1 (+ x 2)))
    (if (and (/= (mod x1 4) 0)
             (eq (aref board x1) 'S))
        (let ((new-board (copy-seq board)))
          (setf (aref new-board x1) 'N2
                (aref new-board (+ x 1)) 'N1
                (aref new-board x) 'S)
          (values new-board (+ x 1))))))

(defun move-n1-left (board x)
  (let ((x1 (- x 1)))
    (if (and (/= (mod x1 4) 3)
             (eq (aref board x1) 'S))
        (let ((new-board (copy-seq board)))
          (setf (aref new-board x1) 'N1
                (aref new-board x) 'N2
                (aref new-board (+ x 1)) 'S)
          (values new-board x1)))))

;;; O の移動
(defun move-o-up (board x)
  (let ((x1 (- x 4)))
    (if (and (<= 0 x1)
             (eq (aref board x1) 'S))
        (let ((new-board (copy-seq board)))
          (setf (aref new-board x1) 'O
                (aref new-board x) 'S)
          (values new-board x1)))))

(defun move-o-down (board x)
  (let ((x1 (+ x 4)))
    (if (and (< x1 20)
             (eq (aref board x1) 'S))
        (let ((new-board (copy-seq board)))
          (setf (aref new-board x1) 'O
                (aref new-board x) 'S)
          (values new-board x1)))))

(defun move-o-right (board x)
  (let ((x1 (+ x 1)))
    (if (and (/= (mod x1 4) 0)
             (eq (aref board x1) 'S))
        (let ((new-board (copy-seq board)))
          (setf (aref new-board x1) 'O
                (aref new-board x) 'S)
          (values new-board x1)))))

(defun move-o-left (board x)
  (let ((x1 (- x 1)))
    (if (and (/= (mod x1 4) 3)
             (eq (aref board x1) 'S))
        (let ((new-board (copy-seq board)))
          (setf (aref new-board x1) 'O
                (aref new-board x) 'S)
          (values new-board x1)))))

;;; display board
(defun print-board (board)
  (loop for x below 20
        do (format t "~2a~:[ ~;~%~]" (aref board x) (= (mod x 4) 3))
        finally (terpri))) 

;;; 手順の表示
(defun print-answer (state)
  (if (consp (third state))
      (print-answer (third state)))
  (format t "~D:~%" (second state))
  (print-board (first state)))

;;; 駒の移動関数
(defvar *move-list*
  `((L1 ,#'move-l1-up ,#'move-l1-down ,#'move-l1-left ,#'move-l1-right)
    (M1 ,#'move-m1-up ,#'move-m1-down ,#'move-m1-left ,#'move-m1-right)
    (N1 ,#'move-n1-up ,#'move-n1-down ,#'move-n1-left ,#'move-n1-right)
    (O  ,#'move-o-up  ,#'move-o-down  ,#'move-o-left  ,#'move-o-right)))

;;; キューとハッシュ
(defvar *queue* (make-queue))
(defvar *table* (make-hash-table :test 'equalp))

;;; 駒を移動する
(defun move-piece (board x move state flag)
  (dolist (fn move)
    (multiple-value-bind
        (new-board x1)
        (funcall fn board x)
      (when new-board
        (unless (gethash new-board *table*)
          (setf (gethash new-board *table*) t)
          (enqueue *queue* (list new-board (1+ (second state)) state)))
        (when flag
          ; 連続移動は 1 手と数える
          (move-piece new-board x1 move state nil))))))

;;; breadth first search
(defun solve (start goalp)
  (loop initially (enqueue *queue* (list start 0 nil))
        (setf (gethash start *table*) t)
        until (queue-emptyp *queue*)
        for state = (dequeue *queue*)
        for board = (car state) 
        if (funcall goalp board) return (print-answer state)
        do (dotimes (x 20)
             (move-piece board
                         x
                         (cdr (assoc (aref board x) *move-list*))
                         state
                         t))))

;;; 箱入り娘 : 81 手, goal L1 = 13
(defvar *q01*
  #(M1 L1 L2 M1
    M2 L2 L2 M2
    M1 N1 N2 M1
    M2 O  O  M2
    O  S  S  O))

;;; 箱入り娘 : 98 手, goal L1 = 13
(defvar *q02*
  #(M1 L1 L2 M1
    M2 L2 L2 M2
    O  N1 N2 O
    N1 N2 N1 N2
    O  S  S  O))

;;; ダットパズル : 59 手, goal L1 = 12
(defvar *q03*
  #(L1 L2 N1 N2
    L2 L2 N1 N2
    O  O  S  S
    M1 M1 N1 N2
    M2 M2 N1 N2))

(solve *q03* (lambda (x) (eq (aref x 12) 'L1)))
(queue-clear *queue*)
(setf *table* (make-hash-table :test 'equalp))
