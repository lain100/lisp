(provide :queue)
(defpackage :queue (:use :cl))
(in-package :queue)
(export '(make-queue queue-clear queue-emptyp enqueue dequeue))

(defstruct queue (front) (rear))

(defun queue-clear (q)
  (setf (queue-front q) nil
        (queue-rear  q) nil))

(defun queue-emptyp (q)
  (null (queue-front q)))

(defun enqueue (q item)
  (let ((new-cell (list item)))
    (if (queue-emptyp q)
        (setf (queue-front q) new-cell)
      (setf (cdr (queue-rear q)) new-cell))
    (setf (queue-rear q) new-cell))
  item)

(defun dequeue (q)
  (unless (queue-emptyp q)
    (prog1
        (pop (queue-front q))
      (when (queue-emptyp q)
        (setf (queue-rear q) nil)))))
