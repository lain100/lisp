;;; macro to control bits
(defmacro dobit ((var num &optional result) &body body &aux (temp-num (gensym "dobit")))
  `(loop for ,temp-num = ,num then (logxor ,temp-num ,var)
         for ,var = (logand (- ,temp-num) ,temp-num)
         when (plusp ,temp-num) do ,@body
         else return ,result))

;;; jump table
(defconstant jump-table
  '(((2 4))                        ; 0
    ((2 3))                        ; 1
    ((3 5) (4 7))                  ; 2
    ((6 10))                       ; 3 (グループ分けによる枝刈り)
    ((6 9))                        ; 4 (グループ分けによる枝刈り)
    ((3 2) (6 7) (8 13) (9 15))    ; 5
    ((9 14) (10 16))               ; 6
    ((4 2) (6 5) (10 15) (11 17))  ; 7
    ((9 10))                       ; 8 (グループ分けによる枝刈り)
    ((6 4) (10 11))                ; 9
    ((6 3) (9 8))                  ; 10
    ((10 9))                       ; 11 (グループ分けによる枝刈り)
    ((13 14))                      ; 12
    ((8 5) (14 15))                ; 13
    ((9 6))                        ; 14 (グループ分けによる枝刈り)
    ((9 5) (10 7) (14 13) (16 17)) ; 15
    ((10 6))                       ; 16 (グループ分けによる枝刈り)
    ((11 7) (16 15))               ; 17
    ((17 16))                      ; 18
    ((13 8))                       ; 19
    ((17 11))))                    ; 20

;;; 定数
(defconstant size 21)
(defconstant max-jump 19)
(defconstant group
  #(          0   1
                3
              1   0
            3   2   3
          1   0   1   0
    2   3   2   3   2   3   2
      1                   0))

;;; 跳び先表の変換
(defun transfer-table (ls)
  (cond ((null ls) nil)
        ((numberp ls)
         (ash 1 ls))
        (t
         (cons (transfer-table (car ls))
               (transfer-table (cdr ls))))))

;;;
(defconstant jump-table-b
  (make-array size
              :initial-contents (transfer-table jump-table)))

;;; 移動手順の変換
(defun transfer-move (ls)
  (cond ((null ls) nil)
        ((numberp ls)
         (logcount (- ls)))
        (t
         (cons (transfer-move (car ls))
               (transfer-move (cdr ls))))))

;;; 解の個数
(defvar *count-answer* 0)

;;; コーナーペグの個数を数える
(defun count-corner-peg (board)
  (logcount (logand board #b111000001000000000011)))

;;; group-2 のペグがあるか
(defun group2-exist (board)
  (logtest #b001010101000001000000 board))

;;; 下限値の計算
(defun lower-value-sub (board a b c)
  (aref #(0 2 2 4 0 1 1 3)
        (+ (if (logbitp a board) 1 0)
           (if (logbitp b board) 2 0)
           (if (logbitp c board) 4 0))))

(defun lower-value (board prev)
  (if (= (aref group (logcount (- prev))) 3)
      (count-corner-peg board)
    (+ (lower-value-sub board 0 1 2)
       (lower-value-sub board 12 19 13)
       (lower-value-sub board 18 20 17))))

;;; display procedure
(defun print-move (move)
  (loop initially (incf *count-answer*)
        for prev = nil then to
        for (from . to) in move
        unless (eq prev from)
        do (format t "~@[~*]~][~d" prev from)
        do (format t ",~d" to)
        finally (format t "]~%")))

;;; iterative search
(defun id-search (board n jc limit move)
  (when
      (and (<= (+ jc (lower-value board (cdar move))) limit)
           (group2-exist board))
    (if (= n max-jump)
        (if (logbitp 6 board)
            (print-move (transfer-move (reverse move))))
        (dobit (from board)
               (loop for (del to) in (aref jump-table-b (logcount (- from)))
                     when (and (logtest del board) (not (logtest to board)))
                     do (id-search
                          (logxor board (logior from del to))
                          (1+ n)
                          (if (= from (cdar move)) jc (1+ jc))
                          limit
                          (cons (cons from to) move)))))))

(defun solve (&aux (init-board #b111111111111110111111))
  (loop with to = (logand (- (1+ init-board)) (1+ init-board))
        with (del from) = (car (aref jump-table-b (logcount (- to))))
        with board = (logxor init-board (logior from del to))
        for limit from (lower-value board to) to max-jump
        do (format t "- ~d -~%" limit)
        (id-search board 1 1 limit `(,(cons from to)))
        until (plusp *count-answer*)
        finally (print *count-answer*)))

(setf *count-answer* 0)
(time (solve))
