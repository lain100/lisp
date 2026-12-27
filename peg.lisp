;;;
;;; peg21.lisp : ペグ・ソリテア (変形三角盤)
;;;              ビット演算による高速化
;;;
;;;              Copyright (C) 2010-2023 Makoto Hiroi
;;;

;;; ビット操作用マクロ
(defmacro dobit ((var num &optional result) &body body)
  (let ((temp-num (gensym "dobit")))
    `(do ((,temp-num ,num))
         ((not (plusp ,temp-num)) ,result)
       (let ((,var (logand (- ,temp-num) ,temp-num)))
         ,@body
         (setq ,temp-num (logxor ,temp-num ,var))))))

;;; 跳び先表
(defconstant jump-table
  '(((2 4))                        ; 0
    ((2 3))                        ; 1
    ((3 5) (4 7))                  ; 2
    ((6 10))                       ; 3 (グループ分けによる枝刈り)
    ; ((2 1) (5 8) (6 10))         ; 3
    ((6 9))                        ; 4 (グループ分けによる枝刈り)
    ; ((2 0) (6 9) (7 11))         ; 4
    ((3 2) (6 7) (8 13) (9 15))    ; 5
    ((9 14) (10 16))               ; 6
    ((4 2) (6 5) (10 15) (11 17))  ; 7
    ((9 10))                       ; 8 (グループ分けによる枝刈り)
    ; ((5 3) (9 10) (13 19))       ; 8
    ((6 4) (10 11))                ; 9
    ((6 3) (9 8))                  ; 10
    ((10 9))                       ; 11 (グループ分けによる枝刈り)
    ; ((7 4) (10 9) (17 20))       ; 11
    ((13 14))                      ; 12
    ((8 5) (14 15))                ; 13
    ((9 6))                        ; 14 (グループ分けによる枝刈り)
    ; ((9 6) (13 12) (15 16))      ; 14
    ((9 5) (10 7) (14 13) (16 17)) ; 15
    ((10 6))                       ; 16 (グループ分けによる枝刈り)
    ; ((10 6) (15 14) (17 18))     ; 16
    ((11 7) (16 15))               ; 17
    ((17 16))                      ; 18
    ((13 8))                       ; 19
    ((17 11))))                    ; 20

;;; 定数
(defconstant size 21)
(defconstant max-jump 19)
(defconstant group
  #( 0 1
      3
     1 0
    3 2 3)
   1 0 1 0)
2 3 2 3 2 3 2
 1         0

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

;;; 手順の表示
(defun print-move (move)
  (incf *count-answer*)
  (let ((prev (cdar move)))
    ;; 初手を表示
    (format t "[~D,~D" (caar move) prev)
    ;; 2 手目以降を表示する
    (dolist (x (cdr move))
      (cond ((= prev (car x))
             ; 同じ駒が続けて跳ぶ
             (setq prev (cdr x))
             (format t ",~D" prev))
            (t
             (setq prev (cdr x))
             (format t "][~D,~D" (car x) prev))))
    (format t "]~%")))

;;; 反復深化 (下限値枝刈り法)
(defun id-search (board n jc limit move)
  (when
      (and (<= (+ jc (lower-value board (cdar move))) limit)
           (group2-exist board))
    (if (= n max-jump)
        (if (logbitp 6 board)
            (print-move (transfer-move (reverse move))))
      (dobit (from board)
        (dolist (x (aref jump-table-b (logcount (- from))))
          (let ((del (first x)) (to (second x)))
            ; del にペグがあり、to が空いている
            (when (and (logtest del board) (not (logtest to board)))
              (id-search
               (logxor board (logior from del to))
               (+ n 1)
               (if (= from (cdar move)) jc (+ jc 1))
               limit
               (cons (cons from to) move)))))))))

(defun solve ()
  ; 初手 14 -> 6
  (let ((board #b111111011110111111111))
    (do ((limit (lower-value board (ash 1 6)) (1+ limit)))
        ((> limit max-jump))
      (format t "----- ~D -----~%" limit)
      (id-search board 1 1 limit (list (cons (ash 1 14) (ash 1 6))))
      (if (plusp *count-answer*)
          (progn (print *count-answer*) (return))))))
