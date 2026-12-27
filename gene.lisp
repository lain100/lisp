(defparameter *grammar*
  '((:sentence
     (:noun-phrase :verb-phrase)
     (:noun-phrase :verb-phrase :fragment))

    (:verb-phrase
     (:verb :noun-phrase)
     (:verb :adjective)
     (:verb :noun-phrase :adverb))

    (:noun-phrase
     (:noun)
     (:determiner :noun)
     (:noun :adjective)
     (:determiner :noun :adjective))

    (:preposition
     ("of"))

    (:adjective
     (:preposition :noun-phrase)
     (:adverb :noun-phrase))

    (:noun
     ("milk")
     ("bag"))

    (:determiner
     ("a"))

    (:adverb
     ("outside"))

    (:verb
     ("see")
     ("remember")
     ("hear")
     ("feel")
     ("think about")
     ("forget"))

    (:fragment
     ("but I don't understand")
     ("or maybe I do")
     ("I think")
     ("was it real?"))))

(defun expand-symbol (symbol)
  (let ((rules (cdr (assoc symbol *grammar*))))
    (when rules
      (loop for key in (nth (random (length rules)) rules)
            when (stringp key)
            do (format t "~a " key)
            do (expand-symbol key)))))

(loop repeat 100 do (terpri) (expand-symbol ':noun-phrase))
      

