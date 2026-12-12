(defpackage #:sito
  (:documentation "Library for fuzzy matching a short query against short strings.")
  (:use #:cl)
  (:export #:*score-length-limit*
           #:match-p
           #:positions
           #:rank
           #:score
           #:terms))
