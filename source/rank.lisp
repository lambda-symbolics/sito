(in-package #:sito)

;;;; -- Ranking --

(declaim (ftype (function (string) list) terms))

(defun terms (query)
  "Return QUERY's words, the parts whitespace separates."
  (loop with start = 0
        with whitespace = '(#\Space #\Tab #\Newline #\Return #\Linefeed #\Page)
        for end = (position-if (lambda (character) (find character whitespace))
                               query :start start)
        when (< start (or end (length query)))
          collect (subseq query start end)
        while end
        do (setf start (1+ end))))

(declaim (ftype (function (list (or string list)) (or null integer)) rank--score))

(defun rank--score (terms fields)
  "Return the sum of each of TERMS' best score over FIELDS, or NIL when one matches none.

FIELDS is a string or a list of strings; a NIL field is skipped."
  (let ((total 0))
    (dolist (term terms total)
      (let ((best (when (stringp fields) (score term fields))))
        (when (listp fields)
          (dolist (field fields)
            (let ((score (and field (score term field))))
              (when (and score (or (null best) (> score best)))
                (setf best score)))))
        (unless best
          (return nil))
        (incf total best)))))

(declaim (ftype (function (list list) boolean) rank--better-p))

(defun rank--better-p (left right)
  "Compare (score ordinal item) entries, preferring earlier items on ties."
  (or (> (first left) (first right))
      (and (= (first left) (first right)) (< (second left) (second right)))))

(declaim (ftype (function (vector integer) null) rank--sift-down))

(defun rank--sift-down (heap index)
  "Restore the worst-first heap after replacing the entry at INDEX."
  (loop with count = (length heap)
        for left = (1+ (* 2 index))
        for right = (1+ left)
        while (< left count)
        do (let ((worse (if (and (< right count)
                                 (rank--better-p (aref heap left) (aref heap right)))
                            right
                            left)))
             (unless (rank--better-p (aref heap index) (aref heap worse))
               (return))
             (rotatef (aref heap index) (aref heap worse))
             (setf index worse))))

(declaim (ftype (function (list list function &key (:limit (integer 1))) list) rank--limited))

(defun rank--limited (terms items key &key limit)
  "Keep at most LIMIT hits. Build a heap only when enough items match."
  (let ((heap (make-array 0 :adjustable t :fill-pointer 0)))
    (loop for item in items
          for ordinal from 0
          for score = (rank--score terms (funcall key item))
          when score
            do (cond
                 ((< (length heap) limit)
                  (vector-push-extend (list score ordinal item) heap)
                  (when (= (length heap) limit)
                    (loop for index downfrom (1- (floor limit 2)) to 0
                          do (rank--sift-down heap index))))
                 ;; A later tie cannot beat the worst retained item.
                 ((> score (first (aref heap 0)))
                  (let ((worst (aref heap 0)))
                    (setf (first worst) score
                          (second worst) ordinal
                          (third worst) item))
                  (rank--sift-down heap 0))))
    (map 'list #'third (sort heap #'rank--better-p))))

(declaim (ftype (function (string list &key (:key function) (:limit (or null (integer 0)))) list) rank))

(defun rank (query items &key (key #'identity) limit)
  "Return the ITEMS that QUERY matches, best first, at most LIMIT of them.

KEY returns the string an item is matched by, or a list of strings of which the
best one counts. Every word of QUERY must match; an empty QUERY keeps every
item in its order. Equal scores keep the order of ITEMS."
  (when (eql limit 0)
    (return-from rank nil))
  (let ((terms (terms query)))
    (cond
      ((null terms)
       (if limit
           (loop for item in items repeat limit collect item)
           items))
      (limit
       (rank--limited terms items key :limit limit))
      (t
       (mapcar #'rest
               (stable-sort (loop for item in items
                                  for score = (rank--score terms (funcall key item))
                                  when score collect (cons score item))
                            #'> :key #'first))))))
