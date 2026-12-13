;;; deepness-utils.el --- Editing and calculation helpers -*- lexical-binding: t -*-

(require 'cl-lib)
(require 'parse-time)

(defun double-indentation-line ()
  "Double the number of spaces at the start of a line."
  (interactive)
  (save-excursion
    (beginning-of-line)
    (insert (make-string (skip-chars-forward " ") ?\s))))

(defun deepness--multiset (a b combine)
  "Combine the occurrence counts of each symbol without sorting the inputs."
  (let ((symbols (sort (delete-dups (append a b nil)) #'string<)))
    (cl-loop for symbol in symbols
             append (make-list (funcall combine (cl-count symbol a) (cl-count symbol b))
                               symbol))))

(defun multi-union (a b)
  "Return the sorted multiset union using the larger count per symbol."
  (deepness--multiset a b #'max))

(defun multi-intersection (a b)
  "Return the sorted multiset intersection using the smaller count per symbol."
  (deepness--multiset a b #'min))

(defun guid ()
  "return a guid
variant: standard
algorithm: v4
"
  (let ((hexmap ["0" "1" "2" "3" "4" "5" "6" "7" "8" "9" "A" "B" "C" "D" "E" "F"]))
    (cl-labels ((random-hex () (elt hexmap (random 16)))
                (hexstring (length) (let ((output "")) (dotimes (a length) (setq output (concat output (random-hex)))) output)))
      (concat (hexstring 8) "-" (hexstring 4) "-" "4" (hexstring 3) "-" (elt hexmap (logior #x8 (random 4))) (hexstring 3) "-" (hexstring 12)))))

(defun insert-guid ()
  (interactive)
  (insert (guid)))

(defun get-file-coding-system (filename)
  (interactive "f")
  (with-current-buffer
      (find-file-noselect filename)
    buffer-file-coding-system))

(defun timetosec (time)
  "Return seconds since midnight for a parsed time of day."
  (+ (* 3600 (nth 2 time)) (* 60 (nth 1 time)) (or (car time) 0)))

(defun timedelta (base time)
  "Return TIME minus BASE in seconds, treating both as on the same day."
  (- (timetosec (parse-time-string time)) (timetosec (parse-time-string base))))

(provide 'deepness-utils)
