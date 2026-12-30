(defpackage :openbookstore.utils
  (:use :cl
        :openbookstore.parameters)
  (:export #:isbn-p
           #:asciify
           #:clean-isbn
           #:extract-float
           #:ensure-float
           #:price-float-to-integer
           #:format-date
           #:parse-iso-date
           ;; local-time extras
           #:yesterday
           #:tomorrow
           )
  (:documentation "Utilities that do not depend on models."))

(in-package :openbookstore.utils)

(defparameter *isbn-accepted-lengths* '(13))

(defun isbn-p (code)
  "Return `t' if the given code (a string) looks like an ISBN (13 digits)."
  (let ((code (str:replace-all "-" "" code)))
    (and (member (length code)
                 *isbn-accepted-lengths*)
         (str:digitp code))))

#+nil
(progn
  (assert (isbn-p "978-4567-890123")))

(defun clean-isbn (isbn)
  "Clean this ISBN of accepted symbols in the user form, but unwanted in the DB (\"-\")."
  (str:replace-all "-" "" isbn))

(defun extract-float (s)
  "Extract a float from the given string.
  See also EXTRACT-PRICE-AS-CENTS in the Argentinian scraper."
  (check-type s string)
  (ignore-errors
    ;; the regexp should be enough, given we parse a known html beforehand.
    (serapeum:parse-float (ppcre:scan-to-strings "-?\\d+.?\\d*" s)
                          :type 'double-float)))

;; XXX: copied from scraper-fr
(defun ensure-integer (number)
  "Return this number as an integer (TRUNCATE and discard decimals).
  If it isn't a number, return 0.

  Typically, for a price that is parsed as a float, NUMBER should be
  the price in cents (x 100), and we return it as an integer.

  - number: float

  Return: an integer or 0."
  ;; warn: copied to model-utils.lisp. The scraper module should stay completely independant of
  ;; the application code.
  (if (and number
           (not (equalp number 0))
           (numberp number))
      (truncate number)
      (progn
        ;; log or warning? Both!
        (log:warn "Could not parse ~s to an integer price." number)
        0)))

(defun ensure-float (param)
  "Return a double float from this param, if possible.
  If it is a string, parse it for a double float."
  (when param
    (typecase param
      (string (or (ignore-errors (serapeum:parse-float param :type 'double-float))
                  0.0d0))
      (integer (coerce param 'double-float))
      (float param)
      (t (error (format nil "ensure-float error: the parameter ~a is of type ~a and we don't know how to make it a double-float." param (type-of param)))))))

(defun price-float-to-integer (s/float)
  "From a string or a (double) float, return an integer,
  the price in cents (x100).

  Use this before updating a book object."
  (ensure-integer (* 100 (ensure-float s/float))))

;; TODO Make a test
#+(or)
(progn
  (assert (= 990 (price-float-to-integer "9.90")))
  (assert (= 990 (price-float-to-integer 9.90d0)))
  ;; Beware of single floats:
  (assert (= 989 (price-float-to-integer 9.90)))
  ;; Commas don't work:
  (assert (= 0 (price-float-to-integer "9,90"))))

(defun format-date (date)
  "Format the given date with the default date format (yyyy-mm-dd). Return a string."
  (local-time:format-timestring nil date :format +date-y-m-d+))

(defun parse-iso-date (date)
  "Dates returned from javascript are often ISO format"
  (let ((année (parse-integer date :start 0 :end 4))
        (mois (parse-integer date :start 5 :end 7))
        (jour (parse-integer date :start 8 :end 10)))
    (local-time:encode-timestamp 0 0 0 0 jour mois année :timezone local-time:+utc-zone+)))

(defun asciify (string)
  (str:downcase (slug:asciify string)))


(defun yesterday ()
  "Returns a timestamp representing the day before today."
  (local-time:timestamp- (local-time:today) 1 :day))

(defun x-days-ago (x)
  (local-time:timestamp- (local-time:today) x :day))

(defun tomorrow ()
  "Returns a timestamp representing the day after today."
  (local-time:timestamp+ (local-time:today) 1 :day))
