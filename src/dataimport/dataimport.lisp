
(uiop:define-package :dataimport
    (:use :cl)
  (:documentation "Import lists of books:

- from CSV

Columns: title, price, isbn, quantity, authors, publisher.

TODO: don't create new rows with existing ISBNs, update.

TODO: shelf, distributor.
"))

#++
(ql:quickload "lisp-stat")

(in-package :dataimport)

(defvar *df* nil "lisp-stat's dataframe of our ongoing import.")

(defparameter *csv-file* nil)
#++
(setf *csv-file* #p"stock-ile-2026-02-06.csv")

(defun load-csv (&optional (file *csv-file*))
  "Load this CSV file.

  Treat empty values as NIL."
  (let ((fare-csv:*separator* #\;))
    (setf *df* (lisp-stat:read-csv file
                                   ;; lisp-stat uses :NA to denote missing values,
                                   ;; just use NIL.
                                   :map-alist '(("" . nil))
                                   ;; Columns would be symbols, and this brings issues
                                   ;; with the package they are interned in,
                                   ;; we can enforce it with :package "dataimport"
                                   ;; or use keywords:
                                   :column-keys-or-function #'dfio:string-to-keyword)
                                   )))

(defparameter *required-keys* '(:title :price :quantity))

(defparameter *second-important-keys* '(:isbn))

(defparameter *other-accepted-keys* '(:authors :publisher
                                      ;; :distributor
                                      ;;:shelf
                                      ))

(defparameter *test-keys* '(foo bar discount))

(defun check-keys (data &optional (keys *required-keys*))
  "Are all required keys present ?

  Return 3 values: success? (bool), the list of available keys, the list missing keys."
  (loop for key in keys
        with data-keys = (lisp-stat:keys data)
        with available-keys = nil
        with missing = nil
        with status = t
        if (find key data-keys)
        ;; if (find key data-keys :test #'string=)
          do
             (push key available-keys)
        else
          do
             (push key missing)
             (setf status nil)
        finally
           (return (values status available-keys missing))))


;; We'd better have a conformant CSV file:
;; - prices with the english locale and points: "9.90" not "9,90".

(defun parse-price-to-int (val)
  "Return the price as an integer.

  val: number or string (you never know from user files).

  The string should contain a dot for the decimal separator, but we try to parse the number when
  it's a comma too.

  If val is a float, x100 and round it."
  (handler-case
      (typecase val
        (float
         ;; prices as floats:
         ;; x100 has rounding errors (it's better with double floats),
         ;; but rounding gives us the right integer.
         ;; Ex:
         ;; (round (* 100 9.90))
         ;; 990
         ;; -6.1035156e-5
         (round (* 100 val)))
        (integer
         val)
        (string
         (let ((res (serapeum:parse-number val)))
           ;; Now ensure it's an int * 100.
           (parse-price-to-int res)))
        (t
         (error "unknown input type parsing price: ~s is of type ~a and should be float, int or string." val (type-of val))))

    (error ()
      ;; Probably because of a coma instead of a point.
      ;; devel: choose to propagate error.
      (handler-case
          (when (and (stringp val)
                     (str:containsp "," val))
            (let ((parts (str:split "," val)))
              (+
               (* 100
                  (parse-integer
                   (first parts)))
               (parse-integer
                (second parts)))))
        (error (c)
          (format t "Error parsing number ~a: ~a" val c)
          (error "parse number error"))))))

#++
(progn
 (equal 990 (parse-price-to-int "9,90"))
 (equal 990 (parse-price-to-int 9.90))
 )

(defparameter *columns-mapping* '((:titre . :title)
                                  (:prix . :price)
                                  (:quantité . :quantity)
                                  (:ean . :isbn)
                                  (:ean13 . :isbn)
                                  (:auteurs . :authors)
                                  (:éditeur . :publisher)
                                  (:rayon . :shelf)
                                  (:remise . :discount)
                                  ))

(defun translate-columns (df)
  "Rename some columns: prix -> price etc."
  (loop for (from . to) in *columns-mapping*
        with keys = (lisp-stat:keys df)
        ;; This works to compare symbols without their package,
        ;; but not with lisp-stat afterwards.
        ;; if (find from keys :test #'string=)
        if (find from keys)
          do
             ;; beware the arguments order, yes.
             (log:info "renaming column ~s to ~s" from to)
             ;; And also beware of the symbols home package, damn it.
             ;; When called from the route, keys are into CL-USER.
             (lisp-stat:rename-column! df to from)))

(defun import-csv (&optional (file *csv-file*))
  "Load the file, rename columns, check we have the mandatory keys,
  do the SQL inserts in a transaction.

  Return two values: a status (bool), a list of messages (strings)."
  (let ((data (load-csv file))
        (available-keys nil)
        (messages nil))

    ;; Maybe translate column names.
    ;; keys are symbols. Beware of their home package?
    (translate-columns *df*)

    ;; Check required keys.
    (multiple-value-bind (status available missing)
        (check-keys data)
      (declare (ignore status))
      (when available
        (setf available-keys available))
      (when missing
        (push (format nil "The following columns were not found in the CSV file and are necessary: ~s~&" missing)
              messages)

        (return-from import-csv (values nil messages))))

    ;; Other important columns (ISBN).
    (multiple-value-bind (status available missing)
        (check-keys data *second-important-keys*)
      (declare (ignore status))
      (when available
        (setf available-keys (append available-keys available)))
      (when missing
        (push (format nil "The following columns were not found in the CSV file and are important to have (but not mandatory): ~s~&" missing)
              messages)
        ))

    ;; Other nice to have (authors etc).
    (multiple-value-bind (status available missing)
        (check-keys data *other-accepted-keys*)
      (declare (ignore status missing))
      (when available
        (setf available-keys (append available-keys available)))
      ;; don't warn the user for those missing keys.
      )

    ;; Import!
    (format t "Importing data…~&")
    ;; todo: error handling and reporting.
    (sql-import *df* :available-keys available-keys)

    (values t (list "OK" (format nil "Imported ~a records." (lisp-stat:nrow *df*))))
    ))

  ;; (sqlite:with-open-database (db "dbimport.db" :busy-timeout 2000)
    ;; testing:
    ;; create tables
    ;; (sqlite:execute-non-query db "create table book (id integer primary key, title text not null, isbn text null, price integer null)") ;;Create the table

    ;; insert
;; (sqlite:execute-non-query/named *db* "insert into book (title, isbn, price) values (:title, :isbn, :price)"
                                    ;; ":title" "cookbook"
                                    ;; ":isbn" "987000000001"
                                    ;; ":price" 1990)

;; (defun sql-import (df &key available-keys (dbname (dbd.sqlite3::connection-database-name openbookstore.models::*db*)))
(defun sql-import (df &key available-keys (dbname :circular-dependency))
  "Open this DB and do SQL INSERTs in a transaction."
  (sqlite:with-open-database (db dbname)
    (sqlite:with-transaction db
      (loop for row across (lisp-stat:rows df)
            for row/obj = (serapeum:dict)
            for i from 0
            do (loop for key in available-keys
                     for val = (lisp-stat:select df i key)
                     if (equal key :price)
                       do (setf (gethash :price row/obj)
                                (parse-price-to-int val))
                     else
                       do (setf (gethash key row/obj) val))


               ;; (sqlite:execute-non-query/named db "insert into book (title, title-ascii, isbn, price, quantity, authors, authors-ascii)
               ;; values (:title, :title-ascii, :isbn, :price, :quantity, :authors, :authors-ascii)"

               (when (gethash :title row/obj)
                 (log:info "inserting: ~s~&" (serapeum:pretty-print-hash-table row/obj))

                 (sqlite:execute-non-query/named db "insert into book
  (title, title_ascii, isbn, price, quantity, authors, authors_ascii,
    publisher)
  values
  (:title, :title_ascii, :isbn, :price, :quantity, :authors, :authors_ascii,
    :publisher)"
                                                 ":title" (gethash :title row/obj)
                                                 ":title_ascii" (openbookstore.utils:asciify
                                                                 (gethash :title row/obj))
                                                 ":isbn" (gethash :isbn row/obj)
                                                 ":price" (gethash :price row/obj)
                                                 ":quantity" (gethash :quantity row/obj)

                                                 ":authors" (gethash :authors row/obj)
                                                 ":authors_ascii" (openbookstore.utils:asciify
                                                                   (gethash :authors row/obj))
                                                 ":publisher" (gethash :publisher row/obj)
                                                 ))
            ))))


(defun dbtest (&key isbn id)
  (sqlite:with-open-database (db "dbimport.db" :busy-timeout 2000)
    (cond
      (isbn (sqlite:execute-single db "select title from book where isbn = ?" isbn))
      (id (sqlite:execute-single db "select title from book where id = ?" id))
      )))

#++ (dbtest :isbn "9782487368026")
