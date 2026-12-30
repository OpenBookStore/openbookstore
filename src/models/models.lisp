
(in-package :openbookstore.models)

(export '(*print-details*))

#|
Usage:

(connect)

(make-book :title "antigone" :datasource "xxx")

(save-book *)

(find-dao 'book)
;; => #<Book antigone>

Design notes
============

A book's title, authors and publisher fields also get a -ascii
equivalent (without accentuated letters). The ascii field is used for
searches. This method was thought the most portable.

|#


(setf str:*ellipsis* "(…)")

(defparameter *db-name* nil)

(defparameter *current-pos* nil)

(defun db-name ()
  "Get our DB full path name.

  During development or when running from sources, get the path relative to where openbookstore is installed.
  When running from a binary release, search a db.db file on the current directory."
  (when *db-name*
    (return-from db-name *db-name*))
  (if (deploy:deployed-p)
      ;; Get or create at the current runtime directory.
      ;; XXX: search on other locations such as ~/.config/openbookstore/
      (merge-pathnames (deploy:runtime-directory) "db.db")
      ;; Get it at the project root.
      (asdf:system-relative-pathname :openbookstore "db.db")))

;;
;; DB tables definition.
;;

;; col-types:
;; varchar, text, integer, serial, bigserial, binary,
;; timestamp, (or ... :null), relationship.

(defclass book ()
  ;; "Book class. Use make-book to create an object
  ;; (do not export and use book directly, use make-book).
  ;;
  ;; After modification, run (migrate-all)
  ;;
  ;; - create a date: (local-time:now)
  ;; "
  ((title
    :accessor title
    :initarg :title
    :initform nil
    :type string
    :col-type (:varchar 128))

   (title-ascii
    :accessor title-ascii
    :initform nil
    :type (or string null)
    :col-type (or (:varchar 128) :null)
    :documentation "The title, normalized to not contain accentuated letters or special characters. To search a card by title we'll normalize the search query and search against this column. This is the most portable solution.")

   (isbn
    :accessor isbn
    :initarg :isbn
    :initform nil
    :type (or string null)
    :col-type (or (:varchar 128) :null))

   (price
    :accessor price
    :initarg :price
    ;; we don't default it to 0 (nil denotes a missing field),
    ;; and it might be useful for other objects.
    :initform nil
    :type (or integer null) ;; integer: for compatibility. Otherwise, Mito is strict about float and fails.
    :col-type (or :integer :null))

   (quantity
    :accessor quantity
    :initarg :quantity
    :initform 0
    :type (or integer null)
    :col-type (or :integer :null)
    :documentation "The quantity in stock. There is one global stock for a bookstore (and not several stock Places, like until v0.4).")

   (authors
    :accessor authors
    :initarg :authors                   ;TODO: relationship
    :initform nil
    :col-type (or (:varchar 128) :null))

   (authors-ascii
    :accessor authors-ascii
    :initform nil
    :col-type (or (:varchar 128) :null)
    :documentation "Normalized representation of authors, without accentuated letters.")

   (datasource
    :accessor datasource
    :initarg :datasource
    :initform nil
    :type (or string null)
    ;; how to use a variable for 128 ?
    ;; we get datasource VARCHAR(+varchar-length+) NOT NULL,
    :col-type (or (:varchar 128) :null)
    :documentation "The source name (website) we took bibliographic information from.")

   (details-url
    :accessor details-url
    :initarg :details-url
    :initform nil
    :type (or string null)
    :col-type (or (:varchar 128) :null)
    :documentation "Link to the book's page on its datasource.")

   (date-publication
    :accessor date-publication
    :initarg :date-publication
    :initform nil
    :col-type (or (:varchar 128) :null))

   (publisher
    :accessor publisher
    :initarg :publisher
    :initform nil
    :type (or string null)
    :col-type (or (:varchar 128) :null))

   (publisher-ascii
    :accessor publisher-ascii
    :initform nil
    :type (or string null)
    :col-type (or (:varchar 128) :null))

   (shelf
    :accessor shelf
    :initform nil
    :col-type (or :null shelf)
    :documentation "Shelf")

   (cover-url
    :accessor cover-url
    :initarg :cover-url
    :initform nil
    :type (or string null)
    :col-type (or (:varchar 1024) :null))

   (review
    :accessor review
    :initarg :review
    :initform nil
    :type (or string null)
    :col-type (or :text :null)))

  (:metaclass mito:dao-table-class)
  (:documentation "A book represents the book entity, not the physical object.
     It has a quantity in stock (or nil if it was consulted but never moved in stock).
     It may not have an isbn."))

(defgeneric title (obj)
  (:documentation "Title of a book.")
  (:method (obj)
    ;; nothing (for erronous print-objects to work).
    ))

(defmethod title ((book book))
  (slot-value book 'title))

(defmethod (setf title) :after (val (book book))
  "After setting a book's title, set also its title ASCII representation (used for searches)."
  ;; note: obviously these setf methods are not called if we use slot-value directly.
  ;: XXX: here tests will be welcome to catch other cases where they would not be called.
  (log:debug "updating title-ascii too")
  (setf (title-ascii book)
        (utils::asciify (slot-value book 'title))))

(defmethod (setf authors) :after (val (book book))
  (log:debug "updating authors-ascii too")
  (setf (authors-ascii book)
        (openbookstore.utils::asciify (slot-value book 'authors))))

(defmethod (setf publisher) :after (val (book book))
  (log:debug "updating publisher-ascii too")
  (setf (publisher-ascii book)
        (openbookstore.utils::asciify (slot-value book 'publisher))))

(defgeneric price (obj)
  (:documentation "Return the price of the current object. Return 0 if nil."))

(defmethod price ((book book))
  (cond
    ((null (slot-value book 'price))
     ;; should not happen now with the initform to 0.
     0)
    (t (slot-value book 'price))))

(defmethod (setf price) (price (book book))
  "Set the price of this book."
  ;; TODO: do something to transform float to int x 100 ?
  (setf (slot-value book 'price) price))

(defmethod print-object ((book book) stream)
  (print-unreadable-object (book stream :type t :identity t)
    (with-accessors ((id mito:object-id) (title title) (shelf shelf))
        book
      (format stream "~a - ~a. SHELF: ~a" id title (name shelf)))))

(defun pprint-books (results)
  "Pretty print this list of books, as rows."
  (let ((i (length results)))
    (mapcar (lambda (it)
              (format t "~2@a- ~a, ~a~t~$ ~tstock: x~a~&"
                      i
                      (blue (title it))
                      (authors it)
                      (price it)
                      (print-quantity-red-green (quantity it)))
              (format t "~t ed: ~a, ~a~&"
                      (publisher it)
                      (isbn it))
              (decf i))
            (reverse results))))

(defclass pos ()
  ((name
    :initarg :name
    :initform nil
    :accessor name
    :col-type (:varchar 128)))
  (:metaclass mito:dao-table-class)
  (:documentation "A point of sell. Could be a fare or a permanent or temporary point of sell in the store.

  Reminder (changed in v0.4): there is only one global stock. All books are in one stocking place."))

;; A generic with no values that doesn't throw an error on unrelated objects…
;; bad idea from a newbie? <2026-12-30>
(defgeneric name (obj)
  (:documentation "Name of this object.")
  (:method (obj)
    (values)
    ))

;; Intermediate table for the book <-> pos many-to-many relationship.
(defclass pos-copies ()
  ((book
    :accessor book
    :initarg :book
    :initform nil
    :col-type book)
   (pos
    :accessor pos
    :initarg :pos
    :initform nil
    :col-type pos)
   (quantity
    :accessor pos-copy-quantity
    :initform 0
    :col-type (or (:integer) :null)))
  (:metaclass mito:dao-table-class)
  (:documentation "Intermediate table between books and poss.
    Specifies the quantity in the given pos."))

(defmethod print-object ((pc pos) stream)
  (print-unreadable-object (pc stream :type t :identity t)
    (with-slots (quantity) pc
      (format stream "book \"~a\" in \"~a\", x~a"
              (str:shorten 20 (title pc))
              (name (pos pc))
              quantity))))

(defmethod title ((it pos))
  (if (book it)
      (title (book it))
      "<no book>"))

(defun make-pos (name)
  "Create a Pos object (don't save in the DB)."
  (make-instance 'pos :name name))

(defun save-pos (pos)
  (mito:insert-dao pos))

(defun create-pos (name)
  "Create and save a `pos' object in DB."
  (mito:create-dao 'pos :name name))

(defun default-pos ()
  "Return the default pos (the first created one by default).
   If none exist, create one."
  ;TODO: do that once at startup and bind a variable.
  (when (mito.connection:connected-p)
    ;; Check the connection because of setf *current-pos* in commands package.
    ;; Or initialize it elsewhere.
    (if (= 0 (mito:count-dao 'pos))
        (create-pos "home")
        (first (mito:select-dao 'pos (sxql:order-by (:asc :id)))))))

(defun current-pos ()
  "Return the current pos, set it with the default one if needed."
  ;; since it wasn't initialized, see above.
  (or *current-pos*
      (setf *current-pos* (default-pos))))

(defun find-poss (&optional query)
  "If query (list of strings), return poss matching this name. Otherwise, return all poss."
  (if query
      (progn
        ;; xxx should be same interface as find-book
        (unless (consp query)
          (setf query (cons query nil)))
        (mito:select-dao 'pos
          (sxql:where (:like :name (str:concat "%" (str:join "%" query) "%")))))
      (mito:select-dao 'pos)))

(defun find-pos-by (key val)
  "Find a pos by key. "
  (when val
    (mito:find-dao 'pos key val)))

(defmethod print-object ((pos pos) stream)
  (print-unreadable-object (pos stream :type t :identity t)
    (format stream "~a" (name pos))))

(defparameter *print-details* nil
  "Print some lists with details.")

(defun add-book (bk &key (quantity 1))
  "Add the given book to the stock.

   Return the quantity. nil means it is not present."
  (assert bk)
  (unless (mito:object-id bk)
    (error "The book ~a is not saved in DB." bk))
  (incf (quantity bk) quantity)
  (mito:save-dao bk))

(defun remove-book (bk &key (quantity 1))
  "Remove the given book from the stock.

   Return the quantity."
  (unless (mito:object-id bk)
    (error "The book ~a is not saved in the DB." bk))
  (decf (quantity bk) quantity)
  (mito:save-dao bk))


(defun print-quantity-red-green (qty)
  "If qty is > 0, print in green. If < 0, in red."
  ;; Always use colors, for the strings to be the same length. Helps in calcuting the padding.
  (cond
    ((= 0 qty)
     (cl-ansi-text:white (prin1-to-string qty)))
    ((< qty 0)
     (cl-ansi-text:red (prin1-to-string qty)))
    ((> qty 0)
     (cl-ansi-text:green (prin1-to-string qty)))))

(defun print-book (book &optional (stream t))
  "Print to stream a user-readable output."
  ;; xxx: print as a nice table.
  ;; ~30a = substring 20 + ansi colors markers.
  ;; ~12@a = justify on the right, count colors markers.
  (format stream "~&~4@a- ~40a ~20a ~20a ~8@a x~6@a~&"
          ;;        ^     ^ T  ^ A  ^ Shelf
          ;; yeah I know.
          (prin1-to-string (mito:object-id book))
          ;; shorten to shorter string because of ansi color.
          (cl-ansi-text:blue (str:shorten 30 (title book)))
          (str:shorten 20 (or (authors book) ""))
          (str:shorten 20 (or (name (shelf book)) ""))
          (str:shorten 8  (format nil "~$" (price book)))
          (print-quantity-red-green (quantity book))))

(defmethod print-obj ((obj book) &optional (stream t))
  (print-book obj stream))

(defun print-book-details (bk)
  (cond
    ((integerp bk)
     (setf bk (mito:find-dao 'book :id bk)))
    ((stringp bk)
     ;; What with two similar titles?
     ;; Mito takes the first one.
     (setf bk (mito:find-dao 'book :title bk))))
  (if bk
      (progn
        (format t "~a x ~a~&" (cl-ansi-text:blue (title bk)) (quantity bk))
        (format t "~t~a~&" (authors bk))
        (format t "~tisbn: ~a~&" (isbn bk))
        (format t "~tquantity: ~a~&" (quantity bk))
        (format t "~t~a~&" (price bk))
        (format t "~tcover: ~a~&" (cover-url bk))
        )
      (format t "There is no such book with id ~a~&" bk)))

(defun make-book (&key title isbn authors details-url cover-url publisher
                    (quantity 0)
                    date-publication price datasource
                    shelf shelf-id new-shelf-name)
  "Create a Book instance. Not yet saved on DB. XXX: my newer methods are not consistent.
  Authors are saved as a string, not as related objects.

  - shelf-id: get existing shelf from this ID
  - shelf: shelf object
  - new-shelf-name (string): optional name to create a new shelf."
  (let ((shelf-obj (or shelf
                       (when shelf-id
                         (find-shelf-by :id shelf-id))
                       (when (and new-shelf-name
                                  (stringp new-shelf-name))
                         (make-shelf new-shelf-name))))
        (book (make-instance 'book
                             :datasource datasource
                             :details-url details-url
                             :cover-url cover-url
                             :title title
                             :title-ascii (openbookstore.utils::asciify title)
                             :isbn isbn
                             :quantity quantity
                             :authors authors
                             :authors-ascii (openbookstore.utils::asciify authors)
                             :publisher publisher
                             :publisher-ascii (openbookstore.utils::asciify publisher)
                             :price (utils:ensure-float price)
                             :date-publication date-publication)))

    (when shelf-obj
      (setf (shelf book) shelf-obj))

    book))

(defun create-book (&rest initargs)
  "Create a book and save it.

  CAUTION: you must provide title-ascii and authors-ascii. Or use make-book and save-book that will infer them."
  (unless (member :title-ascii initargs)
    (warn "create-book: you probably forgot to give title-ascii."))
  (unless (member :authors-ascii initargs)
    (warn "create-book: you probably forgot to give authors-ascii."))
  ;;
  (apply #'mito:create-dao 'book initargs))

(defun save-book (book)
  "Save this book in DB. If it already exists, return the existing book. Otherwise, return the new one."
  ;; logging
  (let ((existing (find-by :isbn (isbn book))))
    (if existing
        (progn
          (log:info "book of isbn " (isbn book) " is already in stock.")
          (mito:save-dao existing)
          existing)
        (progn
          (let ((new (mito:insert-dao book)))
            (log:info "creating new book")
            (mito:save-dao new)
            new)))))

(defun find-by (key val)
  "Find a book by slot.

  Example: (find-by :isbn xxx). Return only the first matching result."
  (when val
    (mito:find-dao 'book key val)))

(defun update-book (book bk)
  "Update and save the book object with this bk data."
  (loop for slot in '(:price :date-publication :publisher :details-url :datasource
                      :cover-url)
     if (not (equal (access book slot) (access bk slot)))
     do (log:debug "updating ~a~&" slot)
     do (setf (access book slot)
              (access bk slot))
     do (mito:save-dao book))
  book)

(defun update-book-with (book fields)
  "Update this book instance with new data.
  In addition, update related fields implicitly, such as the title-ascii.

  Do NOT save the object in DB yet.

  fields: plist with (:field-name value).

  Example:

  (update-book-with (find-by :id 87) '((:title \"new title\"))) "
  ;; XXX: update-book does save the object in DB…
  (setf (title book) (car (access:access fields :title))
        (title-ascii book) (utils:asciify (car (access:access fields :title)))
        (isbn book) (car (access:access fields :isbn))
        (price book) (car (access:access fields :price))
        (authors book) (car (access:access fields :authors))
        (shelf book) (car (access:access fields :shelf)))
  book)

(defun find-existing (bk &key update)
  "bk: a book object. Check in the DB if it already exists.
  Update its fields.
  Return a book object."
  (when bk
    (let ((existing (find-by :isbn (isbn bk))))
      (if existing
          (if update
              (update-book existing bk)
              existing)
          bk))))

(defun %build-sxql-words-query (query)
  "Return an expression for Mito's select-dao :when (using SxQL).
  Used to compose queries in find-book.

  We want to search the words of the query in both the title and the authors field.

(%build-sxql-words-query \"hello world love\")
;; =>
(:AND
 (:OR (:LIKE :TITLE-ASCII \"%hello%\") (:LIKE :AUTHORS-ASCII \"%hello%\"))
 (:OR (:LIKE :TITLE-ASCII \"%world%\") (:LIKE :AUTHORS-ASCII \"%world%\")))
 (:OR (:LIKE :TITLE-ASCII \"%love%\") (:LIKE :AUTHORS-ASCII \"%love%\")))
"
  (if (str:non-blank-string-p query)
      (loop for word in (str:words query)
         :collect `(:or (:like :title ,(str:concat "%" word "%"))
                        (:like :title-ascii ,(str:concat "%" word "%"))
                        (:like :authors-ascii ,(str:concat "%" word "%"))))
      '()))

(defun %build-sxql-shelf-query (shelf)
  "If shelf is not NIL, return an expression for Mito's select-dao (using SxQL).
  We search by the object ID."
  ;; I was having a difficulty extending an existing macro.
  ;; Instead of writing a bigger one, decomposing the query building made it easier.
  (if shelf
      `(:= :shelf_id ,(mito:object-id shelf))
      '()))

(defun %merge-queries (q1 q2)
  "Merge two SxQL queries to one, joined by a AND.
  One query can be NIL but one query must not be NIL, or else the SQL query will fail. Please do your checks beforehand.

  Example:

  (%merge-queries '(:= :SHELF_ID 1) '())
  ;; => (:= :SHELF_ID 1)

  Search cards with shelf_id to 1 AND whose title contains \"alice\":
  =>
  (:and (:= :shelf_id 1)
        (:like :title … ))

"
  (cond
    ((null q1)
     q2)
    ((null q2)
     q1)
    (t
     `(:and ,q1 ,q2))))

(defun %merge-intersperse-and (q1 q2)
  "For all clauses of q1, intersperse each one with a :AND and q2.
  Join everything with a :AND.

  Used to search for books by a shelf id AND by keywords of the titles (or the authors).

  See quick test in source.

  q1 is a list of clauses:

  ((:OR (:LIKE :TITLE-ASCII \"%kan%\") (:LIKE :AUTHORS-ASCII \"%kan%\"))
   (:OR (:LIKE :TITLE-ASCII \"%foo%\") (:LIKE :AUTHORS-ASCII \"%foo%\")))

  thus it is not ready to be given to SxQL, we must join them with a :AND or something else.

  Example:

  (find-book :query \"antigone\")
  => many results

  (find-book :query \"antigone roy\")
  => (#<BOOK Une Antigone à Kandahar. SHELF: nil>)
  (filtered by author: Roy)

  (find-book :query \"antigone\" :shelf #<SHELF 3 - Littérature>)
  => (#<BOOK Antigone. SHELF: Littérature>)
  (filtered by shelf)

  "
  (assert (not (null q2)))
  `(:and
    ,@(loop for query in q1
         collect `(:and ,query ,q2))))

#+(or)
(let ((words-query '((:OR (:LIKE :TITLE-ASCII "%kan%") (:LIKE :AUTHORS-ASCII "%kan%"))
                     (:OR (:LIKE :TITLE-ASCII "%foo%") (:LIKE :AUTHORS-ASCII "%foo%"))))
      (shelf-query '(:= :SHELF_ID 3)))
  (assert (equal (%merge-intersperse-and words-query shelf-query)
                 '(:AND
                   (:AND
                    ;; word query first clause:
                    (:OR (:LIKE :TITLE-ASCII "%kan%") (:LIKE :AUTHORS-ASCII "%kan%"))
                    ;; AND-ed with shelf query:
                    (:= :SHELF_ID 3))
                   (:AND
                    ;; word query second clause:
                    (:OR (:LIKE :TITLE-ASCII "%foo%") (:LIKE :AUTHORS-ASCII "%foo%"))
                    ;; shelf query again.
                    (:= :SHELF_ID 3)))
                 )))

(defun %join-and (q1)
  "join list of clauses with a :AND.

  Useful to join the clauses of a text query together, when we don't need
to join them with another filter (shelf)."
  `(:and
    ,@(loop for clause in q1
         collect clause)))

(defun find-book (&key query
                    shelf
                    (order :desc) (limit 50))
  "Return a list of book objects.
  If a query string is given, filter by the ascii title and authors.

  Filter also by:

  - shelf (object)

  Parameters:

  - order: :desc (default) or :asc
  - limit: 50"
  (when (str:blankp query)
    (setf query nil))

  (let ((shelf-query (%build-sxql-shelf-query shelf))
        (words-query (%build-sxql-words-query query)))
    (log:debug shelf-query words-query)
    (mito:select-dao 'book
      (cond
        ;; text query AND shelf: we must compose the queries
        ;; and "AND" them together.
        ((and query shelf)
         (sxql:where
          (%merge-intersperse-and words-query shelf-query)))
        ;; Only a text query.
        ((and query
              (not shelf))
         (sxql:where
          (%join-and words-query)))
        ;; Only a shelf query.
        ((and shelf
              (not query))
         (sxql:where shelf-query)))
      ;; No query nor shelf? It works and returns all the books, and
      ;; still obeys the limit and order.

      (sxql:limit limit)
      (sxql:order-by `(,order :created-at)))))

(defun last-books (&key (order :asc))
  ""
  (mito:select-dao 'book
    (sxql:order-by `(,order :created-at))))

(defun find-book-noisbn ()
  (mito:select-dao 'book
    (sxql:where (:is-null :isbn))))

(defun count-book ()
  ""
  (mito:count-dao 'book))

(defun total-quantities ()
  "Total number of cards in stock.
  Sums all quantities."
  (unless *db*
    (error "not connected, *db* is null."))
  (let ((raw
          (dbi:fetch-all
           (dbi:execute
            (dbi:prepare *db*
                         ;; avoid summing all the erronesous -1.
                         "SELECT SUM(quantity) FROM book WHERE quantity > 0")))))
    ;; very weird form of results…
    ;; ((:|SUM(quantity)| 0))
    (car (cdr (car raw)))))



;;
;; Authors
;;

;; Class currently unused. Authors are stored as strings in books.
;; Actually, even the professional books DB (at least FEL à la demande)
;; doesn't represent authors objects.
;; And, throughout the application, the focused, most important object is the book.
;; We little need to get all books of an author (and in that case, we can make a search, see ABStock).

;; (defclass author ()
;;   ((name :accessor name
;;          :initarg :name
;;          :initform nil
;;          :col-type (:varchar 128)))
;;   (:metaclass dao-table-class))

;; (defmethod print-object ((author author) stream)
;;   (print-unreadable-object (author stream :type t :identity t)
;;     (format stream "~a" (slot-value author 'name))))

;;
;; Delete
;;
(defun delete-matching (kw)
  "Delete the books whose titles match kw."
  (delete-books (find-book :query kw)))

(defun delete-books (bklist)
  "Delete this list of books."
  (mapcar #'mito:delete-dao bklist))

(defun delete-books-without-authors (&key simulate)
  "Delete books without authors."
  (let ((to-delete (mito:select-dao 'book
                     (sxql:where (:is-null :authors)))))
    (log:info "deleting ~a books with no authors" (length to-delete))
    (unless simulate
      (mapcar #'mito:delete-dao to-delete))))

(defgeneric delete-obj (obj)
  (:method (obj)
    (mito:delete-dao obj)))

(defun delete-objects (objlist)
  (mapcar #'delete-obj objlist))

#++ ;; deprecated, but could be used to move from and to Lists.
(defun move (bk to &key (quantity 1) (from (current-place)))
  "Move a book from the actual place (the default one) to another one.
   If :from is specified, move from this place."
  (log:info from (mito:object-id from)
            to (mito:object-id to))
  (if (= (mito:object-id from) (mito:object-id to))
      (format t (_ "No need to move this book from and to the same place (~a).~&")
              (name to))
      (when (remove-from from bk :quantity quantity)
        (add-to to bk :quantity quantity)
        (format t "Moved ~a cop~:@p of '~a' from ~a to ~a.~&"
                quantity (title bk) (name from) (name to)))))

;;
;; Some stats, observing the stock.
;;
(defun negative-quantities ()
  "Return a list of pos where the book's quantity is negative."
  (mito:select-dao 'book
    (sxql:where (:< :quantity 0))))

;;
;; utils
;;
(defun erase-metaclass-from (class)
  "Needed to change the metaclass, e.g. add mito."
  ;; https://stackoverflow.com/questions/38811931/how-to-change-classs-metaclass
  (setf (find-class class) nil))

;;
;; useful type definitions
;;

(defun list-of-type-p (type list)
  (and (listp list)
       (every (a:rcurry #'typep type) list)))

(defun list-of-books-p (list)
  (list-of-type-p 'book list))

(deftype list-of-books ()
  `(satisfies list-of-books-p))

(defun book-hash-p (obj)
  (and (hash-table-p obj)
       (let ((keys (a:hash-table-keys obj)))
         (every (lambda (x) (member x keys)) '(:title :isbn)))))

(deftype book-hash ()
  `(satisfies book-hash-p))

(defun list-of-search-results-p (list)
  (list-of-type-p 'book-hash  list))

(deftype list-of-search-results ()
  `(satisfies book-hash-p))
