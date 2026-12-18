(in-package #:csv-protocol)

(defvar *csv-backend* nil
  "Current CSV backend (CSV-BACKEND). Bound at load.")

(defclass csv-backend ()
  ((dialect :initarg :dialect :initform nil :accessor csv-backend-dialect)
   (header :initarg :header :initform t :accessor csv-backend-header))
  (:documentation "Holds default dialect designator and :header reader option."))

(defun make-csv-backend (&key dialect (header t))
  (make-instance 'csv-backend :dialect dialect :header header))

(defun %call-with-input (source function)
  (etypecase source
    (stream
     (funcall function source))
    (string
     (with-input-from-string (in source)
       (funcall function in)))
    ((vector (unsigned-byte 8))
     (with-input-from-string (in (babel:octets-to-string source :encoding :utf-8))
       (funcall function in)))
    (pathname
     (with-open-file (in source :direction :input :external-format :utf-8)
       (funcall function in)))))

(defun %key-string (key)
  (etypecase key
    (string key)
    (symbol (string-downcase (symbol-name key)))))

(defun %alist-p (value)
  (and (consp value)
       (every (lambda (entry)
                (and (consp entry)
                     (or (stringp (car entry)) (symbolp (car entry)))))
              value)))

(defun %plist-p (value)
  "A property-list row: even length, every key a keyword. NIL and T are not
keys, so a positional row such as (NIL \"c\") stays positional."
  (and (consp value)
       (evenp (length value))
       (loop for tail on value by #'cddr
             always (keywordp (first tail)))))

(defun %row-mapping-p (row &optional (plists t))
  "ROW is a hash-table, an alist or (with PLISTS) a keyword plist."
  (or (hash-table-p row)
      (%alist-p row)
      (and plists (%plist-p row))))

(defun %row-keys (row)
  (cond
    ((hash-table-p row)
     (loop for key being the hash-keys of row
           collect (%key-string key)))
    ((%alist-p row)
     (mapcar (lambda (entry) (%key-string (car entry))) row))
    ((%plist-p row)
     (loop for (key) on row by #'cddr
           collect (%key-string key)))
    (t nil)))

(defun %row-get (row key)
  (cond
    ((hash-table-p row)
     (or (gethash key row)
         (let ((found nil)
               (hit nil))
           (maphash (lambda (k v)
                      (when (string= (%key-string k) key)
                        (setf found v hit t)))
                    row)
           (if hit found ""))))
    ((%alist-p row)
     (let ((hit (find key row :key (lambda (e) (%key-string (car e))) :test #'string=)))
       (if hit (cdr hit) "")))
    ((%plist-p row)
     (or (loop for (k v) on row by #'cddr
               when (string= (%key-string k) key)
                 do (return v))
         ""))
    (t "")))

(defun %ensure-row-sequence (value)
  (when (or (stringp value)
            (hash-table-p value)
            (and (consp value) (not (listp (cdr value)))))
    (error 'csv-encode-error
           :message "encode expects a sequence of rows (not a single row)"))
  (unless (typep value 'sequence)
    (error 'csv-encode-error
           :message (format nil "encode expects a sequence of rows, got ~S"
                            (type-of value))))
  value)

(defun %row-fields (row header-names &optional (plists t))
  (cond
    ((%row-mapping-p row plists)
     (mapcar (lambda (key) (%row-get row key)) header-names))
    ((or (vectorp row) (listp row))
     (let* ((vals (coerce row 'list))
            (n (length header-names)))
       (if (and header-names (plusp n))
           (loop for i from 0 below n
                 collect (if (< i (length vals)) (nth i vals) ""))
           vals)))
    (t
     (error 'csv-encode-error
            :message (format nil "not a CSV row: ~S" (type-of row))))))

(defun %collect-header-names (rows plists)
  (let ((seen (make-hash-table :test #'equal))
        (names nil))
    (dolist (row rows)
      (when (%row-mapping-p row plists)
        (dolist (key (%row-keys row))
          (unless (gethash key seen)
            (setf (gethash key seen) t)
            (push key names)))))
    (nreverse names)))

(defun %explicit-header-p (header)
  (and header
       (not (eq header t))
       (or (vectorp header) (listp header))))

(defun %prepare-encode (rows header)
  "Header names, the rows as a list, whether to write the header, and whether
list rows may be plists: only when the first row is a mapping, so positional
rows are never read as plists."
  (let* ((row-list (coerce rows 'list))
         (first (first row-list))
         (plists (and first (%row-mapping-p first)))
         (names (cond
                  ((%explicit-header-p header)
                   (mapcar #'%key-string (coerce header 'list)))
                  (plists
                   (%collect-header-names row-list plists))
                  (t nil)))
         (emit-header (cond
                        ((null header) nil)
                        ((%explicit-header-p header) t)
                        ((eq header t) (and names t))
                        (t nil))))
    (values names row-list emit-header plists)))

(defun %header-names-from-record (record dialect)
  ;; Preserve the key spelling even when the writer formats numbers differently.
  (mapcar (lambda (field)
            (let ((value (coerce-field field dialect)))
              (if (stringp value) value (princ-to-string value))))
          record))

(defun %first-duplicate (names)
  (let ((seen (make-hash-table :test #'equal)))
    (dolist (name names)
      (when (gethash name seen)
        (return name))
      (setf (gethash name seen) t))))

(defun %read-replacement-list ()
  (format *query-io* "Replacement list: ")
  (force-output *query-io*)
  (list (read *query-io*)))

(defun %proper-list-p (value)
  (handler-case (and (listp value) (list-length value))
    (type-error () nil)))

(defun %accept-header (names)
  (loop for duplicate = (%first-duplicate names)
        unless duplicate return names
        do (restart-case
               (error 'csv-duplicate-header
                      :message (format nil "Duplicate header name ~S" duplicate))
             (use-value (replacement)
               :report "Supply new header names for this and following rows"
               :interactive %read-replacement-list
               (unless (and (%proper-list-p replacement) (every #'stringp replacement))
                 (error 'csv-parse-error :message "Expected a list of header strings"))
               (setf names replacement))
             (continue ()
               :report "Keep the last value for each repeated key"
               (return names)))))

(defun %accept-fields (fields width)
  (loop for count = (length fields)
        while (> count width)
        do (restart-case
               (error 'csv-long-row
                      :message (format nil "Row has ~D fields for ~D names" count width))
             (use-value (replacement)
               :report "Supply replacement fields for this row"
               :interactive %read-replacement-list
               (unless (%proper-list-p replacement)
                 (error 'csv-parse-error :message "Expected a list of field values"))
               (setf fields replacement))
             (continue ()
               :report "Discard surplus fields for this row"
               (return fields)))
        finally (return fields)))

(defun %make-row-mapper (names)
  (let* ((keys (%accept-header names))
         (width (length keys)))
    (lambda (fields)
      (let ((values (%accept-fields fields width))
            (row (make-hash-table :test #'equal)))
        (loop for key in keys
              for value in values
              do (setf (gethash key row) value))
        row))))

(defun %row-from-values (values mapper)
  (if mapper (funcall mapper values) (coerce values 'vector)))

(defun %read-all-records (stream dialect skip-blank-lines)
  (let ((acc nil))
    (loop
      (let ((record (read-csv-record stream dialect :skip-blank-lines skip-blank-lines)))
        (cond
          ((eq record :eof) (return (nreverse acc)))
          ((eq record :skip))
          (t (push record acc)))))))

(defun %records-to-document (records header dialect)
  (let ((mapper (when (and records header)
                  (%make-row-mapper
                   (if (%explicit-header-p header)
                       (map 'list #'%key-string header)
                       (%header-names-from-record (pop records) dialect))))))
    (map 'vector
         (lambda (record)
           (%row-from-values (coerce-record record dialect) mapper))
         records)))

(defun %resolve-for-call (backend dialect overrides)
  (apply #'resolve-csv-dialect
         (or dialect
             (and backend (csv-backend-dialect backend))
             *csv-dialect*)
         overrides))

(defun encode (value &key stream dialect
                       (header (if *csv-backend* (csv-backend-header *csv-backend*) t))
                       (delimiter nil delimiter-p)
                       (quote-char nil quote-char-p)
                       (escape-char nil escape-char-p)
                       (double-quote nil double-quote-p)
                       (skip-initial-space nil skip-initial-space-p)
                       (line-terminator nil line-terminator-p)
                       (quoting nil quoting-p)
                       (formula-escape nil formula-escape-p))
  "Encode a sequence of rows. Returns a string unless STREAM is supplied.
Rows are hash-tables, alists or keyword plists (mappings), or vectors and
lists (positional). List rows are read as plists only when the first row is
a mapping. FORMULA-ESCAPE true guards against CSV formula injection (see
CSV-DIALECT-FORMULA-ESCAPE)."
  (let* ((overrides (append (when delimiter-p (list :delimiter delimiter))
                            (when quote-char-p (list :quote-char quote-char))
                            (when escape-char-p (list :escape-char escape-char))
                            (when double-quote-p (list :double-quote double-quote))
                            (when skip-initial-space-p
                              (list :skip-initial-space skip-initial-space))
                            (when line-terminator-p (list :line-terminator line-terminator))
                            (when quoting-p (list :quoting quoting))
                            (when formula-escape-p (list :formula-escape formula-escape))))
         (dialect (%resolve-for-call *csv-backend* dialect overrides))
         (rows (%ensure-row-sequence value)))
    (multiple-value-bind (header-names data-rows emit-header plists)
        (%prepare-encode rows header)
      (flet ((write-doc (out)
               (when emit-header
                 (write-csv-record out header-names dialect))
               (dolist (row data-rows)
                 (write-csv-record out (%row-fields row header-names plists) dialect))))
        (if stream
            (progn
              (write-doc stream)
              (values))
            (with-output-to-string (out)
              (write-doc out)))))))

(defun decode (source &key dialect (skip-blank-lines t)
                        (header (if *csv-backend* (csv-backend-header *csv-backend*) t))
                        (delimiter nil delimiter-p)
                        (quote-char nil quote-char-p)
                        (escape-char nil escape-char-p)
                        (double-quote nil double-quote-p)
                        (skip-initial-space nil skip-initial-space-p)
                        (line-terminator nil line-terminator-p)
                        (quoting nil quoting-p))
  "Decode SOURCE (string, octets, stream, or pathname) to a vector of rows.
SKIP-BLANK-LINES defaults to T. NIL reads an empty line as one empty field.
Mapped rows signal CSV-DUPLICATE-HEADER or CSV-LONG-ROW before losing data."
  (let* ((overrides (append (when delimiter-p (list :delimiter delimiter))
                            (when quote-char-p (list :quote-char quote-char))
                            (when escape-char-p (list :escape-char escape-char))
                            (when double-quote-p (list :double-quote double-quote))
                            (when skip-initial-space-p
                              (list :skip-initial-space skip-initial-space))
                            (when line-terminator-p (list :line-terminator line-terminator))
                            (when quoting-p (list :quoting quoting))))
         (dialect (%resolve-for-call *csv-backend* dialect overrides)))
    (%call-with-input
     source
     (lambda (in)
       (skip-utf8-bom in)
       (%records-to-document (%read-all-records in dialect skip-blank-lines) header dialect)))))

(defun encode-to-octets (value &rest args &key &allow-other-keys)
  "UTF-8 octets of (ENCODE VALUE …)."
  (babel:string-to-octets (apply #'encode value args) :encoding :utf-8))

(defun decode-octets (octets &rest args &key &allow-other-keys)
  "DECODE UTF-8 OCTETS."
  (apply #'decode octets args))
