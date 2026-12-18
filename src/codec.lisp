(in-package #:csv-protocol)

(defun skip-utf8-bom (stream)
  (let ((c (peek-char nil stream nil nil)))
    (when (and c (char= c #\ufeff))
      (read-char stream)))
  (values))

(defun %record-terminator-p (char)
  (or (char= char #\Newline) (char= char #\Return)))

(defun %consume-record-terminator (stream first-char)
  (when (and (char= first-char #\Return)
             (eql (peek-char nil stream nil nil) #\Newline))
    (read-char stream))
  (values))

(defun %resync-to-next-record (stream)
  (loop for c = (read-char stream nil nil)
        while c
        when (%record-terminator-p c)
          do (%consume-record-terminator stream c)
             (return))
  (values))

(defun %push-field (fields buf quoted-p)
  (cons (cons (copy-seq buf) quoted-p) fields))

(defun %read-escaped (stream)
  (or (read-char stream nil nil)
      (error 'csv-parse-error :message "truncated escape at end of input")))

(defun %read-csv-record (stream dialect skip-blank-lines max-string-length)
  (let* ((delimiter (csv-dialect-delimiter dialect))
         (quote-char (csv-dialect-quote-char dialect))
         (escape-char (csv-dialect-escape-char dialect))
         (double-quote (csv-dialect-double-quote dialect))
         (skip-space (csv-dialect-skip-initial-space dialect))
         (buf (make-array 16 :element-type 'character :adjustable t :fill-pointer 0))
         (fields nil)
         (quoted-p nil)
         (state :field-start)
         (saw-char nil))
    (labels ((clear-field ()
               (setf (fill-pointer buf) 0
                     quoted-p nil))
             (add (c)
               (when (and max-string-length (>= (fill-pointer buf) max-string-length))
                 (error 'csv-parse-error
                        :message (format nil "Field exceeds ~D characters" max-string-length)))
               (vector-push-extend c buf))
             (finish-field ()
               (setf fields (%push-field fields buf quoted-p))
               (clear-field)
               (setf state :field-start))
             (finish-record ()
               (nreverse fields)))
      (loop
        (let ((c (read-char stream nil nil)))
          (unless c
            (return
             (cond
               ((eq state :in-quoted)
                (error 'csv-parse-error :message "unclosed quoted field"))
               ((and (not saw-char) (null fields))
                :eof)
               (t
                (finish-field)
                (finish-record)))))
          (when (and skip-blank-lines (not saw-char) (%record-terminator-p c))
            (%consume-record-terminator stream c)
            (return :skip))
          (setf saw-char t)
          (case state
            (:field-start
             (cond
               ((and skip-space (char= c #\Space))
                nil)
               ((%record-terminator-p c)
                (%consume-record-terminator stream c)
                (finish-field)
                (return (finish-record)))
               ((char= c delimiter)
                (finish-field))
               ((and quote-char (char= c quote-char))
                (setf quoted-p t
                      state :in-quoted))
               ((and escape-char (char= c escape-char))
                (add (%read-escaped stream))
                (setf state :in-field))
               (t
                (add c)
                (setf state :in-field))))
            (:in-field
             (cond
               ((and escape-char (char= c escape-char))
                (add (%read-escaped stream)))
               ((%record-terminator-p c)
                (%consume-record-terminator stream c)
                (finish-field)
                (return (finish-record)))
               ((char= c delimiter)
                (finish-field))
               (t
                (add c))))
            (:in-quoted
             (cond
               ((and escape-char (char= c escape-char))
                (add (%read-escaped stream)))
               ((and quote-char (char= c quote-char))
                (if (and double-quote
                         (eql (peek-char nil stream nil nil) quote-char))
                    (progn
                      (read-char stream)
                      (add quote-char))
                    (setf state :after-quoted)))
               (t
                (add c))))
            (:after-quoted
             (cond
               ((char= c #\Space)
                nil)
               ((%record-terminator-p c)
                (%consume-record-terminator stream c)
                (finish-field)
                (return (finish-record)))
               ((char= c delimiter)
                (finish-field))
               (t
                (error 'csv-parse-error
                       :message (format nil "data after closing quote: ~S" c)))))))))))

(defun %coerce-use-record (value)
  (cond
    ((eq value :skip) :skip)
    ((eq value :eof) :eof)
    ((listp value)
     (mapcar (lambda (item)
               (if (and (consp item) (stringp (car item)))
                   item
                   (cons (if (stringp item) item (princ-to-string item)) nil)))
             value))
    (t (error 'csv-parse-error :message "use-value expects a list of fields"))))

(defun read-csv-record (stream dialect &key (skip-blank-lines t) max-string-length)
  "Read one record from STREAM.
   Returns a list of (string . quoted-p), :eof, or :skip."
  ;; A buffered character may survive CLOSE on some implementations.
  (unless (open-stream-p stream)
    (error 'stream-error :stream stream))
  (restart-case
      (%read-csv-record stream dialect skip-blank-lines max-string-length)
    (use-value (value)
      :report "Use a supplied record (list of strings) instead"
      :interactive (lambda ()
                     (format *query-io* "Record (list of strings): ")
                     (force-output *query-io*)
                     (list (read *query-io*)))
      (%coerce-use-record value))
    (continue ()
      :report "Skip this record"
      (%resync-to-next-record stream)
      :skip)))

(defconstant +max-number-length+ 4300
  "Longest field :NONNUMERIC reads as a number (Python's int_max_str_digits):
longer digit strings cost quadratic time.")

(defun %digits-end (string start)
  (or (position-if-not #'digit-char-p string :start start) (length string)))

(defun %decimal-double (magnitude)
  ;; ABCL can round a rational straight to zero in the subnormal range.
  ;; Round once in units of the smallest positive double instead.
  (if (< magnitude (rational least-positive-normalized-double-float))
      (* (round magnitude (rational least-positive-double-float))
         least-positive-double-float)
      (float magnitude 1.0d0)))

(defun %try-number (string)
  "STRING (spaces and tabs trimmed) as an integer ([+-]digits) or a
double-float (decimal: [+-]digits[.digits][e[+-]digits], digits on at least
one side of the point), or NIL. Parsed without the Lisp reader. Values
outside the double-float range and fields longer than +MAX-NUMBER-LENGTH+
give NIL."
  (let* ((s (string-trim '(#\Space #\Tab) string))
         (n (length s))
         (i 0)
         (negative nil))
    (when (or (zerop n) (> n +max-number-length+))
      (return-from %try-number nil))
    (when (find (char s 0) "+-")
      (setf negative (char= (char s 0) #\-)
            i 1))
    (let* ((int-start i)
           (int-end (%digits-end s i))
           (frac-start int-end)
           (frac-end int-end)
           (point nil)
           (exponent nil))
      (when (and (< int-end n) (char= (char s int-end) #\.))
        (setf point t
              frac-start (1+ int-end)
              frac-end (%digits-end s frac-start)))
      (when (and (= int-start int-end) (= frac-start frac-end))
        (return-from %try-number nil))
      (setf i frac-end)
      (when (and (< i n) (char-equal (char s i) #\e))
        (let* ((sign-start (1+ i))
               (digits-start (if (and (< sign-start n) (find (char s sign-start) "+-"))
                                 (1+ sign-start)
                                 sign-start))
               (digits-end (%digits-end s digits-start)))
          (when (= digits-start digits-end)
            (return-from %try-number nil))
          (setf exponent (parse-integer s :start sign-start :end digits-end)
                i digits-end)))
      (unless (= i n)
        (return-from %try-number nil))
      (if (not (or point exponent))
          (parse-integer s)
          (let* ((digits (concatenate 'string
                                      (subseq s int-start int-end)
                                      (subseq s frac-start frac-end)))
                 (mantissa (parse-integer digits))
                 (scale (- (or exponent 0) (- frac-end frac-start)))
                 (order (+ scale (length (string-left-trim "0" digits)))))
            (cond
              ((zerop mantissa) (if negative -0.0d0 0.0d0))
              ;; |value| is in [10^(order-1), 10^order): past the double range
              ;; (about 4.9d-324 to 1.8d308) leave the text as it is.
              ((or (> order 309) (< order -323)) nil)
              (t
               (let ((value (handler-case (%decimal-double (* mantissa (expt 10 scale)))
                              (arithmetic-error () nil))))
                 (and value
                      (/= value 0)
                      (if negative (- value) value))))))))))

(defun coerce-field (field-info dialect)
  (destructuring-bind (string . quoted-p) field-info
    (if (and (eq (csv-dialect-quoting dialect) :nonnumeric)
             (not quoted-p)
             (plusp (length string)))
        (or (%try-number string) string)
        string)))

(defun coerce-record (record dialect)
  (mapcar (lambda (field) (coerce-field field dialect)) record))

(defun %field-string (value)
  (cond
    ((stringp value) value)
    ((null value) "")
    ((symbolp value) (symbol-name value))
    ((floatp value)
     ;; With matching precision the printer uses a decimal or an E exponent.
     (let ((*read-default-float-format*
             (etypecase value
               (single-float 'single-float)
               (double-float 'double-float)
               (short-float 'short-float)
               (long-float 'long-float))))
       (princ-to-string value)))
    (t (princ-to-string value))))

(defun %needs-minimal-quote-p (string dialect)
  (let ((delimiter (csv-dialect-delimiter dialect))
        (quote-char (csv-dialect-quote-char dialect)))
    (loop for c across string
          thereis (or (char= c delimiter)
                      (and quote-char (char= c quote-char) (csv-dialect-double-quote dialect))
                      (find c (csv-dialect-line-terminator dialect))
                      (char= c #\Newline)
                      (char= c #\Return)))))

(defun %quote-field-p (value string dialect)
  (ecase (csv-dialect-quoting dialect)
    (:all t)
    (:none nil)
    (:minimal (%needs-minimal-quote-p string dialect))
    (:nonnumeric (not (numberp value)))))

(defun %formula-field-p (value)
  "VALUE is a non-numeric field a spreadsheet would read as a formula: it
starts with = + - @ Tab or CR (OWASP CSV Injection)."
  (and (not (numberp value))
       (let ((string (%field-string value)))
         (and (plusp (length string))
              (find (char string 0)
                    (coerce (list #\= #\+ #\- #\@ #\Tab #\Return) 'string))))))

(defun write-csv-field (stream value dialect &optional sole-field)
  (let* ((formula (and (csv-dialect-formula-escape dialect)
                       (%formula-field-p value)))
         (string (if formula
                     (concatenate 'string "'" (%field-string value))
                     (%field-string value)))
         (quote-char (csv-dialect-quote-char dialect))
         (escape-char (csv-dialect-escape-char dialect))
         (double-quote (csv-dialect-double-quote dialect))
         (no-quotes (eq (csv-dialect-quoting dialect) :none))
         (single-empty (and sole-field (zerop (length string))))
         (quoted (or single-empty (and formula (not no-quotes))
                     (%quote-field-p value string dialect))))
    (when (and single-empty no-quotes)
      (error 'csv-encode-error :message "A single empty field requires quoting"))
    (when quoted (write-char quote-char stream))
    (loop for c across string
          do (cond
               ((eql c escape-char)
                (write-char c stream))
               ((eql c quote-char)
                (cond
                  ((and quoted double-quote) (write-char quote-char stream))
                  (escape-char (write-char escape-char stream))
                  (t (error 'csv-encode-error :message "Embedded quote requires an escape character"))))
               ((and no-quotes
                     (or (char= c (csv-dialect-delimiter dialect))
                         (%record-terminator-p c)
                         (find c (csv-dialect-line-terminator dialect))))
                (write-char escape-char stream)))
             (write-char c stream))
    (when quoted (write-char quote-char stream))))

(defun write-csv-record (stream fields dialect)
  (let ((first t))
    (dolist (field fields)
      (unless first
        (write-char (csv-dialect-delimiter dialect) stream))
      (setf first nil)
      (write-csv-field stream field dialect (null (rest fields))))
    (write-string (csv-dialect-line-terminator dialect) stream))
  (values))
