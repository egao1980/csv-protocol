(in-package #:csv-protocol)

(defclass csv-serdes-backend (serdes-protocol:serdes-backend csv-backend) ()
  (:documentation "serdes-protocol implementor for :csv / :tsv."))

(defun make-csv-serdes-backend (&key dialect (header t))
  (make-instance 'csv-serdes-backend :dialect dialect :header header))

(defun %backend-dialect (backend)
  (or (csv-backend-dialect backend) *csv-dialect*))

(defmethod serdes-protocol:backend-encode ((backend csv-serdes-backend) value &key stream)
  (encode value :stream stream
                :dialect (%backend-dialect backend)
                :header (csv-backend-header backend)))

(defmethod serdes-protocol:backend-decode ((backend csv-serdes-backend) source &key)
  (decode source :dialect (%backend-dialect backend)
                 :header (csv-backend-header backend)))

(defclass csv-character-input-stream (serdes-protocol:serdes-character-input-stream)
  ((dialect :initarg :dialect :reader stream-dialect)
   (header :initarg :header :initform t :reader stream-header)
   (mapper :initform nil :accessor stream-mapper)
   (skip-blank-lines :initarg :skip-blank-lines :initform t :reader stream-skip-blank-lines)
   (bom-skipped :initform nil :accessor stream-bom-skipped)))

(defclass csv-character-output-stream (serdes-protocol:serdes-character-output-stream)
  ((dialect :initarg :dialect :reader stream-dialect)
   (header :initarg :header :initform t :reader stream-header)
   (header-names :initform nil :accessor stream-header-names)
   (header-written :initform nil :accessor stream-header-written)))

(defun %ensure-character-element-type (element-type)
  (unless (subtypep element-type 'character)
    (error 'csv-error
           :message (format nil "csv streams are character, got ~S" element-type))))

(defmethod serdes-protocol:backend-make-input-stream ((backend csv-serdes-backend)
                                                      underlying
                                                      &key (element-type 'character))
  (%ensure-character-element-type element-type)
  (make-instance 'csv-character-input-stream
                 :underlying underlying
                 :backend backend
                 :dialect (resolve-csv-dialect (%backend-dialect backend))
                 :header (csv-backend-header backend)))

(defmethod serdes-protocol:backend-make-output-stream ((backend csv-serdes-backend)
                                                       underlying
                                                       &key (element-type 'character))
  (%ensure-character-element-type element-type)
  (make-instance 'csv-character-output-stream
                 :underlying underlying
                 :backend backend
                 :dialect (resolve-csv-dialect (%backend-dialect backend))
                 :header (csv-backend-header backend)))

(defun make-csv-input-stream (underlying &key dialect
                                           (header nil header-p)
                                           (skip-blank-lines t)
                                           (element-type 'character)
                                           (delimiter nil delimiter-p)
                                           (quote-char nil quote-char-p)
                                           (escape-char nil escape-char-p)
                                           (double-quote nil double-quote-p)
                                           (skip-initial-space nil skip-initial-space-p)
                                           (line-terminator nil line-terminator-p)
                                           (quoting nil quoting-p))
  "Read rows from UNDERLYING. SKIP-BLANK-LINES defaults to T.
NIL reads each blank record as one empty field."
  (%ensure-character-element-type element-type)
  (let* ((overrides (append (when delimiter-p (list :delimiter delimiter))
                            (when quote-char-p (list :quote-char quote-char))
                            (when escape-char-p (list :escape-char escape-char))
                            (when double-quote-p (list :double-quote double-quote))
                            (when skip-initial-space-p
                              (list :skip-initial-space skip-initial-space))
                            (when line-terminator-p (list :line-terminator line-terminator))
                            (when quoting-p (list :quoting quoting))))
         (resolved (apply #'resolve-csv-dialect
                          (or dialect
                              (and *csv-backend* (csv-backend-dialect *csv-backend*))
                              *csv-dialect*)
                          overrides))
         (hdr (if header-p
                  header
                  (if *csv-backend* (csv-backend-header *csv-backend*) t))))
    (make-instance 'csv-character-input-stream
                   :underlying underlying
                   :backend (or *csv-backend* (make-csv-serdes-backend :dialect resolved
                                                                       :header hdr))
                   :dialect resolved
                   :skip-blank-lines skip-blank-lines
                   :header hdr)))

(defun make-csv-output-stream (underlying &key dialect
                                            (header nil header-p)
                                            (element-type 'character)
                                            (delimiter nil delimiter-p)
                                            (quote-char nil quote-char-p)
                                            (escape-char nil escape-char-p)
                                            (double-quote nil double-quote-p)
                                            (skip-initial-space nil skip-initial-space-p)
                                            (line-terminator nil line-terminator-p)
                                            (quoting nil quoting-p)
                                            (formula-escape nil formula-escape-p))
  (%ensure-character-element-type element-type)
  (let* ((overrides (append (when delimiter-p (list :delimiter delimiter))
                            (when quote-char-p (list :quote-char quote-char))
                            (when escape-char-p (list :escape-char escape-char))
                            (when double-quote-p (list :double-quote double-quote))
                            (when skip-initial-space-p
                              (list :skip-initial-space skip-initial-space))
                            (when line-terminator-p (list :line-terminator line-terminator))
                            (when quoting-p (list :quoting quoting))
                            (when formula-escape-p (list :formula-escape formula-escape))))
         (resolved (apply #'resolve-csv-dialect
                          (or dialect
                              (and *csv-backend* (csv-backend-dialect *csv-backend*))
                              *csv-dialect*)
                          overrides))
         (hdr (if header-p
                  header
                  (if *csv-backend* (csv-backend-header *csv-backend*) t))))
    (when (%explicit-header-p hdr)
      (setf hdr (mapcar #'%key-string (coerce hdr 'list))))
    (make-instance 'csv-character-output-stream
                   :underlying underlying
                   :backend (or *csv-backend* (make-csv-serdes-backend :dialect resolved
                                                                       :header hdr))
                   :dialect resolved
                   :header hdr)))

(defun %maybe-skip-bom (stream)
  (unless (stream-bom-skipped stream)
    (skip-utf8-bom (serdes-protocol:underlying-stream stream))
    (setf (stream-bom-skipped stream) t)))

(defun %record-to-row (record dialect mapper)
  (%row-from-values (coerce-record record dialect) mapper))

(defmethod serdes-protocol:stream-decode-value ((stream csv-character-input-stream) &key)
  (%maybe-skip-bom stream)
  (let ((dialect (stream-dialect stream))
        (header (stream-header stream)))
    (loop for record = (read-csv-record (serdes-protocol:underlying-stream stream) dialect
                                        :skip-blank-lines (stream-skip-blank-lines stream))
          until (eq record :eof)
          unless (eq record :skip)
            do (let* ((initialize (and header (not (stream-mapper stream))))
                      (infer-header (and initialize (not (%explicit-header-p header)))))
                 (when initialize
                   (setf (stream-mapper stream)
                         (%make-row-mapper
                          (if infer-header
                              (%header-names-from-record record dialect)
                              (map 'list #'%key-string header)))))
                 (unless infer-header
                   (return (%record-to-row record dialect (stream-mapper stream)))))
          finally (return :eof))))

(defmethod serdes-protocol:stream-encode-value ((stream csv-character-output-stream) value &key)
  (let* ((dialect (stream-dialect stream))
         (out (serdes-protocol:underlying-stream stream))
         (header (stream-header stream)))
    (unless (stream-header-written stream)
      (cond
        ((%explicit-header-p header)
         (let ((names (mapcar #'%key-string (coerce header 'list))))
           (setf (stream-header-names stream) names)
           (write-csv-record out names dialect)))
        ((and header (%row-mapping-p value))
         (let ((names (%row-keys value)))
           (setf (stream-header-names stream) names)
           (write-csv-record out names dialect)))
        (t
         (when (%row-mapping-p value)
           (setf (stream-header-names stream) (%row-keys value)))))
      (setf (stream-header-written stream) t))
    (write-csv-record out (%row-fields value (stream-header-names stream)) dialect)
    value))

(defclass csv-event-parser (serdes-protocol:serdes-event-parser)
  ((input :initarg :input :reader event-parser-input)
   (close-fn :initarg :close-fn :initform nil :accessor event-parser-close-fn)
   (dialect :initarg :dialect :reader event-parser-dialect)
   (header :initarg :header :reader event-parser-header)
   (skip-blank-lines :initarg :skip-blank-lines :initform t :reader event-parser-skip-blank-lines)
   (max-string-length :initarg :max-string-length :initform nil :reader event-parser-max-string-length)
   (mapper :initform nil :accessor event-parser-mapper)
   (fields :initform nil :accessor event-parser-fields)
   (header-names :initform nil :accessor event-parser-header-names)
   (started :initform nil :accessor event-parser-started)
   (queue :initform (make-array 8 :adjustable t :fill-pointer 0) :reader event-parser-queue)
   (qhead :initform 0 :accessor event-parser-qhead)))

(defmethod serdes-protocol:close-event-parser ((parser csv-event-parser))
  (let ((close (shiftf (event-parser-close-fn parser) nil))
        (queue (event-parser-queue parser)))
    (fill queue nil)
    (setf (fill-pointer queue) 0
          (event-parser-qhead parser) 0
          (event-parser-fields parser) nil)
    (unwind-protect
         (when close (funcall close))
      (call-next-method)))
  nil)

(defun %event-enqueue (parser event value)
  (vector-push-extend (cons event value) (event-parser-queue parser)))

(defun %event-dequeue (parser)
  (let ((queue (event-parser-queue parser))
        (head (event-parser-qhead parser)))
    (when (< head (fill-pointer queue))
      (let ((cell (aref queue head)))
        (setf (aref queue head) nil)
        (incf (event-parser-qhead parser))
        (when (= (event-parser-qhead parser) (fill-pointer queue))
          (setf (fill-pointer queue) 0
                (event-parser-qhead parser) 0))
        (values (car cell) (cdr cell))))))

(defun %open-event-source (source)
  (etypecase source
    (stream (values source (constantly nil)))
    (string
     (let ((s (make-string-input-stream source)))
       (values s (lambda () (close s)))))
    ((vector (unsigned-byte 8))
     (let ((s (make-string-input-stream
               (babel:octets-to-string source :encoding :utf-8))))
       (values s (lambda () (close s)))))
    (pathname
     (let ((s (open source :direction :input :external-format :utf-8)))
       (values s (lambda () (close s)))))))

(defun %refill-events (parser)
  ;; Once the event queue is drained, release the previous raw row even at EOF.
  (setf (event-parser-fields parser) nil)
  (let* ((dialect (event-parser-dialect parser))
         (record (read-csv-record (event-parser-input parser) dialect
                                  :skip-blank-lines (event-parser-skip-blank-lines parser)
                                  :max-string-length (event-parser-max-string-length parser)))
         (header (event-parser-header parser)))
    (case record
      (:eof (return-from %refill-events nil))
      (:skip (return-from %refill-events t)))
    (when (and header (not (event-parser-started parser)))
      (let* ((explicit (%explicit-header-p header))
             (names (if explicit
                        (map 'list #'%key-string header)
                        (%header-names-from-record record dialect))))
        (setf (event-parser-header-names parser) names
              (event-parser-started parser) t)
        (%event-enqueue parser :header (coerce names 'vector))
        (unless explicit (return-from %refill-events t))))
    (setf (event-parser-fields parser) (coerce-record record dialect))
    (%event-enqueue parser :begin-row nil)
    (dolist (field (event-parser-fields parser))
      (%event-enqueue parser :field field))
    (%event-enqueue parser :end-row nil)
    t))

(defmethod serdes-protocol:parse-next-event ((parser csv-event-parser))
  (loop
    (multiple-value-bind (event value) (%event-dequeue parser)
      (when event
        (return (values event value))))
    (unless (%refill-events parser)
      (return (values nil nil)))))

(defmethod serdes-protocol:parse-next-element ((parser csv-event-parser) &key)
  (loop
    ;; A raw pull may already have consumed the header or part of this row.
    (when (and (event-parser-header parser) (event-parser-started parser)
               (not (event-parser-mapper parser)))
      (setf (event-parser-mapper parser)
            (%make-row-mapper (event-parser-header-names parser))))
    (case (serdes-protocol:parse-next-event parser)
      ((nil) (return :eof))
      (:end-row
       (return (%row-from-values (shiftf (event-parser-fields parser) nil)
                                 (event-parser-mapper parser)))))))

(defun %make-csv-event-parser (source dialect header &key (skip-blank-lines t) max-string-length)
  (check-type max-string-length (or null (integer 0 *)))
  (multiple-value-bind (in close) (%open-event-source source)
    (skip-utf8-bom in)
    (make-instance 'csv-event-parser
                   :backend (or *csv-backend* (make-csv-serdes-backend :dialect dialect
                                                                       :header header))
                   :source source
                   :input in
                   :skip-blank-lines skip-blank-lines
                   :max-string-length max-string-length
                   :close-fn close
                   :dialect (resolve-csv-dialect dialect)
                   :header header)))

(defmethod serdes-protocol:backend-make-event-parser ((backend csv-serdes-backend) source
                                                      &key max-depth max-string-length)
  (declare (ignore max-depth))
  (%make-csv-event-parser source (%backend-dialect backend) (csv-backend-header backend)
                          :max-string-length max-string-length))

(defun make-csv-event-parser (source &key dialect max-string-length
                                       (skip-blank-lines t)
                                       (header nil header-p)
                                       (delimiter nil delimiter-p)
                                       (quote-char nil quote-char-p)
                                       (escape-char nil escape-char-p)
                                       (double-quote nil double-quote-p)
                                       (skip-initial-space nil skip-initial-space-p)
                                       (line-terminator nil line-terminator-p)
                                       (quoting nil quoting-p))
  "Make a pull parser. SKIP-BLANK-LINES defaults to T. MAX-STRING-LENGTH
limits decoded characters per field, including headers, or NIL for no limit.
Close with SERDES-PROTOCOL:CLOSE-EVENT-PARSER. Caller streams remain open."
  (let* ((overrides (append (when delimiter-p (list :delimiter delimiter))
                            (when quote-char-p (list :quote-char quote-char))
                            (when escape-char-p (list :escape-char escape-char))
                            (when double-quote-p (list :double-quote double-quote))
                            (when skip-initial-space-p
                              (list :skip-initial-space skip-initial-space))
                            (when line-terminator-p (list :line-terminator line-terminator))
                            (when quoting-p (list :quoting quoting))))
         (resolved (apply #'resolve-csv-dialect
                          (or dialect
                              (and *csv-backend* (csv-backend-dialect *csv-backend*))
                              *csv-dialect*)
                          overrides))
         (hdr (if header-p
                  header
                  (if *csv-backend* (csv-backend-header *csv-backend*) t))))
    (%make-csv-event-parser source resolved hdr :skip-blank-lines skip-blank-lines
                                                :max-string-length max-string-length)))

(defun use-csv-backend (&key dialect (header t))
  "Bind *CSV-BACKEND* and register :csv. Returns the backend."
  (let ((backend (make-csv-serdes-backend :dialect dialect :header header)))
    (setf *csv-backend* backend)
    (serdes-protocol:register-format :csv backend)
    backend))

(defun use-csv-serdes-backend (&key dialect (header t))
  (use-csv-backend :dialect dialect :header header))

(defun %install-formats ()
  (let ((csv (make-csv-serdes-backend))
        (tsv (make-csv-serdes-backend :dialect :tsv)))
    (setf *csv-backend* csv)
    (serdes-protocol:register-format :csv csv)
    (serdes-protocol:register-format :tsv tsv)
    csv))

(%install-formats)
