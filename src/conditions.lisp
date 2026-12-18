(in-package #:csv-protocol)

(define-condition csv-error (error)
  ((message :initarg :message :reader csv-error-message :initform nil))
  (:report (lambda (c s)
             (format s "CSV error~@[: ~a~]" (csv-error-message c)))))

(define-condition csv-encode-error (csv-error) ())

(define-condition csv-parse-error (csv-error) ())

(define-condition csv-duplicate-header (csv-parse-error) ()
  (:documentation "A mapped header repeats a key. USE-VALUE supplies a list of
replacement names for all rows. CONTINUE keeps the last value for each key."))

(define-condition csv-long-row (csv-parse-error) ()
  (:documentation "A mapped row has more values than header names. USE-VALUE
replaces this row's field list. CONTINUE discards its surplus values."))
