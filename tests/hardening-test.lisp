(in-package #:csv-protocol/tests)

;;; Review 2026-12-17 (cl-stack#892): list rows with NIL / T (#3), the
;;; :nonnumeric number reader (#4), formula injection (#5).

(defun %lines (&rest lines)
  (format nil "~{~a~c~c~}" (loop for l in lines append (list l #\Return #\Newline))))

(deftest list-rows-with-symbols-are-positional
  (ok (string= (%lines "a,b" ",c" "T,d" "e,")
               (encode '(("a" "b") (nil "c") (t "d") ("e" nil)) :header nil)))
  (ok (string= (%lines "," "a,b") (encode '((nil nil) ("a" "b")))))
  (ok (string= (%lines ",c" "T,d") (encode '((nil "c") (t "d")))))
  (ok (string= (%lines "x,y" ",c" "T,d")
               (encode '((nil "c") (t "d")) :header '("x" "y"))))
  ;; positional rows stay positional when a later row looks like a plist
  (ok (string= (%lines "a,b" "X,1") (encode '(("a" "b") (:x 1)) :header nil))))

(deftest keyword-plist-rows-are-mappings
  (ok (string= (%lines "name,age" "ann,3") (encode '((:name "ann" :age 3)))))
  (ok (string= (%lines "age" "3") (encode '((:name "ann" :age 3)) :header '("age")))))

(deftest stream-list-row-with-nil
  (let ((out (with-output-to-string (s)
               (let ((csv (make-csv-output-stream s :header nil)))
                 (serdes-protocol:stream-encode-value csv '(nil "c"))
                 (serdes-protocol:stream-encode-value csv '(t "d"))))))
    (ok (string= (%lines ",c" "T,d") out))))

(deftest nonnumeric-reads-numbers-only
  (let* ((before (list (find-symbol "ZZQQ-LANE-PROBE" :cl-user)
                       (find-symbol "ZZQQ-LANE-KW" :keyword)))
         (row (aref (decode (format nil "zzqq-lane-probe,cl-user::zzqq-lane-probe,:zzqq-lane-kw,#9(a),#30000000(a),#x10,1/3,#c(1 2),#b101,#.(+ 1 2)~%")
                            :header nil :quoting :nonnumeric)
                    0)))
    (ok (equal '(nil nil) before))
    (ok (every #'stringp row))
    (ok (equalp #("zzqq-lane-probe" "cl-user::zzqq-lane-probe" ":zzqq-lane-kw" "#9(a)"
                  "#30000000(a)" "#x10" "1/3" "#c(1 2)" "#b101" "#.(+ 1 2)")
                row))
    (ok (null (find-symbol "ZZQQ-LANE-PROBE" :cl-user)))
    (ok (null (find-symbol "ZZQQ-LANE-KW" :keyword)))))

(deftest nonnumeric-number-syntax
  (let ((row (aref (decode "1,-2,+3,007,2.5,-.5,1.,1e3,1.5E-2, 4 ,1d0,1.5f0,inf,nan,1_000,0x10,--1,1e,.,-"
                           :header nil :quoting :nonnumeric)
                   0)))
    (ok (equalp (list 1 -2 3 7 2.5d0 -0.5d0 1.0d0 1000.0d0 0.015d0 4
                      "1d0" "1.5f0" "inf" "nan" "1_000" "0x10" "--1" "1e" "." "-")
                (coerce row 'list)))
    (ok (typep (aref row 4) 'double-float))
    (ok (typep (aref row 6) 'double-float) "1. is a float, not the integer 1")))

(deftest nonnumeric-agrees-with-python
  ;; tests/fixtures/nonnumeric.txt (gen-nonnumeric.py). Python's float()
  ;; also takes 1_000, inf, nan and gives inf for 1e400: those stay text here.
  (with-open-file (in (asdf:system-relative-pathname "csv-protocol" "tests/fixtures/nonnumeric.txt"))
    (loop for line = (read-line in nil)
          while line
          unless (char= (char line 0) #\#)
            do (let* ((space (position #\Space line))
                      (field (subseq line 0 space))
                      (python (subseq line (1+ space)))
                      (ours (aref (aref (decode field :header nil :quoting :nonnumeric) 0) 0)))
                 (cond
                   ((or (string= python "error") (member python '("inf" "nan") :test #'string=)
                        (find #\_ field))
                    (ok (equal field ours) field))
                   (t
                    (let ((expected (let ((*read-default-float-format* 'double-float)
                                          (*read-eval* nil))
                                      (read-from-string python))))
                      (ok (and (realp ours) (= expected ours)) field))))))))

(deftest nonnumeric-huge-tokens-stay-strings
  ;; out of double range: left as text, without building the number first
  (let* ((start (get-internal-real-time))
         (row (aref (decode "1e999999999,1e-999999999,1e400" :header nil :quoting :nonnumeric) 0)))
    (ok (equalp #("1e999999999" "1e-999999999" "1e400") row))
    (ok (< (- (get-internal-real-time) start) internal-time-units-per-second))))

(deftest formula-escape-off-by-default
  (ok (string= (%lines "=1+2,@SUM(A1),-5") (encode '(("=1+2" "@SUM(A1)" -5)) :header nil))))

(deftest formula-escape-owasp
  (ok (string= (%lines "\"'=1+2\",\"'+1\",\"'-x\",\"'@SUM(A1)\",-5,2,ok")
               (encode '(("=1+2" "+1" "-x" "@SUM(A1)" -5 2 "ok")) :header nil :formula-escape t)))
  (ok (string= (%lines (format nil "\"'~cx\",\"'~cy\"" #\Tab #\Return))
               (encode (list (list (format nil "~cx" #\Tab) (format nil "~cy" #\Return)))
                       :header nil :formula-escape t)))
  ;; embedded quotes are still doubled
  (ok (string= (%lines "\"'=\"\"a\"\"\"")
               (encode '(("=\"a\"")) :header nil :formula-escape t)))
  (ok (csv-dialect-formula-escape (make-csv-dialect :formula-escape t)))
  (ok (null (csv-dialect-formula-escape (resolve-csv-dialect :rfc4180))))
  (let ((out (with-output-to-string (s)
               (serdes-protocol:stream-encode-value
                (make-csv-output-stream s :header nil :formula-escape t)
                '("=cmd")))))
    (ok (string= (%lines "\"'=cmd\"") out))))

;;; csv-protocol#7. Wire examples from Python csv.writer(io.StringIO(),
;;; escapechar="\\") with symbol values supplied as strings and NIL as None.

(deftest writer-portable-floats
  (ok (string= (%lines "1.5,-2.25,0.125")
               (encode '(#(1.5d0 -2.25d0 0.125f0)) :header nil)))
  ;; Scientific notation is fine if it parses outside the Lisp reader.
  (let ((wire (encode '(#(1.25d20 1.25d-20)) :header nil :quoting :nonnumeric)))
    (ok (not (find-if (lambda (c) (find c "dDfFsSlL")) wire)))
    (ok (equalp #(#(1.25d20 1.25d-20))
                (decode wire :header nil :quoting :nonnumeric)))))

(deftest writer-symbol-values
  (let ((*print-case* :downcase))
    (ok (string= (%lines "FOO,MiXeD,T,")
                 (encode '(#(:foo |MiXeD| t nil)) :header nil)))
    (ok (string= (%lines "key" "MiXeD")
                 (encode '((:key |MiXeD|)))))))

(deftest writer-escape-character
  (let* ((rows '(#("x,\\" "left\\right" "a\"b\\")))
         (wire (encode rows :header nil :escape-char #\\)))
    (ok (string= (%lines "\"x,\\\\\",left\\\\right,\"a\"\"b\\\\\"") wire))
    (ok (equalp (coerce rows 'vector)
                (decode wire :header nil :escape-char #\\))))
  (let ((out (with-output-to-string (s)
               (serdes-protocol:stream-encode-value
                (make-csv-output-stream s :header nil :escape-char #\\ :double-quote nil)
                #("a,\"b\\")))))
    (ok (string= (%lines "\"a,\\\"b\\\\\"") out))))

(deftest writer-single-empty-field
  (let ((wire (encode '(#("") #(nil)) :header nil)))
    (ok (string= (%lines "\"\"" "\"\"") wire))
    (ok (equalp #(#("") #("")) (decode wire :header nil))))
  (ok (signals (encode '(#("")) :header nil :quoting :none :escape-char #\\)
               'csv-encode-error)))

(defun %read-rows (reader text &rest options)
  "Collect the same rows through each public reader."
  (ecase reader
    (:document (coerce (apply #'decode text options) 'list))
    (:stream
     (with-input-from-string (in text)
       (let ((stream (apply #'make-csv-input-stream in options)))
         (loop for row = (serdes-protocol:stream-decode-value stream)
               until (eq row :eof) collect row))))
    (:element
     (let ((parser (apply #'make-csv-event-parser text options)))
       (unwind-protect
            (loop for row = (serdes-protocol:parse-next-element parser)
                  until (eq row :eof) collect row)
         (serdes-protocol:close-event-parser parser))))))

(deftest-parametrize skip-only-blank-lines
    ((reader) (:document) (:stream) (:element))
  (let* ((text (%lines "" "a" "" "\"\"" " " "\"x" "" "y\"" ""))
         (rows (%read-rows reader text)))
    (ok (equal (list "" " " (concatenate 'string (%lines "x" "") "y"))
               (mapcar (lambda (row) (gethash "a" row)) rows))))
  (ok (equalp '(#("" "")) (%read-rows reader (%lines "," "") :header nil)))
  (ok (equalp '(#("") #("x"))
              (%read-rows reader (%lines "" "x") :header nil :skip-blank-lines nil))))

(deftest-parametrize long-mapped-row
    ((reader) (:document) (:stream) (:element))
  (let ((text (%lines "a" "1,extra" "2")))
    (ok (signals (%read-rows reader text) 'csv-parse-error))
    (let ((rows (handler-bind ((csv-parse-error (lambda (c) (use-value '("fixed") c))))
                  (%read-rows reader text))))
      (ok (equal '("fixed" "2") (mapcar (lambda (row) (gethash "a" row)) rows))))
    (let ((seen nil))
      (let ((rows (handler-bind ((csv-parse-error (lambda (c) (setf seen c) (continue c))))
                    (%read-rows reader "1,extra" :header '(:a)))))
        (ok (and seen (csv-error-message seen)))
        (ok (equal "1" (gethash "a" (first rows)))))))
  (ok (equalp '(#("1" "extra")) (%read-rows reader "1,extra" :header nil))))

(deftest-parametrize duplicate-header
    ((reader) (:document) (:stream) (:element))
  (let ((text (%lines "a,a" "1,2" "3,4")))
    (ok (signals (%read-rows reader text) 'csv-parse-error))
    (let ((rows (handler-bind ((csv-parse-error (lambda (c) (use-value '("a" "b") c))))
                  (%read-rows reader text))))
      (ok (equal "1" (gethash "a" (first rows))))
      (ok (equal "4" (gethash "b" (second rows)))))
    (let ((seen nil))
      (let ((rows (handler-bind ((csv-parse-error (lambda (c) (setf seen c) (continue c))))
                    (%read-rows reader "1,2" :header '(:a "a")))))
        (ok (and seen (csv-error-message seen)))
        (ok (equal "2" (gethash "a" (first rows)))))))
  (let ((row (first (%read-rows reader (%lines "a,A" "1,2")))))
    (ok (equal "1" (gethash "a" row)))
    (ok (equal "2" (gethash "A" row)))))

(deftest event-parser-close-ownership
  ;; Closing a pathname parser before the first pull must release its file.
  (let* ((path (asdf:system-relative-pathname "csv-protocol" "tests/fixtures/nonnumeric.txt"))
         (parser (make-csv-event-parser path)))
    (ok (null (serdes-protocol:close-event-parser parser)))
    (ok (null (serdes-protocol:close-event-parser parser)))
    (ok (handler-case (progn (serdes-protocol:parse-next-event parser) nil)
          (stream-error (c) (not (open-stream-p (stream-error-stream c)))))))
  (with-input-from-string (in "a,b")
    (serdes-protocol:with-event-parser (parser in :format :csv)
      (serdes-protocol:parse-next-event parser))
    (let ((open (open-stream-p in)))
      (ok open))))

(deftest event-parser-field-limit
  (serdes-protocol:with-event-parser (parser (%lines "h" "\"a\"\"b\"") :format :csv
                                                                       :max-string-length 3)
    (ok (equal "a\"b" (gethash "h" (serdes-protocol:parse-next-element parser)))))
  (serdes-protocol:with-event-parser (parser "long,name" :format :csv :max-string-length 3)
    (ok (signals (serdes-protocol:parse-next-event parser) 'csv-parse-error)))
  (with-input-from-string (in (%lines "h" "abcdef"))
    (serdes-protocol:with-event-parser (parser in :format :csv :max-string-length 3)
      (ok (eq :header (serdes-protocol:parse-next-event parser)))
      (ok (signals (serdes-protocol:parse-next-event parser) 'csv-parse-error))
      (let ((next (read-char in nil nil)))
        (ok (eql #\e next)))))
  (ok (signals (%read-rows :element "1234" :header nil :quoting :nonnumeric
                           :max-string-length 3)
               'csv-parse-error)))
