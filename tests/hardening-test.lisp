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
