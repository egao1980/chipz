;;;; legacy-tests.lisp -- run tests.lisp's suite under ASDF's TEST-OP

(in-package :chipz-stream-tests)

;;; tests.lisp checks whole files, incremental DECOMPRESS calls and the
;;; Gray streams over files compressed by salza2 and the bzip2 program.
;;; Feed it the chipz sources and a block of pseudo-random octets.

(deftest tests-lisp-suite
  (let ((dir (uiop:ensure-directory-pathname
              (merge-pathnames (format nil "chipz-test-files-~D" (random 1000000))
                               (uiop:temporary-directory))))
        (sources (uiop:directory-files (asdf:system-source-directory "chipz") "*.lisp")))
    (ensure-directories-exist dir)
    (unwind-protect
         (progn
           (dolist (source sources)
             (uiop:copy-file source (make-pathname :type "uncompressed"
                                                   :defaults (merge-pathnames
                                                              (file-namestring source)
                                                              dir))))
           (with-open-file (out (merge-pathnames "random.uncompressed" dir)
                                :direction :output :element-type '(unsigned-byte 8))
             (let ((x 1980))
               (dotimes (i 300000)
                 (setf x (mod (+ (* x 1103515245) 12345) 2147483648))
                 (write-byte (if (< (mod (ash x -8) 4) 3) (mod (ash x -12) 16) (ldb (byte 8 16) x))
                             out))))
           (chipz-tests:compress-test-files dir)
           (ok (chipz-tests:run-all-tests dir)))
      (uiop:delete-directory-tree dir :validate t))))
