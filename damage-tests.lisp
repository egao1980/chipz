;;;; damage-tests.lisp -- damaged input signals a DECOMPRESSION-ERROR

(defpackage :chipz-damage-tests
  (:use :cl :rove))

(in-package :chipz-damage-tests)

;;; Streams from CPython's bz2 / gzip / zlib.  Damaged copies must decode
;;; to what CPython decodes them to, or signal a CHIPZ:DECOMPRESSION-ERROR:
;;; never a TYPE-ERROR or a plain SIMPLE-ERROR.

(defun octets (list)
  (coerce list '(simple-array (unsigned-byte 8) (*))))

(defparameter *hello* (octets '(104 101 108 108 111 10)))

(defparameter *hello-bz2*
  (octets '(66 90 104 57 49 65 89 38 83 89 193 192 128 226 0 0 1 65 0 0 16 2
            68 160 0 48 205 0 195 70 41 151 23 114 69 56 80 144 193 192 128 226)))

(defparameter *hello-gzip*
  (octets '(31 139 8 0 0 0 0 0 0 255 203 72 205 201 201 231 2 0
            32 48 58 54 6 0 0 0)))

(defun outcome (format octets)
  "The decoded octets, or the type of the condition DECOMPRESS signals;
   :DECOMPRESSION-ERROR for any CHIPZ:DECOMPRESSION-ERROR."
  (handler-case (chipz:decompress nil format octets)
    (chipz:decompression-error () :decompression-error)
    (error (e) (type-of e))))

(defun damaged (octets index mask)
  (let ((copy (copy-seq octets)))
    (setf (aref copy index) (logxor (aref copy index) mask))
    copy))

(deftest bzip2-damaged-bytes-signal-bzip2-errors
  ;; Every byte after the stream header, XORed with each of four masks.
  (let ((bad '()))
    (loop for index from 4 below (length *hello-bz2*)
          do (dolist (mask '(#x01 #x10 #x5a #xff))
               (let ((got (outcome 'chipz:bzip2 (damaged *hello-bz2* index mask))))
                 (unless (or (eq got :decompression-error) (equalp got *hello*))
                   (push (list index mask got) bad)))))
    (ok (null bad) (format nil "~@[not a DECOMPRESSION-ERROR: ~s~]" bad))))

(deftest bzip2-bad-block-crc-signals-invalid-checksum-error
  (ok (signals (chipz:decompress nil 'chipz:bzip2 (damaged *hello-bz2* 12 #x5a))
               'chipz:invalid-checksum-error)))

(deftest bzip2-randomized-block-decodes
  ;; The randomized bit set: libbzip2 (and CPython) still decode "hello".
  (ok (equalp *hello* (chipz:decompress nil 'chipz:bzip2 (damaged *hello-bz2* 14 #x80)))))

(deftest bzip2-truncated-signals-premature-end
  (dolist (end '(4 10 20 30 41))
    (ok (signals (chipz:decompress nil 'chipz:bzip2 (subseq *hello-bz2* 0 end))
                 'chipz:decompression-error)
        (format nil "truncated to ~d octets" end))))

(deftest gzip-extra-field-is-skipped
  ;; FEXTRA set, XLEN 3, extra field "abc".
  (ok (equalp *hello*
              (chipz:decompress nil 'chipz:gzip
                                (octets '(31 139 8 4 0 0 0 0 0 255 3 0 97 98 99
                                          203 72 205 201 201 231 2 0
                                          32 48 58 54 6 0 0 0))))))

(deftest gzip-bad-method-signals-invalid-gzip-header-error
  (ok (signals (chipz:decompress nil 'chipz:gzip (damaged *hello-gzip* 2 #x0f))
               'chipz:invalid-gzip-header-error)))

(deftest gzip-bad-isize-signals-invalid-checksum-error
  (dolist (index '(22 25))
    (ok (signals (chipz:decompress nil 'chipz:gzip (damaged *hello-gzip* index 1))
                 'chipz:invalid-checksum-error)
        (format nil "ISIZE octet ~d" index))))

(deftest deflate-distance-too-far-back
  ;; A match at the start of the data, before any octet to copy.
  (ok (signals (chipz:decompress nil 'chipz:deflate
                                 (octets '(219 72 205 201 201 231 2 0)))
               'chipz:distance-too-far-back-error)))

(deftest deflate-stored-block-nlen
  ;; NLEN must be LEN's one's complement (zlib: "invalid stored block lengths").
  (ok (equalp *hello* (chipz:decompress nil 'chipz:deflate
                                        (octets '(1 6 0 249 255 104 101 108 108 111 10)))))
  (ok (signals (chipz:decompress nil 'chipz:deflate
                                 (octets '(1 6 0 248 255 104 101 108 108 111 10)))
               'chipz:invalid-stored-block-length-error)))
