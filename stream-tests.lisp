;;;; stream-tests.lisp -- decompressing streams over a paced source

(defpackage :chipz-stream-tests
  (:use :cl :rove))

(in-package :chipz-stream-tests)

;;; A paced source hands out one compressed chunk at a time, the way a
;;; server flushes one block per event.  Reading past the chunks released
;;; so far signals WOULD-BLOCK instead of waiting, so a test fails the
;;; moment a decoder asks for input the sender has not sent yet.

(define-condition would-block (error) ()
  (:report "read past the chunks the paced source has released"))

(defclass paced-source (trivial-gray-streams:fundamental-binary-input-stream)
  ((chunks :initarg :chunks :accessor chunks)
   (released :initform 1 :accessor released)
   (chunk :initform 0 :accessor chunk)
   (index :initform 0 :accessor index)))

(defmethod stream-element-type ((s paced-source)) '(unsigned-byte 8))

(defun release (source)
  (incf (released source)))

(defun ready-octet-p (s)
  (loop while (and (< (chunk s) (released s))
                   (< (chunk s) (length (chunks s)))
                   (>= (index s) (length (elt (chunks s) (chunk s)))))
        do (incf (chunk s)) (setf (index s) 0))
  (and (< (chunk s) (released s))
       (< (chunk s) (length (chunks s)))))

(defun at-end-p (s)
  (and (not (ready-octet-p s))
       (>= (released s) (length (chunks s)))))

(defmethod trivial-gray-streams:stream-listen ((s paced-source))
  (ready-octet-p s))

(defmethod trivial-gray-streams:stream-read-byte ((s paced-source))
  (cond ((ready-octet-p s)
         (prog1 (aref (elt (chunks s) (chunk s)) (index s))
           (incf (index s))))
        ((at-end-p s) :eof)
        (t (error 'would-block))))

(defmethod trivial-gray-streams:stream-read-sequence
    ((s paced-source) seq start end &key)
  (loop for i from start below (or end (length seq))
        do (let ((b (read-byte s nil :eof)))
             (when (eq b :eof) (return i))
             (setf (elt seq i) b))
        finally (return i)))

(defun octets (list)
  (coerce list '(simple-array (unsigned-byte 8) (*))))

(defun ascii (string)
  (octets (map 'list #'char-code string)))

(defparameter *events*
  (mapcar #'ascii
          (list (format nil "data: {\"n\":1,\"text\":\"hello hello hello\"}~%~%")
                (format nil "data: {\"n\":2,\"text\":\"world world world\"}~%~%")
                (format nil "data: {\"n\":3,\"text\":\"done\"}~%~%"))))

;;; Each event compressed and then sync-flushed (Python zlib, Z_SYNC_FLUSH),
;;; and the finishing chunk last.
(defparameter *flushed*
  (list
   (cons 'chipz:gzip (mapcar #'octets '
     ((31 139 8 0 0 0 0 0 0 19 74 73 44 73 180 82 168 86 202 83 178 50 212 81 42 73 173 40 81 178 82 202 72 205 201 201 87 64 34 149 106 185 184 0 0 0 0 255 255)
      (74 65 168 52 130 171 44 207 47 202 73 81 64 34 65 42 1 0 0 0 255 255)
      (66 82 105 12 87 153 146 159 151 10 146 4 0 0 0 255 255)
      (3 0 253 17 207 191 113 0 0 0))
     ))
   (cons 'chipz:zlib (mapcar #'octets '
     ((120 156 74 73 44 73 180 82 168 86 202 83 178 50 212 81 42 73 173 40 81 178 82 202 72 205 201 201 87 64 34 149 106 185 184 0 0 0 0 255 255)
      (74 65 168 52 130 171 44 207 47 202 73 81 64 34 65 42 1 0 0 0 255 255)
      (66 82 105 12 87 153 146 159 151 10 146 4 0 0 0 255 255)
      (3 0 253 80 35 78))
     ))
   (cons 'chipz:deflate (mapcar #'octets '
     ((74 73 44 73 180 82 168 86 202 83 178 50 212 81 42 73 173 40 81 178 82 202 72 205 201 201 87 64 34 149 106 185 184 0 0 0 0 255 255)
      (74 65 168 52 130 171 44 207 47 202 73 81 64 34 65 42 1 0 0 0 255 255)
      (66 82 105 12 87 153 146 159 151 10 146 4 0 0 0 255 255)
      (3 0))
     ))
   ))

(defun concat (vectors)
  (octets (loop for v in vectors append (coerce v 'list))))

(defun available (stream)
  (let* ((buffer (make-array 4096 :element-type '(unsigned-byte 8)))
         (end (chipz:read-available stream buffer)))
    (subseq buffer 0 end)))

(deftest each-flushed-block-decodes-before-the-next-arrives
  (loop for (format . chunks) in *flushed*
        do (let* ((source (make-instance 'paced-source :chunks chunks))
                  (stream (chipz:make-decompressing-stream format source)))
             (testing (string-downcase (symbol-name format))
               (loop for event in *events*
                     for n from 1
                     do (ok (equalp (available stream) event)
                            (format nil "event ~D before chunk ~D" n (1+ n)))
                        (ok (not (listen stream))
                            "LISTEN is false while the sender pauses")
                        (release source)
                        (when (< n (length *events*))
                          (ok (listen stream) "LISTEN is true once it sent more")))
               (ok (equalp (available stream) #()) "0 octets at the end")
               (ok (not (listen stream)) "LISTEN is false at the end")))))

(deftest read-byte-waits-for-one-octet-only
  (destructuring-bind (format . chunks) (first *flushed*)
    (let* ((source (make-instance 'paced-source :chunks chunks))
           (stream (chipz:make-decompressing-stream format source))
           (first-event (first *events*)))
      (ok (equalp (octets (loop repeat (length first-event)
                                collect (read-byte stream)))
                  first-event))
      (ok (signals (read-byte stream) 'would-block)
          "the next octet needs the next chunk"))))

(deftest read-sequence-still-fills-the-whole-sequence
  (loop for (format . chunks) in *flushed*
        do (let* ((source (make-instance 'paced-source :chunks chunks))
                  (stream (chipz:make-decompressing-stream format source))
                  (all (concat *events*))
                  (buffer (make-array (+ 10 (length all))
                                      :element-type '(unsigned-byte 8))))
             (setf (released source) (length chunks))
             (ok (= (read-sequence buffer stream) (length all)))
             (ok (equalp (subseq buffer 0 (length all)) all)))))

(deftest regular-files-decode-as-before
  (let* ((all (concat *events*))
         (path (merge-pathnames (format nil "chipz-test-~D.gz" (random 1000000))
                                (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (with-open-file (out path :direction :output :if-exists :supersede
                                     :element-type '(unsigned-byte 8))
             (dolist (chunk (cdr (first *flushed*)))
               (write-sequence chunk out)))
           (with-open-file (in path :element-type '(unsigned-byte 8))
             (let ((stream (chipz:make-decompressing-stream 'chipz:gzip in))
                   (buffer (make-array 4096 :element-type '(unsigned-byte 8))))
               (ok (equalp (subseq buffer 0 (read-sequence buffer stream)) all))))
           (with-open-file (in path :element-type '(unsigned-byte 8))
             (let ((stream (chipz:make-decompressing-stream 'chipz:gzip in)))
               (ok (equalp (available stream) all)
                   "a regular file has all of it ready"))))
      (delete-file path))))

;;; A Gray source with no LISTEN method keeps the old READ-SEQUENCE refill.
(defclass quiet-source (trivial-gray-streams:fundamental-binary-input-stream)
  ((octets :initarg :octets :reader octets-of)
   (index :initform 0 :accessor index)))

(defmethod stream-element-type ((s quiet-source)) '(unsigned-byte 8))

(defmethod trivial-gray-streams:stream-read-byte ((s quiet-source))
  (if (< (index s) (length (octets-of s)))
      (prog1 (aref (octets-of s) (index s)) (incf (index s)))
      :eof))

(deftest a-source-without-listen-is-read-in-full
  (let* ((stream (chipz:make-decompressing-stream
                  'chipz:gzip
                  (make-instance 'quiet-source
                                 :octets (concat (cdr (first *flushed*)))))))
    (ok (equalp (available stream) (concat *events*)))))

(deftest raw-deflate-stops-at-the-last-code
  ;; Six nine-bit literals and the seven-bit end code exactly fill eight
  ;; bytes with the block header. Byte nine belongs to the caller.
  (let ((input (octets '(155 48 113 210 228 41 83 1 255)))
        (output (make-array 10 :element-type '(unsigned-byte 8))))
    (loop for split from 0 to 8
          for state = (chipz:make-dstate 'chipz:deflate)
          do (multiple-value-bind (used written)
                 (chipz:decompress output state input :input-end split)
               (multiple-value-bind (more rest)
                   (chipz:decompress output state input :input-start used
                                                        :output-start written)
                 (ok (= 8 (+ used more)))
                 (ok (= 6 (+ written rest)))
                 (ok (equalp (subseq output 0 6) (octets '(144 145 146 147 148 149))))
                 (ok (chipz:finish-dstate state)))))))

;;; Octets after the end of the compressed stream (trailing junk, or a
;;; damaged stream whose final block comes early) must not hang a read.
(deftest data-after-the-end-does-not-hang
  (destructuring-bind (format . chunks) (second *flushed*)
    (let* ((all (concat *events*))
           (junk (concat (append chunks (list (octets '(1 2 3 4 5 6 7 8))))))
           (buffer (make-array (+ 10 (length all)) :element-type '(unsigned-byte 8))))
      (let ((stream (chipz:make-decompressing-stream
                     format (make-instance 'quiet-source :octets junk))))
        (ok (= (read-sequence buffer stream) (length all)) "READ-SEQUENCE stops at the end")
        (ok (equalp (subseq buffer 0 (length all)) all)))
      (let ((stream (chipz:make-decompressing-stream
                     format (make-instance 'quiet-source :octets junk))))
        (ok (equalp (octets (loop for b = (read-byte stream nil :eof)
                                  until (eq b :eof) collect b))
                    all)
            "READ-BYTE reaches :EOF")))))

(deftest damaged-zlib-ends-or-signals
  ;; A PNG IDAT with one flipped byte: chipz reads an early final block.
  (let* ((damaged (octets '(120 156 61 199 33 17 0 32 16 69 193 7 84 56 111 230 52 26 253 53
                            154 16 132 32 9 153 136 5 138 153 53 11 208 96 194 134 3 9 189 219
                            151 223 145 161 138 132 70 97 225 81 61 154 135 60 250 5 220 34 7 115)))
         (stream (chipz:make-decompressing-stream
                  'chipz:zlib (make-instance 'quiet-source :octets damaged)))
         (buffer (make-array 1000 :element-type '(unsigned-byte 8))))
    (ok (handler-case (progn (read-sequence buffer stream) t)
          (chipz:chipz-error () t)))))
