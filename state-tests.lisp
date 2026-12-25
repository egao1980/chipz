;;;; state-tests.lisp -- the inflate state machine between calls

(defpackage :chipz-state-tests
  (:use :cl :rove))

(in-package :chipz-state-tests)

;;; CCL x86-64 crashed or corrupted its heap when another thread ran a GC
;;; while inflate made its ~35 mutually referencing LABELS closures, once
;;; per call (cl-stack-systems#221). Off SBCL and CMUCL the state slot now
;;; names the next step and no step function escapes.

(defun sample-octets (n)
  "N octets of text-like data: compressible, with long and short matches."
  (let ((out (make-array n :element-type '(unsigned-byte 8)))
        (seed 12345))
    (dotimes (i n out)
      (setf seed (mod (+ (* seed 1103515245) 12345) 2147483648))
      (setf (aref out i)
            (if (< (mod seed 7) 5)
                (+ 97 (mod (floor i 13) 26))
                (+ 32 (mod (ash seed -16) 64)))))))

(defun compressed (format octets)
  (ecase format
    (chipz:gzip (salza2:compress-data octets 'salza2:gzip-compressor))
    (chipz:zlib (salza2:compress-data octets 'salza2:zlib-compressor))
    (chipz:deflate (salza2:compress-data octets 'salza2:deflate-compressor))))

(defun inflate-in-chunks (format input size &optional (chunk 517) observe)
  "Decompress INPUT through one dstate, CHUNK input octets per call, into a
   vector of SIZE octets. OBSERVE gets the dstate after each call."
  (let ((state (chipz:make-dstate format))
        (out (make-array size :element-type '(unsigned-byte 8)))
        (in-pos 0)
        (out-pos 0))
    (loop while (< in-pos (length input))
          do (multiple-value-bind (consumed produced)
                 (chipz:decompress out state input
                                   :input-start in-pos
                                   :input-end (min (length input) (+ in-pos chunk))
                                   :output-start out-pos)
               (incf in-pos consumed)
               (incf out-pos produced)
               (when observe (funcall observe state))
               (when (and (zerop consumed) (zerop produced))
                 (return))))
    (chipz:finish-dstate state)
    (subseq out 0 out-pos)))

(deftest inflate-state-between-calls-is-a-step-name
  (let ((data (sample-octets 40000)))
    (dolist (format '(chipz:gzip chipz:zlib chipz:deflate))
      (let ((kinds '()))
        (ok (equalp data (inflate-in-chunks
                          format (compressed format data) (length data) 517
                          (lambda (state)
                            (pushnew (type-of (chipz::dstate-state state)) kinds
                                     :test #'equal))))
            (format nil "~a round trip" format))
        #-(or sbcl cmu)
        (ok (every (lambda (kind) (subtypep kind 'symbol)) kinds)
            (format nil "~a: states ~s are step names" format kinds))
        #+(or sbcl cmu)
        (ok (every (lambda (kind) (subtypep kind 'function)) kinds)
            (format nil "~a: states ~s are step functions" format kinds))))))

(deftest bzip2-state-between-calls-is-a-step-name
  ;; "hello\n" from CPython's bz2, two output octets per call.
  (let* ((input (coerce '(66 90 104 57 49 65 89 38 83 89 193 192 128 226 0 0 1 65 0 0 16 2
                          68 160 0 48 205 0 195 70 41 151 23 114 69 56 80 144 193 192 128 226)
                        '(simple-array (unsigned-byte 8) (*))))
         (state (chipz:make-dstate 'chipz:bzip2))
         (out (make-array 64 :element-type '(unsigned-byte 8)))
         (in 0)
         (o 0)
         (kinds '()))
    (loop repeat 100
          do (multiple-value-bind (consumed produced)
                 (chipz:decompress out state input :input-start in :output-start o
                                                   :output-end (min 64 (+ o 2)))
               (incf in consumed)
               (incf o produced)
               (pushnew (type-of (chipz::dstate-state state)) kinds :test #'equal)
               (when (and (zerop consumed) (zerop produced))
                 (return))))
    (ok (equalp (map 'vector #'char-code (format nil "hello~%")) (subseq out 0 o)))
    #-(or sbcl cmu)
    (ok (every (lambda (kind) (subtypep kind 'symbol)) kinds)
        (format nil "states ~s are step names" kinds))
    #+(or sbcl cmu)
    (ok (every (lambda (kind) (subtypep kind 'function)) kinds)
        (format nil "states ~s are step functions" kinds))))

(defvar *stop* nil)

(defun call-with-consing-thread (thunk)
  "Call THUNK while another thread allocates, so GCs start there."
  (setf *stop* nil)
  (let ((thread #+ccl (ccl:process-run-function
                       "chipz-conser"
                       (lambda () (loop until *stop* do (make-array 200000) (make-list 1000))))
                #+sbcl (sb-thread:make-thread
                        (lambda () (loop until *stop* do (make-array 200000) (make-list 1000)))
                        :name "chipz-conser")
                #-(or ccl sbcl) nil))
    (declare (ignorable thread))
    (unwind-protect (funcall thunk)
      (setf *stop* t)
      #+sbcl (when thread (sb-thread:join-thread thread :default nil)))))

(deftest inflate-survives-a-gc-in-another-thread
  ;; On CCL 1.14 linux x86-64 the old state machine faulted here within a
  ;; few hundred calls; 4000 calls of 517 octets each.
  (let* ((data (sample-octets 200000))
         (input (compressed 'chipz:gzip data))
         (rounds 0))
    (call-with-consing-thread
     (lambda ()
       (loop repeat 8
             do (if (equalp data (inflate-in-chunks 'chipz:gzip input (length data)))
                    (incf rounds)
                    (return)))))
    (ok (= rounds 8) (format nil "~d of 8 rounds decoded" rounds))))
