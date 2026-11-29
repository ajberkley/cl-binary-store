(in-package :cl-user)

(defpackage :tcp-instruction
  (:use :cl))
(in-package :tcp-instruction)
(defstruct tcp-instruction
  (signal 0 :type (unsigned-byte 8)))

(in-package :cl-binary-store)

(defconstant +start-timing+ 0)
(defconstant +end-timing+ 1)
(defconstant +shutdown+ 2)

(defvar *shutdown* nil)

(defun cbs-server (stream &optional (print #'print) (end-test (lambda () *shutdown*)))
  (let* ((timer-start 0)
         (timer-end 0)
         (codespace (gethash *read-version* *codespaces*)))
    (declare (type fixnum timer-start timer-end))
    (labels ((report-timer (i)
               (format t "~d objects took ~,3f us~%"
                       i (/ (- timer-end timer-start)
                            internal-time-units-per-second 1f-6)))
             (start-timer ()
               (setf timer-start (get-internal-real-time)))
             (end-timer ()
               (setf timer-end (get-internal-real-time)))
             (call-with-read-storage (thunk)
               (with-storage/read (storage :flusher (make-read-into-storage/stream stream)
                                           :stream stream)
                 (funcall thunk storage)))
             (receive-objects (from)
               (loop for i fixnum from 0
                     with eof = nil
                     with obj = nil
                     until (or eof (funcall end-test))
                     do
                        (multiple-value-setq (obj eof)
                            (cl-binary-store::restore-from-read-storage/single-object
                             from codespace))
                        (unless eof
                          (cond
                            ((typep obj 'tcp-instruction::tcp-instruction)
                             (ecase (tcp-instruction::tcp-instruction-signal obj)
                               (0
                                (start-timer))
                               (1
                                (end-timer)
                                (report-timer i))
                               (2
                                (end-timer)
                                (report-timer i)
                                (return-from cbs-server i))))
                            (t
                             (funcall print (format nil "Got object ~A" obj))))))))
      (call-with-read-storage (lambda (storage) (receive-objects storage))))))

(defun cbs-client (stream)
  (let ((cl-binary-store:*track-references* nil))
    ;; reduces overhead significantly, but may not match your needs
    (labels ((send (object)
               (cl-binary-store:store-to-stream stream object)))
      (send (tcp-instruction::make-tcp-instruction :signal +start-timing+))
      (dotimes (i 10000) ;; about 4 us per object round trip.
        (send i))
      (send (tcp-instruction::make-tcp-instruction :signal +shutdown+)))
    (force-output stream)))

(defun start-echo ()
  "This starts up a python process which echoes what it receives back (except for
 tcp-instructions.  We send start-timing and end-timing instructions to it and it
 prints out to stderr the total time taken between start/end.  When it quits, we
 detect the eof and the server quits too."
  (let* ((proc (sb-ext:run-program "/usr/bin/python3" '("-u" "cbs_loopback.py")
                                   :input :stream :output :stream :error :stream
                                   :wait nil))
         (input-to-python (sb-ext:process-input proc))
         (output-from-python (sb-ext:process-output proc))
         (error-from-python (sb-ext:process-error proc))
         (stdout *standard-output*))
    (declare (ignorable stdout))
    (labels ((print-it (obj)
               (declare (ignorable obj))
               ;; (format stdout "CL read: ~A~%" obj)
               ))
      (unless lparallel:*kernel*
        (setf lparallel:*kernel* (lparallel:make-kernel 8)))
      (lparallel:future (cbs-server output-from-python #'print-it)) ;; we receive stuff
      (lparallel:future (cbs-client input-to-python)) ;; client sends some stuff
      ;; Print out anything python had to say
      (let ((eof (cons nil nil)))
        (loop for res = (read-char error-from-python nil eof)
              until (eq res eof)
              do (write-char res *standard-output*))))))

(defun write-test-file ()
  ;; python3 -u cbs_loopback.py < ./test.cbs
  (with-open-file (str "test.cbs" :if-does-not-exist :create :if-exists :supersede
                                  :element-type '(unsigned-byte 8) :direction :output)
    ;; Start timer
    (cl-binary-store:store str (tcp-instruction::make-tcp-instruction :signal +start-timing+))
    ;; End timer
    (dotimes (x 10000) (cl-binary-store:store str x)) ;; about 4 us per instruction for python reading
    (cl-binary-store:store str (tcp-instruction::make-tcp-instruction :signal +end-timing+))
    (cl-binary-store:store str (tcp-instruction::make-tcp-instruction :signal +shutdown+))))

