(in-package #:cl-llm-provider-api/tests)

(defun dexador-tests--tls-condition (&key queue printed-queue verify-error)
  "Construct the TLS library condition saved by cl+ssl on SSL_ERROR_SSL."
  (let ((condition (make-condition 'cl+ssl::ssl-error-ssl
                                   :handle nil :ret 1
                                   :queue queue :printed-queue printed-queue)))
    (setf (cl+ssl::ssl-error-ssl-verify-error condition) verify-error)
    condition))

(defun test-tls-transport-classification ()
  "Classify only unexpected EOF as transient at open and stream-read boundaries."
  (let* ((eof         "00000000:error:0A000126:SSL routines::unexpected eof while reading:ssl/record/example.c:1:")
         (certificate "00000000:error:0A000086:SSL routines::certificate verify failed:ssl/statem/example.c:1:")
         (handshake   "00000000:error:0A000410:SSL routines::sslv3 alert handshake failure:ssl/record/example.c:1:")
         (cases       (list
                       (list '(#x0a000126) nil nil t)
                       (list nil eof nil t)
                       (list nil (format nil "~A~C~%" (string-downcase eof) #\Return) nil t)
                       (list nil (format nil "~A~%~A~%" eof eof) nil t)
                       (list '(#x0a000086) nil nil nil)
                       (list nil certificate nil nil)
                       (list nil handshake nil nil)
                       (list '(#x05800126) nil nil nil)
                       (list nil "00000000:error:05800126:x509 certificate routines::other reason:" nil nil)
                       (list nil "unexpected eof while reading" nil nil)
                       (list nil nil nil nil)
                       (list '(#x0a000126 #x0a000086) eof nil nil)
                       (list nil (format nil "~A~%~A~%" eof certificate) nil nil)
                       (list nil eof "certificate verification failed" nil))))
    (dolist (case cases)
      (destructuring-bind (queue printed verify-error retryable-p) case
        (dolist (terminal-errors-p '(nil t))
          (let* ((raw (dexador-tests--tls-condition
                       :queue queue :printed-queue printed :verify-error verify-error))
                 (failure
                   (handler-case
                       (cl-llm-provider-api::provider--normalize-transport-operation
                        (lambda () (error raw)) :terminal-errors-p terminal-errors-p)
                     (provider-error (condition) condition))))
            (check (eq (typep failure 'provider-transport-error) retryable-p)
                   "TLS queue ~S/~S has incorrect transport classification" queue printed)
            (check (eq (typep failure 'provider-retryable-error) retryable-p)
                   "TLS queue ~S/~S has incorrect retry classification" queue printed)))))))

(defun test-tls-eof-reconnect ()
  "Recover from a saved TLS EOF through the existing streaming retry ladder."
  (dolist (output-p '(nil t))
    (let ((attempts 0)
          (events   nil))
      (check
       (eq :ok
           (call-with-streaming-retries
            (lambda (callback)
              (incf attempts)
              (when output-p
                (funcall callback (make-instance 'assistant-delta-event :text "partial")))
              (cl-llm-provider-api::provider--call-with-transport-normalization
               (lambda ()
                 (if (= attempts 1)
                     (funcall cl-llm-provider-api::*provider-transport-operation-wrapper*
                              (lambda ()
                                (error (dexador-tests--tls-condition
                                        :printed-queue "00000000:error:0A000126:SSL routines::unexpected eof while reading:"))))
                     :ok))))
            (lambda (event) (push event events))
            :sleep-function #'retry-tests--no-sleep))
       "a TLS EOF reconnects before or after streamed output")
      (let ((failures (remove-if-not
                       (lambda (event) (typep event 'provider-attempt-failed-event))
                       events)))
        (check (and (= attempts 2)
                    (= (length failures) 1)
                    (provider-attempt-failed-event-retryable-p (first failures))
                    (eq (provider-attempt-failed-event-output-received-p (first failures)) output-p))
               "the TLS EOF is recorded as one retryable failed attempt")))))

(defun test-dexador-http-failure-credential ()
  "Skip encoded HTTP error bodies while retaining safe Dexador diagnostics."
  (let* ((secret                                                   (format nil "test~Ctoken" #\"))
         (detail                                                   (format nil "Rejected: ~A" secret))
         (json                                                     (cl-llm-provider-api::json-encode
                                                                    (cl-llm-provider-api::json-object "detail" detail)))
         (cl-llm-provider-api::*provider-active-credential-values* (list secret)))
    (dolist (body (list json (subseq json 0 (1- (length json)))))
      (let* ((raw (make-condition 'dexador.error:http-request-too-many-requests
                                  :status 429 :headers '(("x-request-id" . "fixture-id"))
                                  :body body))
             (failure
               (handler-case
                   (cl-llm-provider-api:provider-signal-http-failure
                    (make-instance 'responses-api-provider) raw)
                 (provider-error (condition) condition))))
        (check (and (typep failure 'provider-retryable-error)
                    (= (cl-llm-provider-api:provider-error-status failure) 429)
                    (string= (cl-llm-provider-api:provider-error-request-id failure) "fixture-id"))
               "Dexador failures retain classification, status, and request identifier")
        (check (null (cl-llm-provider-api:provider-error-response failure))
               "Dexador must not attach an encoded snapshot in credential scope")
        (let ((message (cl-llm-provider-api:provider-api-error-message failure)))
          (check (and (not (search secret message))
                      (not (search body message))
                      (eq (not (null (search "Rejected:" message))) (eq body json)))
                 "Dexador retains only recognized, decoded, redacted error detail"))))))

(defun test-dexador-rejected-body-size ()
  "Test that HTTP 413 reports the size of the rejected POST in this request."
  (let ((original (symbol-function 'dexador:request))
        (provider (make-instance 'responses-api-provider))
        (text     "{\"prompt\":\"π\"}"))
    (flet ((execute (transport)
             (handler-case
                 (cl-llm-provider-api:provider-execute-request provider nil :transport transport)
               (provider-error (condition)
                 (cl-llm-provider-api:provider-api-error-message condition)))))
      (unwind-protect
           (progn
             (setf (symbol-function 'dexador:request)
                   (lambda (url &key content &allow-other-keys)
                     (declare (ignore url))
                     (values (make-string-input-stream "") (if (equal content "{}") 400 413) nil)))
             (dolist (body (list text (babel:string-to-octets text :encoding ':utf-8)))
               (let ((message
                       (execute (lambda (request)
                                  (declare (ignore request))
                                  (close (cl-llm-provider-api:provider-post-event-stream "https://example.invalid" "{}"))
                                  (cl-llm-provider-api:provider-post-event-stream "https://example.invalid" body)))))
                 (check (and (search "15 bytes" message) (not (search text message)))
                        "The diagnostic must describe only the second encoded POST."))))
        (setf (symbol-function 'dexador:request) original))
      (check (not (search "15 bytes" (execute (lambda (request)
                                                 (declare (ignore request))
                                                 (values (make-string-input-stream "") 413 nil)))))
             "An unrelated transport must not inherit the previous byte count."))))

(defun run-dexador-tests ()
  "Run Dexador HTTP error and TLS transport checks."
  (test-tls-transport-classification)
  (test-dexador-http-failure-credential)
  (test-dexador-rejected-body-size)
  (test-tls-eof-reconnect))
