(in-package #:cl-llm-provider-api)

(defun provider-signal-http-failure (provider condition)
  "Record CONDITION headers and signal a typed provider or authentication error."
  (let ((status (dexador.error:response-status condition))
        (headers
         (provider--sanitize-wire-value (dexador.error:response-headers condition)))
        (body
          (provider--error-body-text
           (handler-case (dexador.error:response-body condition)
             (error nil nil)))))
    (provider-note-response-headers provider headers)
    (provider--signal-http-status-failure provider status :headers headers :raw-body body)))

(defun provider-post-event-stream
    (url body &key headers keep-alive-p (deadline-seconds 300)
                   (connect-timeout 30) (read-timeout 300) (max-redirects 5))
  "POST the encoded BODY to URL and return the response values from DEXADOR:REQUEST.

Supply BODY as a string or octet vector. The response must begin within
DEADLINE-SECONDS. Close the response stream after use. Set MAX-REDIRECTS to
zero to return the first redirect response without following it. Set
KEEP-ALIVE-P to reuse the connection through the Dexador pool."
  ;; A retry can change the encoded body. Keep only the size of this POST.
  (when *provider-request-body-bytes*
    (setf *provider-request-body-bytes* (provider--encoded-body-bytes body)))
  (provider-call-with-response-deadline
   deadline-seconds
   (lambda ()
     (dexador:request url
                      :method              ':post
                      :headers             headers
                      :content             body
                      :want-stream         t
                      :force-string        t
                      :keep-alive          keep-alive-p
                      :use-connection-pool keep-alive-p
                      :connect-timeout     connect-timeout
                      :read-timeout        read-timeout
                      :max-redirects       max-redirects))))

(defun provider--call-with-transport-normalization
    (attempt-function &key terminal-errors-p)
  "Normalize transport operations during ATTEMPT-FUNCTION, not its callbacks.
Bind the adapter for opening requests and reading stream lines.
If TERMINAL-ERRORS-P is true, use ATTEMPT-FUNCTION to open the transport.
In that case, convert SIMPLE-ERROR conditions to terminal provider errors."
  (if terminal-errors-p
      (provider--normalize-transport-operation attempt-function :terminal-errors-p t)
      (let ((*provider-transport-operation-wrapper*
              #'provider--normalize-transport-operation))
        (funcall attempt-function))))

(defun provider--unexpected-tls-eof-p (condition)
  "Recognize OpenSSL 3+ unexpected EOF without retrying other TLS failures."
  (and (typep condition 'cl+ssl::ssl-error-ssl)
       (null (cl+ssl::ssl-error-ssl-verify-error condition))
       (let ((queue   (cl+ssl::ssl-error-queue condition))
             (printed (cl+ssl::printed-queue condition)))
         (if queue
             (every (lambda (code) (= code #x0a000126)) queue)
             ;; cl+ssl drains the numeric queue while saving ERR_print_errors.
             (and printed
                  (let ((lines (remove "" (uiop:split-string
                                           printed :separator '(#\Newline #\Return))
                                       :test #'string=)))
                    (and lines
                         (every (lambda (line)
                                  (search ":error:0A000126:SSL routines:" line
                                          :test #'char-equal))
                                lines))))))
       t))

(defun provider--normalize-transport-operation (function &key terminal-errors-p)
  "Normalize dependency conditions from one transport FUNCTION."
  (handler-case (funcall function)
    (sb-sys:deadline-timeout (condition)
      (provider--signal-transport-failure
       (provider--transport-failure-message
        "The provider response exceeded its deadline." condition)
       :retryable-p t))
    (cl+ssl::ssl-error-syscall (condition)
      (provider--signal-transport-failure
       (provider--transport-failure-message
        "The provider connection failed before the request completed." condition)
       :retryable-p t))
    (usocket:socket-error (condition)
      (provider--signal-transport-failure
       (provider--transport-failure-message
        "The provider connection failed before the request completed." condition)
       :retryable-p t))
    (sb-bsd-sockets:name-service-error (condition)
      (provider--signal-transport-failure
       (provider--transport-failure-message
        "The provider address could not be resolved." condition)
       :retryable-p t))
    (usocket:ns-error (condition)
      (provider--signal-transport-failure
       (provider--transport-failure-message
        "The provider address could not be resolved." condition)
       :retryable-p t))
    (cl+ssl::cl+ssl-error (condition)
      (let ((unexpected-eof-p (provider--unexpected-tls-eof-p condition)))
        (provider--signal-transport-failure
         (provider--transport-failure-message
          (if unexpected-eof-p
              "The provider closed the TLS connection during the request."
              "The provider TLS connection could not be established.")
          condition)
         :retryable-p unexpected-eof-p)))
    (simple-error (condition)
      (if terminal-errors-p
          (provider--signal-transport-failure
           (provider--transport-failure-message
            "The provider transport failed before a response was received."
            condition)
           :retryable-p nil)
          (error condition)))))

;;;; -- Stream Inactivity Deadline --

(defparameter *sse-inactivity-seconds* 300
  "Seconds one provider stream line may stall before the read fails, or NIL for no bound.

Dexador's :READ-TIMEOUT governs the response header exchange but not the
blocking reads that follow on a TLS stream, so a connection lost mid-stream
otherwise parks the request forever.")

(defun sse-read-line-within-inactivity-deadline (stream)
  "Read one bounded line from an SSE or Ollama NDJSON stream.

Signal a retryable RESPONSE-STREAM-ERROR if the read takes longer than
*SSE-INACTIVITY-SECONDS*. Bind *SSE-READ-LINE-FUNCTION* to this function
to apply a separate deadline to each line."
  (let ((seconds *sse-inactivity-seconds*))
    (if (and seconds (plusp seconds))
        (handler-case
            (provider-call-with-response-deadline
             seconds (lambda () (sse-read-line-characters stream)))
          (sb-sys:deadline-timeout ()
            (error 'response-stream-error
                   :message    (format nil "The provider stream delivered nothing for ~D seconds."
                                       seconds)
                   :status     nil
                   :request-id nil
                   :response   nil)))
        (sse-read-line-characters stream))))


;;;; -- Vertex Streaming --

(defun vertex-open-response-stream (provider request &key credentials)
  "Open a native Vertex stream with request-scoped bearer credentials."
  (provider-post-event-stream
   (vertex-request-url provider (json-get request "model"))
   (json-encode (vertex-request-body provider request))
   :headers (vertex-request-headers provider credentials)))


;;;; -- Hosted Ollama Transport --

(defmethod ollama-http-request (url &key method headers content want-stream)
  "Request native Ollama JSON or NDJSON without redirects or additional deadlines."
  (handler-case
      (dexador:request url :method method :headers headers :content content
                          :want-stream want-stream :force-string t :max-redirects 0)
    (dexador.error:http-request-failed (condition)
      (values (dexador.error:response-body condition)
              (dexador.error:response-status condition)
              (dexador.error:response-headers condition)))))
