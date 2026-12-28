(in-package #:cl-llm-provider-api/tests)

;;;; -- Streaming Retry Tests --

(defun retry-tests--stream-failure ()
  "Return a retryable stream failure carrying request identifiers."
  (make-condition 'response-stream-error
                  :message "Injected stream failure."
                  :status nil :code nil :request-id "req-stream"
                  :response-id "resp-stream" :response nil))

(defun retry-tests--no-sleep (delay)
  "Skip a retry wait."
  (declare (ignore delay))
  nil)

(defun test-streaming-retry-budget ()
  "Exercise the tighter budget once output streamed and the full cold ladder."
  (let ((attempts 0)
        (events   nil)
        (outcome  nil))
    (handler-case
        (call-with-streaming-retries
         (lambda (event-callback)
           (incf attempts)
           (funcall event-callback (make-instance 'assistant-delta-event :text "partial"))
           (error (retry-tests--stream-failure)))
         (lambda (event) (push event events))
         :maximum-retries 6 :maximum-streaming-retries 2 :sleep-function #'retry-tests--no-sleep)
      (provider-stream-abandoned (condition)
        (setf outcome condition)))
    (setf events (nreverse events))
    (check (and outcome (= attempts 3)) "the third failure after streamed output abandons the request")
    (check (and (= (provider-stream-abandoned-attempts outcome) 3)
                (string= (provider-error-request-id outcome) "req-stream")
                (string= (provider-error-response-id outcome) "resp-stream")
                (not (typep outcome 'provider-retryable-error)))
           "the abandoned stream keeps the last failure's identifiers and is terminal")
    (let ((failures (remove-if-not (lambda (event) (typep event 'provider-attempt-failed-event))
                                   events)))
      (check (and (equal (mapcar #'provider-attempt-failed-event-attempt failures) '(1 2 3))
                  (every #'provider-attempt-failed-event-output-received-p failures)
                  (every #'provider-attempt-failed-event-retryable-p failures))
             "every streamed attempt reports its failure with output received"))
    (check (= (count-if (lambda (event) (typep event 'provider-retry-event)) events) 4)
           "only the two permitted streaming retries produce reconnect events"))
  (let ((attempts 0)
        (events   nil))
    (check (eq :ok (call-with-streaming-retries
                    (lambda (event-callback)
                      (declare (ignore event-callback))
                      (if (<= (incf attempts) 5)
                          (error (retry-tests--stream-failure))
                          :ok))
                    (lambda (event) (push event events))
                    :maximum-retries 6 :maximum-streaming-retries 2
                    :sleep-function #'retry-tests--no-sleep))
           "failures before any output use the full ladder")
    (check (notany #'provider-attempt-failed-event-output-received-p
                   (remove-if-not (lambda (event) (typep event 'provider-attempt-failed-event))
                                  events))
           "cold failures report no streamed output"))
  (let ((attempts 0))
    (check (eq :ok (call-with-streaming-retries
                    (lambda (event-callback)
                      (incf attempts)
                      (cond ((= attempts 1)
                             (funcall event-callback
                                      (make-instance 'reasoning-delta-event :text "think"))
                             (error (retry-tests--stream-failure)))
                            ((<= attempts 4)
                             (error (retry-tests--stream-failure)))
                            (t
                             :ok)))
                    (lambda (event) (declare (ignore event)) nil)
                    :maximum-retries 6 :maximum-streaming-retries 1
                    :sleep-function #'retry-tests--no-sleep))
           "output on one attempt does not taint later cold attempts"))
  (let ((sleeps   nil)
        (events   nil)
        (attempts 0))
    (handler-case (call-with-streaming-retries
                   (lambda (event-callback)
                     (declare (ignore event-callback))
                     (incf attempts)
                     (error (retry-tests--stream-failure)))
                   (lambda (event) (push event events))
                   :maximum-retries 2 :sleep-function (lambda (delay) (push delay sleeps))
                   :random-state (make-random-state t))
      (response-stream-error ()
        nil))
    (check (and (= attempts 3) (= (length sleeps) 2)
                (every (lambda (delay) (<= 1 delay 60)) sleeps))
           "exhaustion makes every permitted retry with bounded jittered waits"))
  (let ((events nil))
    (check (handler-case
               (call-with-streaming-retries
                (lambda (event-callback)
                  (declare (ignore event-callback))
                  (error 'provider-error :message "terminal" :status 400 :request-id nil
                                         :response nil))
                (lambda (event) (push event events)))
             (provider-error (condition)
               (not (typep condition 'provider-retryable-error))))
           "a terminal failure is not retried")
    (check (and (= (length events) 1)
                (not (provider-attempt-failed-event-retryable-p (first events))))
           "a terminal failure reports one attempt"))
  (let ((state (make-random-state t)))
    (check (every (lambda (retry)
                    (let ((delay (provider-jittered-retry-delay retry :random-state state))
                          (base  (min 50 (ash 1 (min 6 (1- retry))))))
                      (and (<= 1 delay 60)
                           (<= (floor (* 0.8 base)) delay (ceiling (* 1.2 base))))))
                  '(1 2 3 4 5 6 7 8 20))
           "jittered delays stay within twenty percent of the doubling base")))

(defun retry-tests--decoder-attempts (provider events &key (streaming-budget 2))
  "Return how many attempts a request makes when each stream sends EVENTS, then ends early.

STREAMING-BUDGET is the number of retries after the generation started."
  (let ((attempts 0))
    (handler-case
        (call-with-streaming-retries
         (lambda (event-callback)
           (incf attempts)
           (provider-consume-stream
            provider
            (make-string-input-stream
             (with-output-to-string (stream)
               (dolist (event events)
                 (format stream "data: ~A~2%" (json-encode event)))))
            event-callback))
         (lambda (event) (declare (ignore event)) nil)
         :maximum-retries 6 :maximum-streaming-retries streaming-budget
         :sleep-function #'retry-tests--no-sleep)
      (provider-error ()
        nil))
    attempts))

(defun test-generation-progress-retries ()
  "Count streamed tool arguments and thinking as generation for the retry budget."
  (let ((start (cl-llm-provider-api::anthropic-provider-test--message-start)))
    (flet ((block-start (type &rest fields)
             (json-object "type" "content_block_start" "index" 0
                          "content_block" (apply #'json-object "type" type fields)))
           (block-delta (&rest fields)
             (json-object "type" "content_block_delta" "index" 0
                          "delta" (apply #'json-object fields))))
      (dolist (case (list (list (make-instance 'model-provider)
                                (list (json-object "type" "response.created"
                                                   "response" (json-object "id" "r"))
                                      (json-object "type" "response.function_call_arguments.delta"
                                                   "item_id" "c" "delta" "{\"path\":")))
                          (list (make-instance 'anthropic-messages-provider)
                                (list start
                                      (block-start "tool_use" "id" "toolu_1" "name" "sample"
                                                   "input" (json-object))
                                      (block-delta "type" "input_json_delta"
                                                   "partial_json" "{\"path\":")))
                          (list (make-instance 'anthropic-messages-provider)
                                (list start
                                      (block-start "thinking" "thinking" "")
                                      (block-delta "type" "thinking_delta" "thinking" "Considering")))))
        (check (= 3 (retry-tests--decoder-attempts (first case) (second case)))
               "generated tool arguments or thinking cap ~A retries at the generation budget"
               (type-of (first case))))
      (check (= 7 (retry-tests--decoder-attempts
                   (make-instance 'model-provider)
                   (list (json-object "type" "response.created" "response" (json-object "id" "r")))))
             "a stream without generated output keeps the full transient ladder")
      (dolist (delta (list (json-object "content" "partial")
                           (json-object "reasoning_content" "partial")
                           (json-object "content" (vector (json-object "type" "thinking" "thinking"
                                                                       (vector (json-object "type" "text"
                                                                                            "text" "partial")))))
                           (json-object "content" (vector (json-object "type" "thinking" "thinking" #())))))
        (let ((events (list (json-object "choices" (vector (json-object "delta" delta))))))
          (check (and (= 3 (retry-tests--decoder-attempts (make-instance 'chat-completions-provider) events))
                      (= 1 (retry-tests--decoder-attempts (make-instance 'chat-completions-provider) events
                                                          :streaming-budget 0)))
                 "visible text, flat reasoning and native thinking use the generation budget"))))))

(defun test-incomplete-response-retries ()
  "Retry token exhaustion within the generation budget, including hidden output."
  (dolist (reason '("length" "max_output_tokens" "max_tokens" "MAX_TOKENS"))
    (dolist (visible-output-p '(nil t))
      (dolist (budget '(0 2))
        (let ((attempts 0)
              (failures nil)
              (sleeps   nil)
              (outcome  nil))
          (handler-case
              (call-with-streaming-retries
               (lambda (callback)
                 (incf attempts)
                 (when visible-output-p
                   (funcall callback (make-instance 'assistant-delta-event :text "partial")))
                 (cl-llm-provider-api::provider--signal-incomplete-terminal
                  reason nil :request-id "truncated-request" :response-id "truncated-response"))
               (lambda (event)
                 (when (typep event 'provider-attempt-failed-event)
                   (push event failures)))
               :maximum-retries 6 :maximum-streaming-retries budget
               :sleep-function (lambda (delay) (push delay sleeps)))
            (provider-stream-abandoned (condition)
              (setf outcome condition)))
          (check (and outcome (= attempts (1+ budget))
                      (= (length sleeps) budget)
                      (= (provider-stream-abandoned-attempts outcome) attempts))
                 "token exhaustion uses the generation budget even without visible output")
          (check (and (= (length failures) attempts)
                      (every #'provider-attempt-failed-event-retryable-p failures)
                      (every (lambda (event)
                               (eql visible-output-p
                                    (provider-attempt-failed-event-output-received-p event)))
                             failures)
                      (string= (provider-error-request-id outcome) "truncated-request")
                      (string= (provider-error-response-id outcome) "truncated-response"))
                 "attempt events distinguish visible output and preserve terminal identifiers")
          (check (every (lambda (delay) (<= 1 delay 60)) sleeps)
                 "truncation retries use the bounded jittered backoff")))))
  (let ((attempts 0))
    (check (eq :complete
               (call-with-streaming-retries
                (lambda (callback)
                  (declare (ignore callback))
                  (if (= (incf attempts) 1)
                      (cl-llm-provider-api::provider--signal-incomplete-terminal "length" nil)
                      :complete))
                #'identity :sleep-function #'retry-tests--no-sleep))
           "a successful retry completes the request")
    (check (= attempts 2) "successful recovery stops further attempts"))
  (dolist (reason '("content_filter" "safety" "future_reason"))
    (let ((attempts 0)
          (outcome  nil))
      (handler-case
          (call-with-streaming-retries
           (lambda (callback)
             (declare (ignore callback))
             (incf attempts)
             (cl-llm-provider-api::provider--signal-incomplete-terminal reason nil))
           #'identity :sleep-function #'retry-tests--no-sleep)
        (provider-incomplete-response (condition)
          (setf outcome condition)))
      (check (and outcome (= attempts 1)
                  (not (typep outcome 'provider-retryable-error))
                  (string= (provider-incomplete-response-reason outcome) reason))
             "filter and unknown incomplete reasons are terminal"))))

(defun test-failed-attempt-usage ()
  "Test that the event for each failed attempt contains the usage that this attempt reported."
  (let ((attempts 0)
        (failures nil)
        (usage    (json-object "prompt_tokens" 5 "completion_tokens" 7)))
    (flet ((chunk (&rest fields)
             "Return a Chat Completions stream event that contains FIELDS."
             (format nil "data: ~A~2%" (json-encode (apply #'json-object "id" "r" fields)))))
      (handler-case
          (call-with-streaming-retries
           (lambda (event-callback)
             (provider-consume-stream
              (make-instance 'chat-completions-provider)
              (make-string-input-stream
               (concatenate 'string
                            (chunk "choices" (json-array (json-object "delta" (json-object "content" "partial")
                                                                      "finish_reason" "length")))
                            (if (= (incf attempts) 1)
                                (chunk "choices" #() "usage" usage)
                                "")
                            (format nil "data: [DONE]~2%")))
              event-callback))
           (lambda (event)
             (when (typep event 'provider-attempt-failed-event)
               (push event failures)))
           :maximum-streaming-retries 1 :sleep-function #'retry-tests--no-sleep)
        (provider-stream-abandoned () nil))
      (check (equalp (mapcar #'provider-attempt-failed-event-usage (reverse failures)) (list usage nil))
             "usage after the finish reason belongs to the attempt that reported it")
      (let* ((error-choices (json-array (json-object "delta" (json-object) "finish_reason" "error")))
             (early         (chunk "choices" #() "usage" usage))
             (terminal      (chunk "choices" error-choices))
             (same-frame    (chunk "choices" error-choices "usage" usage)))
        (dolist (case (list (list "prior usage" (concatenate 'string early terminal) usage)
                           (list "same-frame usage" same-frame usage)
                           (list "prior and same-frame usage" (concatenate 'string early same-frame) usage)
                           (list "late usage" (concatenate 'string terminal early) nil)
                           (list "late usage after an observed count"
                                 (concatenate 'string early terminal
                                              (chunk "choices" #() "usage" (json-object "total_tokens" 99)))
                                 usage)
                           (list "closure after usage" early usage)
                           (list "closure without usage" "" nil)
                           (list "structured error with usage"
                                 (chunk "error" (json-object "code" "invalid_request_error" "message" "bad")
                                        "usage" usage)
                                 usage)))
          (destructuring-bind (name source expected-usage) case
            (let* ((stream   (make-string-input-stream source))
                   (attempts 0)
                   (cleanups 0)
                   (failures nil)
                   (metadata nil)
                   (position nil)
                   (outcome
                     (handler-case
                         (call-with-streaming-retries
                          (lambda (event-callback)
                            (cl-llm-provider-api:provider-execute-request
                             (make-instance 'chat-completions-provider) nil
                             :transport      (lambda (request)
                                               (declare (ignore request))
                                               (incf attempts)
                                               (values stream 200 nil))
                             :event-callback event-callback
                             :cleanup        (lambda (stream)
                                               (setf position (file-position stream))
                                               (incf cleanups)
                                               (close stream))))
                          (lambda (event)
                            (typecase event
                              (provider-attempt-failed-event
                               (push event failures))
                              (provider-response-metadata-event
                               (setf metadata (provider-response-metadata-event-metadata event)))))
                          :maximum-retries 0 :maximum-streaming-retries 0
                          :sleep-function #'retry-tests--no-sleep)
                       (provider-error (condition) condition))))
              (check (and (typep outcome 'provider-error) (= 1 attempts) (= 1 cleanups)
                          (= 1 (length failures)) (not (open-stream-p stream)))
                     "~A fails once and closes the stream" name)
              (check (and (equalp (provider-attempt-failed-event-usage (first failures)) expected-usage)
                          (equalp (and metadata (provider-response-metadata-usage metadata)) expected-usage))
                     "~A exposes the same observed usage in metadata and the failed attempt" name)
              (when (member name '("late usage" "late usage after an observed count") :test #'string=)
                (check (< position (length source)) "~A does not drain unread usage frames" name)))))))))

(defun test-credential-refresh ()
  "Exercise one forced refresh after a rejection and the exhausted hook."
  (flet ((rejection ()
           (make-condition 'provider-unauthorized :message "rejected" :status 401
                                                  :request-id nil :response nil)))
    (let ((refreshes nil))
      (check (eq :ok (call-with-credential-refresh
                      (lambda (force-refresh-p)
                        (push force-refresh-p refreshes)
                        (if force-refresh-p :ok (error (rejection))))
                      :refreshable-p t))
             "a refreshable rejection retries once with a forced refresh")
      (check (equal refreshes '(t nil)) "the second attempt forces the refresh"))
    (let ((attempts 0))
      (check (eq :host (handler-case
                           (call-with-credential-refresh
                            (lambda (force-refresh-p)
                              (declare (ignore force-refresh-p))
                              (incf attempts)
                              (error (rejection)))
                            :refreshable-p      t
                            :exhausted-function (lambda (condition)
                                                  (declare (ignore condition))
                                                  (error "host authentication failure")))
                         (simple-error () :host)))
             "the exhausted hook signals the host's own condition")
      (check (= attempts 2) "a refreshable request makes exactly two attempts"))
    (let ((attempts 0))
      (check (handler-case
                 (call-with-credential-refresh (lambda (force-refresh-p)
                                                 (declare (ignore force-refresh-p))
                                                 (incf attempts)
                                                 (error (rejection))))
               (provider-unauthorized () t))
             "without refresh the rejection is resignaled")
      (check (= attempts 1) "a non-refreshable request makes one attempt"))))

(defun retry-tests--connected-stream ()
  "Return a loopback character stream and the sockets that hold it open."
  (let ((listener (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (setf (sb-bsd-sockets:sockopt-reuse-address listener) t)
    (sb-bsd-sockets:socket-bind listener (sb-bsd-sockets:make-inet-address "127.0.0.1") 0)
    (sb-bsd-sockets:socket-listen listener 1)
    (multiple-value-bind (address port) (sb-bsd-sockets:socket-name listener)
      (let ((client (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
        (sb-bsd-sockets:socket-connect client address port)
        (values (sb-bsd-sockets:socket-make-stream client :input t :output t
                                                          :element-type 'character)
                (list client (sb-bsd-sockets:socket-accept listener) listener))))))

(defun test-sse-inactivity-deadline ()
  "Exercise the per-line SSE stall deadline."
  (multiple-value-bind (stream sockets) (retry-tests--connected-stream)
    (unwind-protect
         (let ((*sse-inactivity-seconds* 1)
               (started                  (get-universal-time)))
           (check (handler-case (progn (sse-read-line-within-inactivity-deadline stream) nil)
                    (response-stream-error (condition)
                      (search "delivered nothing" (provider-api-error-message condition))))
                  "a stalled stream signals a retryable stream failure")
           (check (< (- (get-universal-time) started) 30) "the stall ends on its own deadline")
           (let ((peer (sb-bsd-sockets:socket-make-stream (second sockets) :input t :output t
                                                                           :element-type 'character)))
             (write-line "data: delivered" peer)
             (finish-output peer)
             (check (string= (sse-read-line-within-inactivity-deadline stream) "data: delivered")
                    "a delivered line is returned within the deadline")))
      (ignore-errors (close stream))
      (dolist (socket sockets)
        (ignore-errors (sb-bsd-sockets:socket-close socket))))))

(defun test-event-stream-post (&key redirect-p)
  "Test that a POST returns the event stream or the first redirect response."
  (let ((listener (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp))
        (received nil))
    (setf (sb-bsd-sockets:sockopt-reuse-address listener) t)
    (sb-bsd-sockets:socket-bind listener (sb-bsd-sockets:make-inet-address "127.0.0.1") 0)
    (sb-bsd-sockets:socket-listen listener 1)
    (let* ((port (nth-value 1 (sb-bsd-sockets:socket-name listener)))
           (server
             (bt:make-thread
              (lambda ()
                (let* ((socket (sb-bsd-sockets:socket-accept listener))
                       (stream (sb-bsd-sockets:socket-make-stream
                                socket :input t :output t :element-type :default
                                        :external-format :latin-1)))
                  (unwind-protect
                       (let ((length 0))
                         (loop for line = (string-right-trim '(#\Return) (read-line stream))
                               until (zerop (length line))
                               do (push line received)
                                  (when (eql 0 (search "content-length:" (string-downcase line)))
                                    (setf length (parse-integer line :start 15))))
                         (let ((body (make-string length)))
                           (read-sequence body stream)
                           (push body received))
                         (dolist (line (append (if redirect-p
                                                   '("HTTP/1.1 302 Found" "Location: /unfollowed")
                                                   '("HTTP/1.1 200 OK"))
                                               '("Content-Type: text/event-stream" "Connection: close" "")))
                           (format stream "~A~C~%" line #\Return))
                         (format stream "data: hello~%~%")
                         (finish-output stream))
                    (ignore-errors (close stream))
                    (ignore-errors (sb-bsd-sockets:socket-close socket)))))
              :name "event stream test server")))
      (unwind-protect
           (multiple-value-bind (body status headers)
               (apply #'provider-post-event-stream (format nil "http://127.0.0.1:~D/stream" port)
                      "{\"stream\":true}"
                      :headers          '(("Accept" . "text/event-stream"))
                      :deadline-seconds 10
                      (when redirect-p (list :max-redirects 0)))
             (unwind-protect
                  (progn
                    (check (= status (if redirect-p 302 200)) "the post returns the response status")
                    (when redirect-p
                      (check (equal (response-header headers "location") "/unfollowed")
                             "the post returns the redirect headers"))
                    (check (and (open-stream-p body) (string= (read-line body) "data: hello"))
                           "the post returns an open stream for the caller"))
               (when (streamp body)
                 (close body))))
        (bt:join-thread server)
        (ignore-errors (sb-bsd-sockets:socket-close listener))))
    (check (and (string= (first received) "{\"stream\":true}")
                (find-if (lambda (line) (eql 0 (search "POST /stream" line))) received)
                (find "Accept: text/event-stream" received :test #'string-equal))
           "the encoded body and headers reach the server")))

(defun run-retry-tests ()
  "Run the streaming retry, credential refresh and inactivity tests."
  (test-streaming-retry-budget)
  (test-generation-progress-retries)
  (test-incomplete-response-retries)
  (test-failed-attempt-usage)
  (test-credential-refresh)
  (test-sse-inactivity-deadline)
  (test-event-stream-post)
  (test-event-stream-post :redirect-p t))
