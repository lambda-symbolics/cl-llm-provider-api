(in-package #:cl-llm-provider-api)

(defvar *wire-test-checks* 0
  "The number of wire checks the current run has passed.")

(defun test-assert (value message)
  "Check a portable wire invariant."
  (incf *wire-test-checks*)
  (unless value (error "~A" message)))

(defun test-sse-event-string (event)
  "Encode EVENT as one complete server-sent event."
  (format nil "data: ~A~%~%" (json-encode event)))

(defclass test-character-input-stream (sb-gray:fundamental-character-input-stream)
          ((source :initarg :source :reader test-character-input-stream-source :type
            string :documentation "The deterministic character source.")
           (position :initform 0 :accessor test-character-input-stream-position :type
                     integer :documentation "The next source character offset."))
          (:documentation
           "A test stream implementing character reads but not line reads."))

(defmethod sb-gray:stream-read-char ((stream test-character-input-stream))
  "Read one character from STREAM, returning the Gray-stream EOF marker at its end."
  (let ((position (test-character-input-stream-position stream))
        (source   (test-character-input-stream-source stream)))
    (if (< position (length source))
        (prog1 (char source position)
          (incf (test-character-input-stream-position stream)))
        :eof)))

(defun test-provider-usage-normalization ()
  "Test portable prompt-cache counters across provider usage shapes."
  (labels ((assert-case (usage expected-cached expected-created label)
             "Assert one normalized USAGE case named LABEL."
             (let ((normalized (provider-usage-normalize usage)))
               (test-assert
                (= (json-get normalized "cached_input_tokens") expected-cached)
                (format nil "~A cache reads normalize" label))
               (test-assert
                (= (json-get normalized "cache_creation_input_tokens")
                   expected-created)
                (format nil "~A cache writes normalize" label))
               (test-assert
                (and (= (json-get normalized "input_tokens") 100)
                     (= (json-get normalized "output_tokens") 25)
                     (= (json-get normalized "total_tokens") 125))
                (format nil "~A ordinary usage normalizes" label)))))
    (assert-case
     (json-object "input_tokens" 100 "output_tokens" 25 "input_tokens_details"
      (json-object "cached_tokens" 70 "cache_write_tokens" 20))
     70 20 "Responses")
    (assert-case
     (json-object "prompt_tokens" 100 "completion_tokens" 25 "prompt_tokens_details"
      (json-object "cached_tokens" 60 "cache_write_tokens" 10))
     60 10 "Chat Completions")
    (assert-case
     (json-object "prompt_tokens" 100 "completion_tokens" 25 "prompt_cache_hit_tokens"
      55 "cache_creation_input_tokens" 5)
     55 5 "DeepSeek")
    (assert-case
     (json-object "input_tokens" 100 "output_tokens" 25 "cache_read_input_tokens" 50
      "cache_creation_input_tokens" 30)
     50 30 "Anthropic"))
  (multiple-value-bind (value present-p)
      (gethash "cached_input_tokens"
               (provider-usage-normalize (json-object "input_tokens" 100)))
    (declare (ignore value))
    (test-assert (not present-p) "usage without cache counters stays distinguishable"))
  (test-assert (null (provider-usage-normalize nil)) "absent usage stays absent")
  nil)

(defun test-provider-stream-decoding ()
  "Test semantic stream decoding from a deterministic SSE fixture."
  (let* ((message-item
          (json-object "id" "ephemeral-item-id" "type" "message" "role" "assistant"
           "content" (json-array (json-object "type" "output_text" "text" "hello"))))
         (reasoning-item
          (json-object "id" "ephemeral-reasoning-id" "type" "reasoning" "summary"
           (json-array
            (json-object "type" "summary_text" "text" "I inspected the request.")
            (json-object "type" "summary_text" "text" "I chose a safe response."))
           "content"
           (json-array
            (json-object "type" "reasoning_text" "text" "raw private reasoning"))
           "encrypted_content" "opaque-test-ciphertext"))
         (source
          (concatenate 'string
                       (test-sse-event-string
                        (json-object "type" "response.created" "response"
                         (json-object "id" "response-1")))
                       (test-sse-event-string
                        (json-object "type" "response.reasoning_summary_text.delta"
                         "item_id" "ephemeral-reasoning-id" "output_index" 0
                         "summary_index" 0 "delta" "I inspected "))
                       (test-sse-event-string
                        (json-object "type" "response.reasoning_summary_text.delta"
                         "item_id" "ephemeral-reasoning-id" "output_index" 0
                         "summary_index" 0 "delta" "the request."))
                       (test-sse-event-string
                        (json-object "type" "response.reasoning_summary_text.delta"
                         "item_id" "ephemeral-reasoning-id" "output_index" 0
                         "summary_index" 1 "delta" "I chose a safe response."))
                       (test-sse-event-string
                        (json-object "type" "response.reasoning_text.delta" "delta"
                         "raw private reasoning"))
                       (test-sse-event-string
                        (json-object "type" "response.function_call_arguments.delta"
                         "item_id" "call-progress" "delta" "{\"path\":"))
                       (test-sse-event-string
                        (json-object "type" "response.output_text.delta" "delta"
                         "hello"))
                       (test-sse-event-string
                        (json-object "type" "response.output_item.done" "item"
                         message-item))
                       (test-sse-event-string
                        (json-object "type" "response.output_item.done" "item"
                         reasoning-item))
                       (test-sse-event-string
                        (json-object "type" "response.completed" "response"
                         (json-object "id" "response-1" "end_turn" yason:false "usage"
                          (json-object "input_tokens" 5))))))
         (events nil)
         (result
          (provider-consume-stream (make-instance 'model-provider)
                                   (make-instance 'test-character-input-stream :source
                                                  source)
                                   (lambda (event) (push event events))
                                   :headers '(("x-codex-turn-state" . "turn-state-1")))))
    (test-assert (= (length (provider-result-output-items result)) 2)
     "the stream retains authoritative completed items in wire order")
    (test-assert (string= (provider-result-response-id result) "response-1")
     "the stream retains its response identifier")
    (test-assert (string= (provider-result-turn-state result) "turn-state-1")
     "the stream retains request-local turn state")
    (test-assert (eq (provider-result-turn-completion result) :continue)
     "the stream retains an explicit provider continuation")
    (test-assert (not (gethash "id" (first (provider-result-output-items result))))
     "completed response items discard transient server identifiers")
    (test-assert
     (string=
      (json-get (second (provider-result-output-items result)) "encrypted_content")
      "opaque-test-ciphertext")
     "completed encrypted reasoning remains available for replay")
    (let* ((reasoning-output (second (provider-result-output-items result)))
           (summary          (response-item-reasoning-summary reasoning-output)))
      (test-assert
       (string= summary
                (format nil "I inspected the request.~2%I chose a safe response."))
       "completed reasoning exposes only its dedicated visible summary")
      (test-assert (not (search "raw private reasoning" summary))
       "raw reasoning content is never folded into the summary"))
    (let* ((reasoning-events
            (reverse
             (remove-if-not (lambda (event) (typep event 'reasoning-delta-event))
                            events)))
           (streamed-summary
            (format nil "~{~A~}"
                    (mapcar #'reasoning-delta-event-text reasoning-events))))
      (test-assert (= (length reasoning-events) 3)
       "only summary deltas become visible reasoning events")
      (test-assert
       (string= streamed-summary
                (format nil "I inspected the request.~2%I chose a safe response."))
       "summary part boundaries match the authoritative completed text"))
    (test-assert
     (= (count-if (lambda (event) (typep event 'provider-progress-event)) events) 3)
     "non-presentational stream events still report provider progress")
    (test-assert
     (= (count-if (lambda (event) (typep event 'provider-completed-event)) events) 1)
     "the stream emits one successful completion event"))
  nil)

(defun test-provider-stream-failures ()
  "Test Responses terminal outcomes and failed streams by protocol case."
  (labels ((consume (source)
             "Consume SOURCE and return either its result or typed condition."
             (handler-case
              (provider-consume-stream (make-instance 'model-provider)
                                       (make-instance 'test-character-input-stream
                                                      :source source)
                                       #'identity)
              (provider-error (condition) condition))))
    (dolist
        (case
         `(("normal completion"
            ,(concatenate 'string
                          (test-sse-event-string
                           (json-object "type" "response.completed" "response"
                            (json-object "id" "completed-response")))
                          (format nil "data: [DONE]~%~%"))
            provider-result)
           ("output truncation"
            ,(test-sse-event-string
              (json-object "type" "response.incomplete" "response"
               (json-object "id" "incomplete-response" "incomplete_details"
                (json-object "reason" "max_output_tokens"))))
            provider-incomplete-response)
           ("content-filter truncation"
            ,(test-sse-event-string
              (json-object "type" "response.incomplete" "response"
               (json-object "id" "filtered-response" "incomplete_details"
                (json-object "reason" "content_filter"))))
            provider-incomplete-response)
           ("completion without response"
            ,(test-sse-event-string (json-object "type" "response.completed"))
            provider-protocol-error)
           ("completion with malformed response"
            ,(test-sse-event-string
              (json-object "type" "response.completed" "response" "invalid"))
            provider-protocol-error)
           ("incomplete without response"
            ,(test-sse-event-string (json-object "type" "response.incomplete"))
            provider-protocol-error)
           ("incomplete without reason"
            ,(test-sse-event-string
              (json-object "type" "response.incomplete" "response"
               (json-object "id" "missing-reason-response")))
            provider-protocol-error)
           ("incomplete with unknown reason"
            ,(test-sse-event-string
              (json-object "type" "response.incomplete" "response"
               (json-object "id" "unknown-reason-response" "incomplete_details"
                (json-object "reason" "future_reason"))))
            provider-protocol-error)
           ("[DONE] before terminal" ,(format nil "data: [DONE]~%~%")
            response-stream-error)
           ("clean EOF before terminal"
            ,(test-sse-event-string
              (json-object "type" "response.output_text.delta" "delta" "partial"))
            response-stream-error)
           ("failed response"
            ,(test-sse-event-string
              (json-object "type" "response.failed" "response"
               (json-object "id" "failed-response")))
            provider-error)
           ("malformed event"
            "data: {\"type\":\"response.output_text.delta\",\"delta\":\"partial"
            provider-error)))
      (destructuring-bind
          (name source expected-type)
          case
        (let ((outcome (consume source)))
          (test-assert (typep outcome expected-type)
           (format nil "Responses ~A yields ~A" name expected-type))
          (when (typep outcome 'response-stream-error)
            (test-assert (typep outcome 'provider-retryable-error)
             "unterminated Responses streams remain retryable"))))))
  nil)

(defun test-provider-stream-error-classification ()
  "Test structured SSE failures retain details and only transient codes retry."
  (let* ((source
          (test-sse-event-string
           (json-object "type" "response.failed" "response"
            (json-object "id" "failed-response" "error"
             (json-object "code" "server_error" "message" "Temporary provider failure."
              "request_id" "request-from-event")))))
         (condition
          (handler-case
           (progn
            (provider-consume-stream (make-instance 'model-provider)
                                     (make-instance 'test-character-input-stream
                                                    :source source)
                                     #'identity)
            nil)
           (provider-error (error) error))))
    (test-assert (typep condition 'provider-retryable-error)
     "response.failed server errors are retryable")
    (test-assert (string= (provider-error-code condition) "server_error")
     "response.failed retains its structured error code")
    (test-assert (string= (provider-error-request-id condition) "request-from-event")
     "response.failed retains its structured request identifier")
    (test-assert (string= (provider-error-response-id condition) "failed-response")
     "response.failed keeps its response identifier distinct")
    (test-assert (search "Temporary provider failure." (format nil "~A" condition))
     "response.failed surfaces the provider's explanation"))
  (let* ((source
          (test-sse-event-string
           (json-object "type" "response.completed" "response"
            (json-object "id" "usage-limit-response" "error"
             (json-object "message"
              "You've hit your usage limit. Try again tomorrow.")))))
         (condition
          (handler-case
           (progn
            (provider-consume-stream (make-instance 'model-provider)
                                     (make-instance 'test-character-input-stream
                                                    :source source)
                                     #'identity)
            nil)
           (provider-error (error) error))))
    (test-assert (and condition (not (typep condition 'provider-retryable-error)))
     "response.completed usage-limit failures are terminal")
    (test-assert
     (string= (provider-error-response-id condition) "usage-limit-response")
     "response.completed failures retain their response identifier")
    (test-assert (search "You've hit your usage limit" (format nil "~A" condition))
     "response.completed failures surface the provider's explanation"))
  (let* ((source
          (test-sse-event-string
           (json-object "type" "response.incomplete" "response"
            (json-object "id" "incomplete-response" "incomplete_details"
             (json-object "reason" "max_output_tokens")))))
         (condition
          (handler-case
           (progn
            (provider-consume-stream (make-instance 'model-provider)
                                     (make-instance 'test-character-input-stream
                                                    :source source)
                                     #'identity)
            nil)
           (provider-incomplete-response (error) error))))
    (test-assert
     (and condition (typep condition 'provider-retryable-error)
          (string= (provider-error-code condition) "response_incomplete")
          (string= (provider-incomplete-response-reason condition) "max_output_tokens")
          (string= (provider-error-response-id condition) "incomplete-response")
          (search "max_output_tokens" (format nil "~A" condition)))
     "response.incomplete retains its reason and permits bounded retry"))
  (dolist (code '("server_is_overloaded" "slow_down" "rate_limit_exceeded"))
    (let* ((source
            (test-sse-event-string
             (json-object "type" "response.failed" "response"
              (json-object "id" "overloaded-response" "error"
               (json-object "code" code "message"
                "The service is temporarily overloaded.")))))
           (condition
            (handler-case
             (progn
              (provider-consume-stream (make-instance 'model-provider)
                                       (make-instance 'test-character-input-stream
                                                      :source source)
                                       #'identity)
              nil)
             (provider-error (error) error))))
      (test-assert (typep condition 'provider-retryable-error)
       (format nil "~A response failures are retryable" code))
      (test-assert (string= (provider-error-code condition) code)
       (format nil "~A response failures retain their code" code))
      (when (string= code "rate_limit_exceeded")
        (test-assert (provider-rate-limit-error-p condition)
         "streamed rate-limit failures retain their exhausted-allowance class"))))
  (let* ((source
          (test-sse-event-string
           (json-object "type" "error" "code" "server_error" "message"
            "Please retry the request.")))
         (condition
          (handler-case
           (progn
            (provider-consume-stream (make-instance 'model-provider)
                                     (make-instance 'test-character-input-stream
                                                    :source source)
                                     #'identity
                                     :headers '(("x-request-id" . "request-from-header")))
            nil)
           (provider-error (error) error))))
    (test-assert (typep condition 'provider-retryable-error)
     "top-level server error events are retryable")
    (test-assert (string= (provider-error-request-id condition) "request-from-header")
     "top-level errors fall back to the response request header")
    (test-assert (search "Please retry the request." (format nil "~A" condition))
     "top-level errors surface the provider's explanation"))
  (let* ((source
          (test-sse-event-string
           (json-object "type" "response.failed" "response"
            (json-object "id" "invalid-response" "error"
             (json-object "code" "invalid_prompt" "message"
              "The prompt is invalid.")))))
         (condition
          (handler-case
           (progn
            (provider-consume-stream (make-instance 'model-provider)
                                     (make-instance 'test-character-input-stream
                                                    :source source)
                                     #'identity)
            nil)
           (provider-error (error) error))))
    (test-assert
     (and (typep condition 'provider-error)
          (not (typep condition 'provider-retryable-error)))
     "invalid prompt failures remain terminal")
    (test-assert (string= (provider-error-code condition) "invalid_prompt")
     "terminal failures retain their structured error code"))
  nil)

(defun test-provider-http-error-bodies ()
  "Test that failed requests retain the explanation and the error code from the response body."
  (flet ((validation-error (&rest location)
           "Return an array with one validation error for LOCATION."
           (json-array (json-object "loc" (coerce location 'vector) "msg" "invalid value"))))
    (loop for (body detail code)
            in (list (list (json-object "error" (json-object "message" "nested" "code" "ignored")) "nested" nil)
                     (list (json-object "error" "plain") "plain" nil)
                     (list (json-object "object" "error" "message" "top-level" "code" "3051")
                           "top-level (code 3051)" "3051")
                     (list (json-object "message" "top-level" "code" 3051) "top-level (code 3051)" "3051")
                     (list (json-object "detail" "simple") "simple" nil)
                     (list (json-object "detail" (validation-error "body" "messages" 0))
                           "body.messages.0: invalid value" nil)
                     (list (json-object "object" "error" "code" nil
                                        "message" (json-object "detail" (validation-error "body")))
                           "body: invalid value" nil))
          for condition = (handler-case
                              (provider--signal-http-status-failure
                               (make-instance 'model-provider) 400 :raw-body (json-encode body))
                            (provider-error (condition) condition))
          do (test-assert (equal (provider--error-body-detail (json-encode body)) detail)
                          "the explanation in the error body is retained")
             (test-assert (and (equal (provider-error-code condition) code)
                               (eql (provider-error-status condition) 400))
                          "the condition contains the top-level error code"))
    (loop for (value seconds) in '(("7" 7) ("Fri, 25 Dec 2026 10:00:00 GMT" nil) (nil nil))
          for condition = (handler-case
                              (provider--signal-http-status-failure
                               (make-instance 'model-provider) 429
                               :headers (when value (list (cons "retry-after" value))))
                            (provider-error (condition) condition))
          do (test-assert (eql (provider-error-retry-after condition) seconds)
                          "the condition contains the seconds of the Retry-After header")))
  nil)

(defun test-provider-responses-turn-completion ()
  "Test that only explicit JSON false continues Responses turns over streams and HTTP."
  (dolist (case '((",\"end_turn\":null" :unspecified)
                  (",\"end_turn\":false" :continue)
                  (",\"end_turn\":true" :end)
                  ("" :unspecified)
                  (",\"end_turn\":\"false\"" :unspecified)
                  (",\"end_turn\":0" :unspecified)))
    (destructuring-bind (field expected) case
      (let* ((provider (make-instance 'responses-api-provider))
             (item     (json-decode (format nil "{\"type\":\"message\"~A}" field)))
             (end-turn (multiple-value-list (gethash "end_turn" item)))
             (replay   (provider-wire-input-item provider (provider-normalize-output-item provider item))))
        (test-assert (equal (multiple-value-list (gethash "end_turn" (json-decode (json-encode replay))))
                            end-turn)
                     "Responses normalization and replay preserve null and boolean values")
        (dolist (http-p '(nil t))
          (let* ((events   nil)
                 (source   (format nil "data: {\"type\":\"response.completed\",\"response\":{\"id\":\"response-1\"~A}}~%~%" field))
                 (callback (lambda (event) (push event events)))
                 (result   (if http-p
                               (provider-execute-request
                                provider (json-object)
                                :transport      (lambda (request)
                                                  (declare (ignore request))
                                                  (values (make-string-input-stream source) 200 nil))
                                :event-callback callback)
                               (provider-consume-stream provider (make-string-input-stream source) callback)))
                 (terminal (find-if (lambda (event) (typep event 'provider-completed-event)) events)))
            (test-assert (eq (provider-result-turn-completion result) expected)
                         (format nil "Responses ~A with ~S has turn completion ~S"
                                 (if http-p "HTTP" "stream") field expected))
            (test-assert (and terminal (eq (provider-completed-event-turn-completion terminal) expected))
                         "The terminal event has the same turn completion as the result"))))))
  nil)

(defun run-wire-tests ()
  "Run concrete wire fixtures."
  (let ((*wire-test-checks* 0))
    (run-request-tests)
    (test-wire-json-compatibility)
    (test-provider-usage-normalization)
    (test-provider-stream-decoding)
    (test-provider-responses-turn-completion)
    (test-provider-stream-failures)
    (test-provider-stream-error-classification)
    (test-provider-http-error-bodies)
    (format t "~D wire checks passed.~%" *wire-test-checks*)))

(defun test-wire-json-compatibility ()
  "Exercise wire JSON representations, incremental streams, and error boundaries."
  (let* ((source "{\"f\":false,\"n\":null,\"t\":true,\"a\":[false,null,[],{}]}")
         (value  (json-decode source)))
    (dolist (key '("f" "n"))
      (test-assert (equal '(nil t) (multiple-value-list (json-get-present value key)))
                   "false and null are present Lisp false values")
      (test-assert (null (json-get value key ':missing))
                   "a present null or false is not replaced by the default"))
    (test-assert (equal '(nil nil) (multiple-value-list (json-get-present value "missing")))
                 "missing keys report absence")
    (test-assert (eq ':missing (json-get value "missing" ':missing))
                 "only missing keys use the default")
    (test-assert (eq ':json-false (gethash "f" value)) "false is retained internally")
    (test-assert (eq t (gethash "t" value)) "true is retained")
    (let ((array (gethash "a" value)))
      (test-assert (and (vectorp array) (= 4 (length array))
                        (eq ':json-false (aref array 0)) (null (aref array 1))
                        (vectorp (aref array 2)) (zerop (length (aref array 2))))
                   "nested false, null, and empty arrays are distinct")
      (test-assert (and (hash-table-p (aref array 3))
                        (zerop (hash-table-count (aref array 3))))
                   "empty objects are hash tables"))
    (test-assert (string= source (json-encode value)) "nested JSON round-trips")
    (let ((copy (json-object-copy value)))
      (test-assert (and (not (eq copy value))
                        (eq (gethash "a" value) (gethash "a" copy)))
                   "copy detaches the object, not its children"))
    (with-input-from-string (stream (concatenate 'string source " [null,false]"))
      (test-assert (string= source (json-encode (json-decode stream)))
                   "character streams decode one value")
      (test-assert (equalp #(nil :json-false) (json-decode stream))
                   "the following stream value is unread"))
    (uiop:with-temporary-file (:stream stream :direction ':io)
      (write-string source stream)
      (finish-output stream)
      (file-position stream 0)
      (test-assert (string= source (json-encode (json-decode stream)))
                   "native file streams are accepted")))
  (dolist (marker (list (gensym "FALSE") ':custom-false nil))
    (let* ((*json-decoded-false* marker)
           (value                (json-decode "{\"f\":false}")))
      (test-assert (eq marker (gethash "f" value)) "the rebound marker is decoded")
      (test-assert (equal '(nil t) (multiple-value-list (json-get-present value "f")))
                   "the rebound marker is presented as false")
      (test-assert (null (json-get value "f" ':missing))
                   "the rebound marker does not use the default")
      (test-assert (string= "{\"f\":false}" (json-encode value))
                   "the rebound marker is encoded directly")
      (test-assert (eq ':json-false (json-get (json-object "f" ':json-false) "f"))
                   "a nonselected marker is returned unchanged")
      (with-input-from-string (stream "false")
        (test-assert (eq marker (json-decode stream))
                     "incremental streams honor the rebound marker"))))
  (let ((table (make-hash-table :test #'eq)))
    (setf (gethash ':key table) 42)
    (test-assert (and (json-object-p table) (typep table 'json-object))
                 "the legacy wire predicate and type accept any hash table")
    (test-assert (= 42 (json-get table ':key)) "legacy hash-table access is accepted")
    (test-assert (= 42 (gethash ':key (json-object-copy table)))
                 "legacy hash-table copying is accepted"))
  (let ((yason:*parse-object-as*                ':plist)
        (yason:*parse-object-as-alist*          t)
        (yason:*parse-object-key-fn*            #'string-upcase)
        (yason:*parse-json-arrays-as-vectors*   nil)
        (yason:*parse-json-booleans-as-symbols* nil)
        (yason:*parse-json-null-as-keyword*     t)
        (yason:true                             ':ambient-true)
        (yason:false                            ':ambient-false))
    (dolist (stream-p '(nil t))
      (let ((source "{\"key\":[true,false,null]}"))
        (let ((value (if stream-p
                         (with-input-from-string (stream source) (json-decode stream))
                         (json-decode source))))
          (test-assert (and (hash-table-p value)
                            (equalp #(t :json-false nil) (gethash "key" value)))
                       "ambient Yason policy cannot change wire values")
          (test-assert (string= source (json-encode value))
                       "ambient Yason booleans cannot change wire encoding")))))
  (dolist (source '("{} {}" "{\"secret-payload\":}" "[1,]" "01" ""
                    "{\"duplicate\":1,\"duplicate\":2}"))
    (let ((condition (handler-case (progn (json-decode source) nil)
                       (provider-api-error (condition) condition))))
      (test-assert condition "malformed or trailing string data signals a provider condition")
      (test-assert (not (search "secret-payload" (princ-to-string condition)))
                   "decoder errors do not disclose the source")
      (test-assert (not (json-object-source-p source)) "object framing is exact")))
  (with-input-from-string (stream "{\"secret-payload\":}")
    (let ((condition (handler-case (progn (json-decode stream) nil)
                       (provider-api-error (condition) condition))))
      (test-assert condition "malformed streams signal a provider condition")
      (test-assert (not (search "secret-payload" (princ-to-string condition)))
                   "stream decoder errors do not disclose the source")))
  (dolist (source '("{}" " {\"x\":[]} "))
    (test-assert (json-object-source-p source) "complete object sources are accepted"))
  (dolist (source '("[]" "null" "false"))
    (test-assert (not (json-object-source-p source)) "nonobjects are rejected"))
  (dolist (arguments '(("secret-key") (secret-key 1)))
    (let ((condition (handler-case (progn (apply #'json-object arguments) nil)
                       (provider-api-error (condition) condition))))
      (test-assert condition "invalid object arguments preserve the provider condition")
      (test-assert (not (search "SECRET-KEY" (string-upcase (princ-to-string condition))))
                   "constructor errors do not disclose object keys")))
  (let ((condition (handler-case (progn (json-encode (json-object "private" 'secret-value)) nil)
                     (provider-api-error (condition) condition))))
    (test-assert condition "unrepresentable values signal a provider condition")
    (test-assert (not (search "SECRET-VALUE" (string-upcase (princ-to-string condition))))
                 "encoding errors do not disclose the value")))
