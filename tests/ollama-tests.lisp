(in-package #:cl-llm-provider-api)

;;;; -- Hosted Ollama Offline Tests --

(defun ollama-test--check (value message)
  "Record one native-provider behavioral assertion."
  (cl-llm-provider-api/tests::check value "~A" message))

(defun ollama-test--failure (function class)
  "Require FUNCTION to signal CLASS and return its condition."
  (handler-case (progn (funcall function) (error "Expected a provider failure."))
    (provider-api-error (condition)
      (ollama-test--check (typep condition class) "Native failure class differs")
      condition)))

(defun ollama-test--stream (&rest events)
  "Return a native character stream with one JSON object per line."
  (make-string-input-stream (format nil "~{~A~%~}" (mapcar #'json-encode events))))

(defun ollama-test--http ()
  "Exercise native endpoints, bearer scope, unknown account data and typed failures."
  (let ((requests nil) (reply "{}") (status 200)
        (response-headers '(("retry-after" . "12") ("x-request-id" . "synthetic-key"))))
    (let ((client
            (make-instance 'ollama-cloud-provider
                           :http-function
                           (lambda (url &key method headers content want-stream)
                             (push (list url method headers content want-stream) requests)
                             (values reply status response-headers)))))
      (setf reply "{\"results\":[{\"title\":\"A\",\"url\":\"https://example.test/\",\"content\":\"B\"}]}")
      (multiple-value-bind (document headers) (ollama-web-search client "question" :api-key "synthetic-key")
        (ollama-test--check (= 1 (length (json-get document "results"))) "Search document lost")
        (ollama-test--check (not (search "synthetic-key" (princ-to-string headers))) "Headers leaked bearer key"))
      (let ((request (first requests)))
        (ollama-test--check (equal (first request) "https://ollama.com/api/web_search") "Wrong search endpoint")
        (ollama-test--check (eq (second request) ':post) "Wrong search method")
        (ollama-test--check (equal (rest (assoc "Authorization" (third request) :test #'equal))
                                  "Bearer synthetic-key") "Bearer header missing")
        (ollama-test--check (= 3 (json-get (json-decode (fourth request)) "max_results")) "Wrong search default"))
      (let ((before (length requests)))
        (dolist (count '(0 11 "3"))
          (ollama-test--failure (lambda () (ollama-web-search client "q" :api-key "synthetic-key" :max-results count))
                               'configuration-error))
        (ollama-test--failure (lambda () (ollama-account-usage client :api-key "synthetic-key" :range "1d")) 'configuration-error)
        (ollama-test--check (= before (length requests)) "Invalid options spent requests"))
      (setf reply "{\"title\":\"page\",\"content\":\"body\",\"links\":null}")
      (ollama-test--check (null (json-get (ollama-web-fetch client "https://example.test/" :api-key "synthetic-key") "links"))
                          "Explicit null links were rejected")
      (setf reply "{\"title\":\"page\",\"content\":\"body\"}")
      (ollama-test--failure (lambda () (ollama-web-fetch client "https://example.test/" :api-key "synthetic-key")) 'provider-protocol-error)
      (dolist (body '("[]" "{" "{\"results\":null}" "{\"results\":[{}]}" "{\"error\":\"synthetic-key\"}"))
        (setf reply body)
        (let ((condition (ollama-test--failure (lambda () (ollama-web-search client "q" :api-key "synthetic-key")) 'provider-error)))
          (ollama-test--check (not (search "synthetic-key" (princ-to-string condition))) "Malformed response leaked key")))
      (setf reply "{\"range\":\"7d\",\"totals\":{\"request_count\":2},\"buckets\":[]}")
      (let ((document (ollama-account-usage client :api-key "synthetic-key" :scope "team" :group-by "model")))
        (ollama-test--check (not (nth-value 1 (gethash "input_tokens" (json-get document "totals")))) "Unknown tokens filled")
        (ollama-test--check (equal (first (first requests)) "https://ollama.com/api/usage?range=7d&scope=team&group_by=model")
                            "Usage query differs"))
      (setf reply "{\"included\":{\"session\":{\"remaining_percent\":75}},\"purchased\":{\"balance_usd\":25}}")
      (let ((document (ollama-account-balance client :api-key "synthetic-key")))
        (ollama-test--check (= 75 (json-get (json-get (json-get document "included") "session") "remaining_percent"))
                            "Legacy percentages changed")
        (ollama-test--check (equal (first (first requests)) "https://ollama.com/api/balance") "Balance gained query parameters"))
      (setf status 413 reply "{}")
      (let* ((failure (ollama-test--failure
                       (lambda () (ollama-web-search client "π" :api-key "synthetic-key"))
                       'provider-error))
             (content (fourth (first requests)))
             (bytes   (length (babel:string-to-octets content :encoding ':utf-8))))
        (ollama-test--check (and (= 413 (provider-error-status failure))
                                 (search (format nil "~D bytes" bytes) (provider-api-error-message failure)))
                            "HTTP 413 lacks the UTF-8 byte count of the submitted request"))
      (dolist (code '(401 402 403 404 429 503))
        (setf status code reply "{\"error\":\"echo synthetic-key\"}")
        (let ((condition (ollama-test--failure (lambda () (ollama-account-balance client :api-key "synthetic-key"))
                                              (case code (401
                                                          'provider-unauthorized)
                                                         ((429 503)
                                                          'provider-retryable-error)
                                                         (t
                                                          'provider-error)))))
          (ollama-test--check (= code (provider-error-status condition)) "HTTP status lost")
          (ollama-test--check (not (search "synthetic-key" (princ-to-string condition))) "HTTP error leaked key")
          (ollama-test--check (null (provider-error-response condition)) "HTTP error retained credential response")
          (ollama-test--check (not (search "synthetic-key" (or (provider-error-request-id condition) ""))) "Request ID leaked key")
          (unless (= code 401)
            (ollama-test--check (= 12 (provider-error-retry-after condition)) "Retry-After lost"))))
      (setf status 200 reply "{\"models\":[]}")
      (ollama-list-models client)
      (ollama-test--check (null (assoc "Authorization" (third (first requests)) :test #'equal)) "Public catalog required a key")
      (setf reply "{\"capabilities\":[\"thinking\"]}")
      (ollama-show-model client "model" :api-key "synthetic-key")
      (ollama-test--check (equal (first (first requests)) "https://ollama.com/api/show") "Wrong show endpoint")
      (ollama-test--check (equal (json-get (json-decode (fourth (first requests))) "model") "model") "Wrong show model"))))

(defun ollama-test--metadata ()
  "Exercise explicit thinking values, unknown metadata and portable registry cache."
  (let* ((body     (json-decode "{\"capabilities\":[\"thinking\",\"tools\"],\"thinking\":{\"values\":[true,false,\"on\",\"default\",\"maximal\"]},\"model_info\":{\"general.architecture\":\"test\",\"test.context_length\":12345}}"))
         (spec     (ollama-model-spec "model" body))
         (registry (provider-registry-create))
         (model    (provider-model-create registry spec)))
    (ollama-test--check (= 12345 (provider-model-context-window model)) "Native model context lost")
    (ollama-test--check (equal '("thinking" "tools") (provider-model-capabilities model)) "Capabilities lost")
    (ollama-test--check (equal '(("on" . :on) ("off" . :off) ("on (string)" . "on")
                                 ("default (string)" . "default") ("maximal" . "maximal"))
                              (provider-model-thinking-values model)) "Thinking control identity changed")
    (let* ((cache    (registry--model-cache-form model))
           (restored (provider-model-create registry (read-from-string (prin1-to-string cache)))))
      (ollama-test--check (equal (provider-model-thinking-values model) (provider-model-thinking-values restored)) "Cache lost thinking types")
      (ollama-test--check (equal (provider-model-capabilities model) (provider-model-capabilities restored)) "Cache lost capabilities"))
    (ollama-test--check (null (getf (ollama-decode-model-detail "{\"capabilities\":[\"thinking\"]}") :thinking-values))
                        "Thinking capability invented controls")
    (ollama-test--check (null (getf (first (ollama-decode-models "{\"models\":[{\"name\":\"model\"}]}")) :context-window))
                        "Catalog invented a context window")))

(defun ollama-test--chat ()
  "Exercise native reasoning/content/tool replay, multi-round calls, usage and stream failures."
  (let* ((client    (make-instance 'ollama-cloud-provider))
         (wire-name "lookup")
         (call      (json-object "function" (json-object "name" wire-name "arguments" (json-object "q" "one"))))
         (events    nil)
         (result
           (provider-consume-stream
            client
            (ollama-test--stream
             (json-object "model" "model" "message" (json-object "role" "assistant" "thinking" "plan") "done" *json-decoded-false*)
             (json-object "message" (json-object "role" "assistant" "content" "checking" "tool_calls" (vector call call)) "done" *json-decoded-false*)
             (json-object "done" t "done_reason" "stop" "prompt_eval_count" 0 "eval_count" 7))
            (lambda (event) (push event events)))))
    (ollama-test--check (= 2 (length (provider-result-tool-calls result))) "Parallel equal calls collapsed")
    (ollama-test--check (eq ':continue (provider-result-turn-completion result)) "Tool call ended turn")
    (ollama-test--check (= 0 (json-get (provider-result-usage result) "input_tokens")) "Reported zero lost")
    (ollama-test--check (= 7 (json-get (provider-result-usage result) "total_tokens")) "Native usage normalization differs")
    (let* ((items    (provider-result-output-items result))
           (replies  (loop for item in (provider-result-tool-calls result)
                           collect (json-object "type" "function_call_output" "call_id" (json-get item "call_id") "output" "answer")))
           (history  (append items replies items replies))
           (request  (provider-request-object client (make-instance 'wire-request :model "model" :items history :options '(:think :json-false)) #()))
           (messages (json-get request "messages")))
      (ollama-test--check (= 6 (length messages)) "Multi-round messages/replies lost")
      (ollama-test--check (equal "plan" (json-get (aref messages 0) "thinking")) "Thinking replay lost")
      (ollama-test--check (equal "checking" (json-get (aref messages 0) "content")) "Content replay lost")
      (ollama-test--check (= 2 (length (json-get (aref messages 0) "tool_calls"))) "Parallel calls lost on replay")
      (ollama-test--check (hash-table-p (json-get (json-get (aref (json-get (aref messages 0) "tool_calls") 0) "function") "arguments"))
                          "Replay arguments are not objects")
      (loop for index in '(1 2 4 5)
            do (ollama-test--check (equal wire-name (json-get (aref messages index) "tool_name")) "Tool reply lost tool_name"))
      (ollama-test--check (search "\"think\":false" (json-encode request)) "Explicit false think became null"))
    (dolist (source (list "" "{}" "{\"message\":{\"role\":\"assistant\",\"content\":\"x\"},\"done\":false}"
                          "{\"done\":true"
                          "{\"message\":{\"role\":\"assistant\",\"tool_calls\":[{\"function\":{\"name\":\"bad\",\"arguments\":\"{}\"}}]},\"done\":false}"))
      (let ((completed nil))
        (ollama-test--failure (lambda () (provider-consume-stream client (make-string-input-stream source)
                                                               (lambda (event) (when (typep event 'provider-completed-event) (setf completed t)))))
                             'provider-error)
        (ollama-test--check (not completed) "Partial/malformed stream completed")))
    (let ((completed nil))
      (ollama-test--failure
       (lambda ()
         (provider-execute-request client (json-object) :secrets '("synthetic-key")
                                   :transport                    (lambda (request)
                                                                   (declare (ignore request))
                                                                   (values (ollama-test--stream
                                                                            (json-object "message" (json-object "role" "assistant" "content" "x") "done" *json-decoded-false*)
                                                                            (json-object "error" "synthetic-key")) 200 nil))
                                   :event-callback               (lambda (event)
                                                                   (when (typep event 'provider-completed-event) (setf completed t)))))
       'provider-error)
      (ollama-test--check (not completed) "Midstream error completed"))
    (ollama-test--failure
     (lambda () (provider-request-object client (make-instance 'wire-request :model "model" :options '(:format "json")) #()))
     'configuration-error)))

(defun ollama-test--terminal-reasons ()
  "Test that native terminal events preserve optional and opaque finish reasons."
  (let ((client (make-instance 'ollama-cloud-provider)))
    (dolist (case '(("{\"done\":true}" nil :unspecified)
                    ("{\"done\":true,\"done_reason\":\"alien\"}" "alien" :unspecified)
                    ("{\"done\":true,\"done_reason\":\"stop\"}" "stop" :end)
                    ("{\"done\":true,\"done_reason\":\"tool_calls\"}" "tool_calls" :unspecified)))
      (destructuring-bind (source reason turn) case
        (let* ((events nil)
               (result (provider-consume-stream client (make-string-input-stream source)
                                                (lambda (event) (push event events)))))
          (ollama-test--check (find-if (lambda (event) (typep event 'provider-completed-event)) events)
                              "A terminal event did not complete")
          (ollama-test--check (equal reason (provider-response-metadata-finish-reason
                                             (provider-result-metadata result)))
                              "The optional finish reason changed")
          (ollama-test--check (eq turn (provider-result-turn-completion result))
                              "The native turn completion differs"))))
    (dolist (case '(("{\"done\":true,\"done_reason\":\"length\"}" provider-truncated-response)
                    ("{\"done\":true,\"done_reason\":null}" provider-protocol-error)
                    ("{\"done\":true,\"done_reason\":42}" provider-protocol-error)
                    ("{\"done\":true,\"done_reason\":true}" provider-protocol-error)))
      (destructuring-bind (source class) case
        (let ((completed nil))
          (let ((condition
                  (ollama-test--failure
                   (lambda ()
                     (provider-consume-stream client (make-string-input-stream source)
                                              (lambda (event)
                                                (when (typep event 'provider-completed-event)
                                                  (setf completed t)))))
                   class)))
            (when (typep condition 'provider-truncated-response)
              (ollama-test--check (equal "length" (provider-incomplete-response-reason condition))
                                  "The truncation reason was lost")))
          (ollama-test--check (not completed) "An incomplete or malformed stream completed"))))))

(defun ollama-test--without-callback ()
  "Test that native results include text, thinking, tools and completion without a callback."
  (let* ((client    (make-instance 'ollama-cloud-provider))
         (wire-name "lookup")
         (call      (json-object "function" (json-object "name" wire-name "arguments" (json-object "q" "one"))))
         (result
           (provider-execute-request
            client (json-object)
            :transport (lambda (request)
                         (declare (ignore request))
                         (values (ollama-test--stream
                                  (json-object "model" "model" "message"
                                               (json-object "role" "assistant" "thinking" "plan"
                                                            "content" "checking" "tool_calls" (vector call))
                                               "done" *json-decoded-false*)
                                  (json-object "done" t "done_reason" "stop" "eval_count" 7))
                                 200 nil)))))
    (let ((items (provider-result-output-items result))
          (tools (provider-result-tool-calls result)))
      (ollama-test--check (= 3 (length items)) "Output items were lost without a callback")
      (ollama-test--check (equal "plan" (json-get (first items) "content")) "Thinking was lost without a callback")
      (ollama-test--check (equal "checking" (json-get (aref (json-get (second items) "content") 0) "text"))
                          "Text was lost without a callback")
      (ollama-test--check (= 1 (length tools)) "Tool call was lost without a callback")
      (ollama-test--check (equal "lookup" (json-get (first tools) "name")) "Tool name was lost without a callback")
      (ollama-test--check (eq ':continue (provider-result-turn-completion result)) "Tool call did not continue the turn")
      (ollama-test--check (= 7 (json-get (provider-result-usage result) "output_tokens")) "Usage was lost without a callback")
      (ollama-test--check (equal "stop" (provider-response-metadata-finish-reason (provider-result-metadata result)))
                          "Finish metadata was lost without a callback"))
    (let ((result (provider-consume-stream client (ollama-test--stream (json-object "done" t "done_reason" "stop")) nil)))
      (ollama-test--check (eq ':end (provider-result-turn-completion result)) "Completion was lost without a callback"))))

(defun ollama-test--transport-failures ()
  "Verify transport exceptions cannot retain keys and cleanup covers failed HTTP streams."
  (dolist (typed-p '(nil t))
    (let* ((client    (make-instance 'ollama-cloud-provider
                                     :http-function (lambda (&rest arguments)
                                                      (declare (ignore arguments))
                                                      (if typed-p
                                                          (error 'provider-retryable-error :message "synthetic-key"
                                                                 :status 503 :request-id "synthetic-key"
                                                                 :response "synthetic-key" :retry-after 2)
                                                          (error "synthetic-key")))))
           (condition (ollama-test--failure (lambda () (ollama-account-balance client :api-key "synthetic-key"))
                                           'provider-error)))
      (ollama-test--check (not (search "synthetic-key" (princ-to-string condition))) "Transport error leaked key")
      (ollama-test--check (null (provider-error-response condition)) "Transport error retained raw response")
      (when typed-p
        (ollama-test--check (typep condition 'provider-retryable-error) "Transport retry class lost")
        (ollama-test--check (= 503 (provider-error-status condition)) "Transport status lost"))))
  (let* ((stream (make-string-input-stream "error"))
         (client (make-instance 'ollama-cloud-provider
                                :http-function (lambda (&rest arguments)
                                                 (declare (ignore arguments))
                                                 (values stream 403 nil)))))
    (ollama-test--failure (lambda () (ollama-open-response-stream client (json-object) :api-key "synthetic-key")) 'provider-error)
    (ollama-test--check (not (open-stream-p stream)) "Failed HTTP stream was not closed")))

(defun ollama-test--indexed-calls ()
  "Require case-sensitive JSON identity when an indexed call is repeated."
  (let ((client (make-instance 'ollama-cloud-provider)))
    (flet ((event (argument)
             (json-object "done" *json-decoded-false* "message"
                          (json-object "role" "assistant" "tool_calls"
                                       (vector (json-object "function"
                                                            (json-object "index" 0 "name" "tool" "arguments"
                                                                         (json-object "q" argument))))))))
      (let ((result (provider-consume-stream client
                                            (ollama-test--stream (event "a") (event "a")
                                                                 (json-object "done" t "done_reason" "stop"))
                                            (constantly nil))))
        (ollama-test--check (= 1 (length (provider-result-tool-calls result))) "Identical indexed call repeated"))
      (ollama-test--failure (lambda ()
                             (provider-consume-stream client
                                                      (ollama-test--stream (event "a") (event "A")
                                                                           (json-object "done" t "done_reason" "stop"))
                                                      (constantly nil)))
                           'provider-protocol-error))))

(defun run-ollama-tests ()
  "Run only native hosted Ollama offline boundary tests."
  (ollama-test--http)
  (ollama-test--transport-failures)
  (ollama-test--metadata)
  (ollama-test--chat)
  (ollama-test--terminal-reasons)
  (ollama-test--without-callback)
  (ollama-test--indexed-calls)
  t)
