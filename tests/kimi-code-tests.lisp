(in-package #:cl-llm-provider-api)

;;;; -- Kimi Code Wire Tests --

(defun kimi-code-test--request ()
  "Test that Kimi thinking is encoded with the supported effort and the message count."
  (let ((provider (make-instance 'kimi-code-messages-provider)))
    (dolist (case '(("k3.1-pro" "low" "low")
                    ("k3.1-pro" "high" "high")
                    ("k3.1-pro" "max" "max")
                    ("k3.1-pro" "on" nil)
                    ("k3.1-pro" "medium" nil)
                    ("k3.1-pro" 7 nil)
                    ("k3.1-pro" nil nil)
                    ("kimi-for-coding-highspeed" "high" nil)))
      (destructuring-bind (model effort expected) case
        (let ((projection (make-instance 'wire-request
                                         :model   model
                                         :items   (list (json-object "type" "message"
                                                                    "role" "user"
                                                                    "content" "hello"))
                                         :suffix  '("volatile suffix")
                                         :options (list :reasoning-effort effort))))
          (multiple-value-bind (request trailing-count)
              (provider-request-object provider projection #())
            (test-assert (and (string= (json-get request "model") model)
                              (= (length (json-get request "messages")) 1)
                              (eql trailing-count 1))
                         "The Kimi request must include the projected message and count the volatile suffix.")
            (let ((thinking (json-get request "thinking")))
              (test-assert (and (equal (json-get thinking "type") "enabled")
                                (not (nth-value 1 (gethash "budget_tokens" thinking))))
                           "Kimi thinking must be enabled without a token budget."))
            (test-assert (if expected
                             (equal (json-get (json-get request "output_config") "effort") expected)
                             (not (nth-value 1 (gethash "output_config" request))))
                         "Kimi requests must include an effort only if it is supported.")))))))

(defun kimi-code-test--routing ()
  "Test that Kimi Code uses regional URLs and the right authentication for each endpoint."
  (dolist (case '((:global "https://api.kimi.ai/coding/v1/messages" "https://api.kimi.ai/coding/v1/models")
                  (:mainland-cn "https://api.kimi.com/coding/v1/messages" "https://api.kimi.com/coding/v1/models")))
    (destructuring-bind (region messages models) case
      (test-assert (and (equal (kimi-code-messages-endpoint region) messages)
                        (equal (kimi-code-models-endpoint region) models))
                   "The Kimi Messages and models URLs must match the selected region.")))
  (let* ((credentials (make-instance 'cl-rfc8628:oauth-credentials :access-token "fake-kimi-token"))
         (headers     (kimi-code-messages-headers credentials (json-object) :user-agent "Test App/1.0"))
         (models      (kimi-code-models-headers credentials :user-agent "Test App/1.0")))
    (test-assert (and (equal (response-header headers "x-api-key") "fake-kimi-token")
                      (equal (response-header headers "anthropic-version") "2023-06-01")
                      (equal (response-header headers "content-type") "application/json")
                      (equal (response-header headers "accept") "text/event-stream")
                      (equal (response-header headers "user-agent") "Test App/1.0")
                      (null (response-header headers "authorization")))
                 "Kimi Messages must use the OAuth token as an API key and send the SSE headers.")
    (test-assert (and (equal (response-header models "authorization") "Bearer fake-kimi-token")
                      (equal (response-header models "accept") "application/json")
                      (equal (response-header models "user-agent") "Test App/1.0")
                      (null (response-header models "x-api-key")))
                 "Kimi model discovery must send a bearer token and request JSON."))
  (dolist (case (list (list (format nil "invalid~%token") "Test App/1.0")
                      (list "fake-kimi-token" (format nil "invalid~%agent"))))
    (destructuring-bind (token user-agent) case
      (let ((credentials (make-instance 'cl-rfc8628:oauth-credentials :access-token token)))
        (dolist (build (list (lambda () (kimi-code-messages-headers credentials (json-object) :user-agent user-agent))
                             (lambda () (kimi-code-models-headers credentials :user-agent user-agent))))
          (test-assert (handler-case (progn (funcall build) nil)
                         (provider-api-error ()
                           t))
                       "Kimi request headers must reject a line break."))))))

(defun kimi-code-test--catalog ()
  "Test that both catalog shapes yield valid model specifications."
  (let ((body "{\"data\":[
    {\"id\":\"current\",\"limit\":{\"context\":200000},
     \"reasoning\":{\"effort\":{\"valid\":[\"high\",false,\"\",\"medium\",\"max\",\"high\"]}},
     \"think_efforts\":{\"valid_efforts\":[\"low\"]}},
    {\"id\":\"legacy\",\"limit\":{\"context\":262144},\"think_efforts\":{\"valid_efforts\":[\"low\",\"high\",\"max\"]}},
    {\"id\":\"fixed\",\"limit\":{\"context\":262144},\"reasoning\":{\"effort\":{\"valid\":[]}},
     \"think_efforts\":{\"valid_efforts\":[\"low\"]}},
    {\"id\":\"unspecified\",\"limit\":{\"context\":262144}},
    {\"id\":\"kimi-for-coding-highspeed\",\"limit\":{\"context\":262144},\"reasoning\":{\"effort\":{\"valid\":[\"high\"]}}},
    {\"id\":\"missing-context\"},{\"id\":\"bad-context\",\"limit\":{\"context\":0}},42]}"))
    (test-assert (equal (kimi-code-decode-models body)
                        '((:name "current" :context-window 200000 :reasoning-efforts ("high" "max"))
                          (:name "legacy" :context-window 262144 :reasoning-efforts ("low" "high" "max"))
                          (:name "fixed" :context-window 262144 :reasoning-efforts ("on"))
                          (:name "unspecified" :context-window 262144 :reasoning-efforts ("on"))
                          (:name "kimi-for-coding-highspeed" :context-window 262144 :reasoning-efforts ("on"))))
                 "Kimi model specs must include the context and prefer the current effort metadata."))
  (test-assert (null (kimi-code-decode-models "{\"data\":[]}"))
               "An empty Kimi catalog must decode as an empty list.")
  (dolist (body '("not JSON" "[]" "{}" "{\"data\":\"not an array\"}"))
    (test-assert (handler-case (progn (kimi-code-decode-models body) nil)
                   (provider-model-list-error ()
                     t))
                 "A malformed Kimi catalog must signal a model list error.")))

(defun kimi-code-test--tool-follow-up ()
  "Test that unsigned Kimi thinking is replayed with the tool call and result."
  (let* ((provider (make-instance 'kimi-code-messages-provider))
         (events   (list (anthropic-provider-test--message-start)
                         (json-object "type" "content_block_start" "index" 0
                                      "content_block" (json-object "type" "thinking" "thinking" "Inspect "))
                         (json-object "type" "content_block_delta" "index" 0
                                      "delta" (json-object "type" "thinking_delta" "thinking" "the file."))
                         (json-object "type" "content_block_stop" "index" 0)
                         (json-object "type" "content_block_start" "index" 1
                                      "content_block" (json-object "type" "tool_use" "id" "tool-1"
                                                                   "name" "read" "input" (json-object "path" "x")))
                         (json-object "type" "content_block_stop" "index" 1)
                         (anthropic-provider-test--message-delta "tool_use")
                         (json-object "type" "message_stop")))
         (result   (anthropic-provider-test--consume provider events))
         (output   (json-object "type" "function_call_output" "call_id" "tool-1" "output" "contents"))
         (items    (append (provider-result-output-items result) (list output)))
         (request  (provider-request-object provider (make-instance 'wire-request :model "k3.1-pro" :items items) #()))
         (messages (json-get request "messages"))
         (content  (json-get (aref messages 0) "content"))
         (thinking (aref content 0))
         (call     (aref content 1))
         (reply    (aref (json-get (aref messages 1) "content") 0)))
    (test-assert (and (eq (provider-result-turn-completion result) ':continue)
                      (first (provider-result-tool-calls result)))
                 "The unsigned thinking stream must yield a tool continuation.")
    (test-assert (and (equal (json-get thinking "type") "thinking")
                      (equal (json-get thinking "thinking") "Inspect the file.")
                      (not (nth-value 1 (gethash "signature" thinking)))
                      (equal (json-get call "type") "tool_use")
                      (equal (json-get call "id") "tool-1")
                      (equal (json-get reply "type") "tool_result")
                      (equal (json-get reply "tool_use_id") "tool-1")
                      (equal (json-get reply "content") "contents"))
                 "Replay must preserve unsigned thinking before the matching tool exchange.")
    (test-assert (typep (anthropic-provider-test--consume-condition
                         (make-instance 'anthropic-messages-provider) events)
                        'provider-protocol-error)
                 "Claude must reject the same unsigned thinking stream.")))

(defun run-kimi-code-tests ()
  "Run the Kimi Code Messages and catalog tests."
  (kimi-code-test--request)
  (kimi-code-test--routing)
  (kimi-code-test--catalog)
  (kimi-code-test--tool-follow-up))
