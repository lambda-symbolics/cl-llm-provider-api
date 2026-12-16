(in-package #:cl-llm-provider-api)

(defun test-request-callback-condition-identity ()
  "Keep callback conditions out of the transport retry classifier."
  (dolist (phase '(:delta :terminal :completion))
    (dolist (class '(usocket:socket-error usocket:ns-try-again-error
                     sb-sys:deadline-timeout simple-error))
      (let* ((failure      (make-condition class))
             (attempts     0)
             (cleanups     0)
             (completions  0)
             (retry-events nil)
             (result
               (handler-case
                   (call-with-bounded-retries
                    (lambda ()
                      (incf attempts)
                      (provider--call-with-transport-normalization
                       (lambda ()
                         (provider-execute-request
                          (make-instance 'responses-api-provider) nil
                          :transport
                          (lambda (request)
                            (declare (ignore request))
                            (values
                             (make-string-input-stream
                              (concatenate
                               'string
                               (test-sse-event-string
                                (json-object "type" "response.output_text.delta"
                                             "delta" "hello"))
                               (test-sse-event-string
                                (json-object "type" "response.completed"
                                             "response" (json-object "id" "done")))))
                             200 nil))
                          :event-callback
                          (lambda (event)
                            (when (or (and (eq phase ':delta)
                                           (typep event 'assistant-delta-event))
                                      (and (eq phase ':terminal)
                                           (typep event 'provider-completed-event)))
                              (error failure)))
                          :cleanup
                          (lambda (stream)
                            (incf cleanups)
                            (provider--close-response-stream stream))
                          :completion
                          (lambda ()
                            (incf completions)
                            (when (eq phase ':completion) (error failure)))))))
                    (lambda (event) (push event retry-events))
                    :maximum-retries 1 :delay-function (constantly 0)
                    :sleep-function (constantly nil))
                 (condition (condition) condition))))
        (test-assert (eq result failure) "callback failures preserve condition identity")
        (test-assert (and (= attempts 1) (= cleanups 1) (null retry-events))
                     "callback failures do not retry the completed request")
        (test-assert (= completions (if (eq phase ':completion) 1 0))
                     "completion is only called after successful consumption")))))

(defun test-request-transport-conditions ()
  "Normalize opening and line-read failures at their transport boundaries."
  (dolist (phase '(:open :read))
    (dolist (case '((usocket:socket-error t)
                    (usocket:ns-try-again-error t)
                    (sb-sys:deadline-timeout t)
                    (cl+ssl::cl+ssl-error nil)))
      (destructuring-bind (class retryable-p) case
        (let* ((failure (make-condition class))
               (stream  (make-string-input-stream ""))
               (*sse-read-line-function*
                 (lambda (stream) (declare (ignore stream)) (error failure)))
               (result
                 (handler-case
                     (provider--call-with-transport-normalization
                      (lambda ()
                        (provider-execute-request
                         (make-instance 'responses-api-provider) nil
                         :transport      (lambda (request)
                                           (declare (ignore request))
                                           (when (eq phase ':open) (error failure))
                                           (values stream 200 nil))
                         :event-callback #'identity)))
                   (condition (condition) condition))))
          (unwind-protect
               (progn
                 (test-assert (and (typep result 'provider-error)
                                   (eq (not (null (typep result 'provider-retryable-error)))
                                       retryable-p))
                              "transport operations retain their failure classification")
                 (test-assert (eq (open-stream-p stream) (eq phase ':open))
                              "acquired streams are closed after read failures"))
            (provider--close-response-stream stream)))))))

(defun test-request-cleanup-failure-precedence ()
  "Preserve request results and nonlocal exits when best-effort cleanup fails."
  (dolist (phase '(:callback-error :cancel :http-error :interrupted :complete))
    (dolist (class '(simple-error usocket:socket-error sb-sys:deadline-timeout))
      (let* ((failure             (make-condition 'simple-error :format-control "callback failed"))
             (cleanup-failure     (make-condition class))
             (cancellation-marker (list :cancelled))
             (stream
               (make-string-input-stream
                (if (member phase '(:http-error :interrupted))
                    ""
                    (test-sse-event-string
                     (json-object "type" "response.completed"
                                  "response" (json-object "id" "done"))))))
             (cleanups            0)
             (completions         0)
             (result
               (handler-case
                   (multiple-value-list
                    (catch 'request-cancel
                      (provider-execute-request
                       (make-instance 'responses-api-provider) nil
                       :transport  (lambda (request)
                                     (declare (ignore request))
                                     (values stream (if (eq phase ':http-error) 429 200)
                                             nil))
                       :event-callback
                       (lambda (event)
                         (declare (ignore event))
                         (case phase
                           (:callback-error
                            (error failure))
                           (:cancel
                            (throw 'request-cancel
                              (values :cancelled cancellation-marker)))))
                       :cleanup    (lambda (stream)
                                     (incf cleanups)
                                     (close stream)
                                     (error cleanup-failure))
                       :completion (lambda () (incf completions)))))
                 (condition (condition) condition))))
        (test-assert (case phase
                       (:callback-error
                        (eq result failure))
                       (:cancel
                        (equal result (list :cancelled cancellation-marker)))
                       (:http-error
                        (and (typep result 'provider-retryable-error)
                             (= (provider-error-status result) 429)))
                       (:interrupted
                        (typep result 'response-stream-error))
                       (:complete
                        (and (listp result)
                             (typep (first result) 'provider-result)
                             (string= (provider-result-response-id (first result))
                                      "done"))))
                     "cleanup failures preserve the original outcome")
        (test-assert (and (= cleanups 1) (not (open-stream-p stream)))
                     "cleanup runs once on every acquired stream")
        (test-assert (= completions (if (eq phase ':complete) 1 0))
                     "cleanup errors do not change successful completion ownership")))))

(defun test-request-tool-choice ()
  "Keep tool definitions when a request disables or forces calls, on every wire format."
  (let* ((namespaces
           (json-array
            (json-object "type" "namespace" "name" "fs"
                         "tools" (json-array
                                  (json-object "name" "read" "description" "Read"
                                               "parameters" (json-object))))))
         (items (list (json-object "type" "message" "role" "user" "content" "go"))))
    (loop for (class choice-of forced-of) in
          (list (list 'responses-api-provider
                      (lambda (request) (json-get request "tool_choice"))
                      (lambda (choice) (json-get choice "name")))
                (list 'chat-completions-provider
                      (lambda (request) (json-get request "tool_choice"))
                      (lambda (choice) (json-get (json-get choice "function") "name")))
                (list 'anthropic-messages-provider
                      (lambda (request) (json-get (json-get request "tool_choice") "type"))
                      (lambda (choice) (json-get choice "name")))
                (list 'gemini-generate-content-provider
                      (lambda (request)
                        (let ((configuration (json-get request "toolConfig")))
                          (if configuration
                              (string-downcase
                               (json-get (json-get configuration "functionCallingConfig")
                                         "mode"))
                              "auto")))
                      (lambda (choice)
                        (aref (json-get (json-get choice "functionCallingConfig")
                                        "allowedFunctionNames")
                              0))))
          do (let* ((provider (make-instance class))
                    ;; The Responses encoder projects namespaces itself.
                    (tools    (if (eq class 'responses-api-provider)
                                  namespaces
                                  (provider-wire-tools provider namespaces))))
               (flet ((encode (options)
                        "Encode the fixed projection with OPTIONS."
                        (provider-request-object
                         provider
                         (make-instance 'wire-request :model "m" :items items
                                                      :options options)
                         tools)))
                 (let ((automatic (encode nil))
                       (disabled  (encode (list :tool-choice ':none)))
                       (forced    (encode (list :tool-choice '("fs" "read")))))
                   (test-assert (string= (funcall choice-of automatic) "auto")
                                (format nil "~(~A~) lets the model choose tools by default"
                                        class))
                   (test-assert (string= (funcall choice-of disabled) "none")
                                (format nil "~(~A~) disables calls on request" class))
                   (test-assert (string= (funcall forced-of
                                                  (or (json-get forced "tool_choice")
                                                      (json-get forced "toolConfig")))
                                         (provider-wire-tool-name provider "fs" "read"))
                                (format nil "~(~A~) forces the named tool" class))
                   (test-assert (every (lambda (request)
                                         (string= (json-encode (json-get automatic "tools"))
                                                  (json-encode (json-get request "tools"))))
                                       (list disabled forced))
                                (format nil "~(~A~) keeps identical tool definitions"
                                        class))))))))

(defun test-request-deferred-tools ()
  "Apply forced choice to declarations without rewriting historical calls or search output."
  (let* ((provider  (make-instance 'responses-api-provider))
         (names     '("review" "checkpoint" "lookup"))
         (tools     (map 'vector
                         (lambda (name)
                           (json-object "type" "namespace" "name" name
                                        "tools" (json-array
                                                 (json-object "name" "run"
                                                              "parameters" (json-object)))))
                         names))
         (calls     (mapcar (lambda (name)
                              (json-object "type" "function_call" "call_id" name
                                           "namespace" name "name" "run" "arguments" "{}"))
                            names))
         (expansion (json-object "type" "tool_search_output" "call_id" "search"
                                  "status" "completed" "execution" "client"
                                  "tools" (remove "checkpoint" tools :test #'equal
                                                  :key                     (lambda (entry) (json-get entry "name"))))))
    (dolist (forced-p '(nil t))
      (let* ((projection (make-instance 'wire-request :model "m"
                                        :items               (append calls (list expansion))
                                        :options             (list :deferred-tool-loading-p t
                                                                   :always-eager-namespaces '("checkpoint")
                                                                   :tool-choice             (if forced-p
                                                                                                '("review" "run")
                                                                                                ':auto))))
             (request    (provider-request-object provider projection tools))
             (wire-tools (json-get request "tools"))
             (wire-input (json-get request "input")))
        (loop for name in names
              for item across wire-input
              for eager-p = (or (string= name "checkpoint")
                                (and forced-p (string= name "review")))
              for flat-name = (provider-wire-tool-name provider name "run")
              for declaration = (find (if eager-p flat-name name) wire-tools
                                      :key (lambda (tool) (json-get tool "name")) :test #'equal)
              do (test-assert
                  (if eager-p
                      (equal (json-get declaration "type") "function")
                      (and (equal (json-get declaration "type") "namespace")
                           (eq (json-get (aref (json-get declaration "tools") 0)
                                         "defer_loading") t)))
                  "Current eager and deferred declarations follow the forced choice.")
                 (test-assert
                  (if (string= name "checkpoint")
                      (and (equal (json-get item "name") flat-name)
                           (not (nth-value 1 (json-get-present item "namespace"))))
                      (and (equal (json-get item "namespace") name)
                           (equal (json-get item "name") "run")))
                  "Only the always-eager legacy call replays under a flat name."))
        (test-assert
         (equal (map 'list (lambda (entry) (json-get entry "name"))
                     (json-get (aref wire-input (length calls)) "tools"))
                '("review" "lookup"))
         "Tool search replay preserves the stored private namespaces.")
        (when forced-p
          (test-assert (equal (json-get (json-get request "tool_choice") "name")
                              (provider-wire-tool-name provider "review" "run"))
                       "The forced choice uses the eager function name."))))))

(defun test-request-strict-tools ()
  "Declare a strict function schema only for a tool that asks for one."
  (flet ((namespaces (&rest declaration)
           "Return one namespaced tool with DECLARATION added to its fields."
           (json-array
            (json-object "type" "namespace" "name" "fs"
                         "tools" (json-array
                                  (apply #'json-object "name" "read" "description" "Read"
                                         "parameters" (provider-object-schema
                                                       (json-object "path" (provider-string-property "File."))
                                                       '("path"))
                                         declaration))))))
    (loop for (class function-of) in
          (list (list 'responses-api-provider #'identity)
                (list 'chat-completions-provider
                      (lambda (tool) (json-get tool "function"))))
          do (let ((provider (make-instance class)))
               (flet ((wire (tools)
                        "Return the one function PROVIDER declares for TOOLS."
                        (funcall function-of (aref (provider-wire-tools provider tools) 0))))
                 (let ((strict (wire (namespaces "strict" t)))
                       (hint   (wire (namespaces))))
                   (test-assert (eq (json-get strict "strict") t)
                                (format nil "~(~A~) declares a strict schema on request" class))
                   (test-assert (eq (gethash "strict" hint) yason:false)
                                (format nil "~(~A~) leaves other schemas as hints" class))
                   (test-assert (string= (json-encode (json-get strict "parameters"))
                                         (json-encode (json-get hint "parameters")))
                                (format nil "~(~A~) sends a strict schema unchanged" class))))))))

(defclass test-top-level-instructions-provider (responses-api-provider)
  ()
  (:documentation "A Responses provider that sends its prefix as the instructions field."))

(defmethod provider-responses-instructions-placement
    ((provider test-top-level-instructions-provider))
  "Place the prefix texts in the top-level instructions field."
  (declare (ignore provider))
  ':top-level)

(defun test-request-suffix-follows-history ()
  "Test that Responses places suffix texts according to the request layout."
  (let ((provider (make-instance 'test-top-level-instructions-provider))
        (items    (list (json-object "type" "message" "role" "user" "content" "go"))))
    (flet ((encode (suffix compaction-p &optional placement)
             "Encode ITEMS with SUFFIX as an ordinary or a compaction request."
             (provider-request-object
              provider
              (make-instance 'wire-request :model "m" :items items
                                           :prefix (list "stable") :suffix suffix
                                           :options (when placement
                                                      (list :responses-instructions-placement placement)))
              #() :compaction-p compaction-p)))
      (let ((plain    (encode nil nil))
            (ordinary (encode (list "goal") nil))
            (compact  (encode (list "compact now") t)))
        (test-assert (every (lambda (request)
                              (string= (json-get plain "instructions")
                                       (json-get request "instructions")))
                            (list ordinary compact))
                     "the instructions field holds only the prefix texts")
        (test-assert (every (lambda (request)
                              (= 2 (length (json-get request "input"))))
                            (list ordinary compact))
                     "each suffix text follows the history as one developer message"))
      (let ((placement ':input-prefix-and-top-level-suffix)
            (input     (coerce (cons (responses-developer-message "stable") items) 'vector)))
        (dolist (case (list (list nil nil nil)
                            (list '("goal" "turn" "request") nil (format nil "goal~2%turn~2%request"))
                            (list '("compact now") t "compact now")))
          (destructuring-bind (suffix compaction-p instructions) case
            (multiple-value-bind (request volatile) (encode suffix compaction-p placement)
              (test-assert (string= (json-encode input) (json-encode (json-get request "input")))
                           "the opted-in layout prepends the base and preserves the history")
              (test-assert (if instructions
                               (equal instructions (json-get request "instructions"))
                               (not (nth-value 1 (gethash "instructions" request))))
                           "the opted-in layout puts only the joined suffix in instructions")
              (test-assert (zerop volatile)
                           "top-level instructions do not count as volatile input items"))))))))

(defun test-request-responses-thinking-replay ()
  "Test that Responses encoding omits Messages reasoning without changing history."
  (dolist (sequence-type '(list vector))
    (let* ((thinking (json-object "type" "thinking" "thinking" "private" "signature" "signed"))
           (signed   (json-object "type" "thinking" "signature" "signed"))
           (redacted (json-object "type" "redacted_thinking" "data" "opaque"))
           (text     (json-object "type" "output_text" "text" "visible"))
           (refusal  (json-object "type" "refusal" "refusal" "declined"))
           (image    (json-object "type" "input_image" "image_url" "https://example.com/image.png"))
           (mixed    (json-object "type" "message" "role" "assistant"
                                  "id" "message-1" "status" "completed"
                                  "content" (coerce (list thinking text redacted refusal) sequence-type)))
           (only     (json-object "role" "assistant"
                                  "content" (coerce (list signed redacted) sequence-type)))
           (implicit (json-object "role" "assistant"
                                  "content" (coerce (list redacted text) sequence-type)))
           (native   (json-object "type" "reasoning" "id" "reasoning-1"
                                  "encrypted_content" "ciphertext"
                                  "summary" (json-array (json-object "type" "summary_text" "text" "summary"))))
           (call     (json-object "type" "function_call" "call_id" "call-1"
                                  "namespace" "fs" "name" "read" "arguments" "{}"))
           (output   (json-object "type" "function_call_output" "call_id" "call-1" "output" "result"))
           (empty    (json-object "type" "message" "role" "user" "content" #()))
           (plain    (json-object "role" "user" "content" "continue"))
           (picture  (json-object "type" "message" "role" "user" "content" (vector image)))
           (items    (list only mixed native call output implicit empty plain picture))
           (snapshot (json-encode (coerce items 'vector))))
      (dolist (placement '(:input :top-level :input-prefix-and-top-level-suffix))
        (let* ((options    (list :responses-instructions-placement placement))
               (projection (make-instance 'wire-request :model "m" :items items
                                                        :prefix '("base") :suffix '("goal")
                                                        :options options))
               (provider   (make-instance 'responses-api-provider))
               (offset     (if (eq placement ':top-level) 0 1)))
          (multiple-value-bind (request volatile) (provider-request-object provider projection #())
            (let* ((encoded (json-encode request))
                   (input   (json-get (json-decode encoded) "input"))
                   (message (aref input offset)))
              (test-assert (= (length input) (+ 8 offset (if (eq placement ':input-prefix-and-top-level-suffix) 0 1)))
                           "Responses omits only messages emptied by removal of native reasoning")
              (test-assert (equalp (json-get message "content") (vector text refusal))
                           "Responses preserves visible blocks in their original order")
              (test-assert (and (equal "message-1" (json-get message "id"))
                                (equal "completed" (json-get message "status")))
                           "Responses preserves the other fields of a changed message")
              (test-assert (equalp native (aref input (+ offset 1)))
                           "Responses preserves native top-level reasoning")
              (test-assert (and (equal "call-1" (json-get (aref input (+ offset 2)) "call_id"))
                                (equal "{}" (json-get (aref input (+ offset 2)) "arguments"))
                                (equalp output (aref input (+ offset 3))))
                           "Responses preserves tool call identifiers, arguments, and results")
              (test-assert (equalp (vector text) (json-get (aref input (+ offset 4)) "content"))
                           "Responses also cleans messages identified by role without a type")
              (test-assert (and (equalp empty (aref input (+ offset 5)))
                                (equalp plain (aref input (+ offset 6)))
                                (equalp picture (aref input (+ offset 7))))
                           "Responses preserves existing empty, string, and image content")
              (test-assert (= volatile (if (eq placement ':input-prefix-and-top-level-suffix) 0 1))
                           "Responses counts the generated suffix after cleaning history")
              (test-assert (string= encoded (json-encode (provider-request-object provider projection #())))
                           "Repeated Responses encoding produces the same request")
              (test-assert (and (eq items (wire-request-items projection))
                                (eq options (wire-request-options projection))
                                (string= snapshot (json-encode (coerce items 'vector))))
                           "Responses encoding does not mutate canonical items or options")))))
      (when (eq sequence-type 'vector)
        (let* ((message (json-object "type" "message" "role" "assistant"
                                     "content" (vector thinking text redacted)))
               (request (provider-request-object
                         (make-instance 'anthropic-messages-provider)
                         (make-instance 'wire-request :model "m" :items (list message)) #()))
               (content (json-get (aref (json-get request "messages") 0) "content")))
          (test-assert (and (equalp thinking (aref content 0))
                            (equal "redacted_thinking" (json-get (aref content 2) "type"))
                            (equal "opaque" (json-get (aref content 2) "data")))
                       "Messages encoding preserves signed thinking and redacted thinking"))))))

(defun test-request-volatile-tail ()
  "Count the trailing sequence items that change per request, on every wire format."
  (let ((items     (list (json-object "type" "message" "role" "user" "content" "go")
                         (json-object "type" "function_call" "namespace" "fs" "name" "read"
                                      "call_id" "call-1" "arguments" "{}")
                         (json-object "type" "function_call_output" "call_id" "call-1"
                                      "output" "done")))
        (ephemeral (list (json-object "type" "function_call" "namespace" "fs" "name" "read"
                                      "call_id" "call-2" "arguments" "{}"))))
    (loop for (class volatile) in
          (list (list 'responses-api-provider 2)
                (list 'chat-completions-provider 2)
                (list 'anthropic-messages-provider 2)
                (list 'gemini-generate-content-provider 1))
          do (let ((provider (make-instance class)))
               (flet ((tail (&rest initargs)
                        "Return the volatile tail count of a projection made with INITARGS."
                        (nth-value 1 (provider-request-object
                                      provider
                                      (apply #'make-instance 'wire-request
                                             :model "m" :items items initargs)
                                      #()))))
                 (test-assert (eql (tail) 0)
                              (format nil "~(~A~) reuses a whole request without a suffix"
                                      class))
                 (test-assert (eql (tail :suffix  (list "goal" "" "temporary")
                                         :options (list :ephemeral-items ephemeral))
                                   volatile)
                              (format nil "~(~A~) counts its suffix and exchange items"
                                      class)))))))

(defun test-chat-projected-cache-prefix ()
  "Keep complete assistant groups and cache only a byte-identical projected prefix."
  (let* ((provider (make-instance 'chat-completions-provider))
         (a        (json-object "type" "message" "role" "user" "content" "a"))
         (b        (json-object "type" "message" "role" "user" "content" "b"))
         (changed  (json-object "type" "message" "role" "user" "content" "changed"))
         (fields   (list "cache_control" (json-object "type" "ephemeral" "ttl" "1h"))))
    (dolist (case (list (list (list a b) (list a changed) nil '(0 1) 1)
                       (list (list a) (list a b) nil '(0 1) 0)
                       (list nil nil nil '(0) 0)
                       (list (list a b) nil nil '(0) 2)
                       (list (list b) (list a b) (list a) '(0 1 2) 0)))
      (destructuring-bind (items durable shared markers volatile) case
        (multiple-value-bind (request count)
            (provider-request-object
             provider (make-instance 'wire-request :model "m" :items items :prefix '("system")
                                     :options (list :shared-items shared :durable-items durable
                                                    :cache-breakpoint-fields fields)) #())
          (test-assert (= volatile count) "volatile count starts at the first changed wire message")
          (test-assert
           (equal markers (mapcar (lambda (marker) (second (first marker)))
                                  (provider-request-cache-breakpoints provider request)))
           "cache markers end only complete unchanged shared and durable prefixes"))))
    (let* ((reasoning (json-object "type" "reasoning_content" "content" "thinking"))
           (call-a    (json-object "type" "function_call" "call_id" "a" "name" "first" "arguments" "{}"))
           (call-b    (json-object "type" "function_call" "call_id" "b" "name" "second" "arguments" "{}"))
           (out-a     (json-object "type" "function_call_output" "call_id" "a" "output" "one"))
           (out-b     (json-object "type" "function_call_output" "call_id" "b" "output" "two"))
           (all       (list a reasoning call-a call-b out-a out-b))
           (durable   (list a reasoning call-a out-a))
           (request   (provider-request-object
                       provider (make-instance 'wire-request :model "m" :items (rest all) :prefix '("system")
                                               :options (list :shared-items            (list a)
                                                              :durable-items           durable
                                                              :cache-breakpoint-fields fields)) #()))
           (messages  (json-get request "messages"))
           (assistant (aref messages 2)))
      (test-assert (= 5 (length messages)) "a parallel exchange keeps one assistant and both tool outputs")
      (test-assert (= 2 (length (json-get assistant "tool_calls"))) "parallel calls are not split at cache boundaries")
      (test-assert (equal "thinking" (json-get assistant "reasoning_content")) "reasoning accompanies the complete assistant group")
      (test-assert (equal '("a" "b") (loop for index from 3 below (length messages)
                                             collect (json-get (aref messages index) "tool_call_id")))
                   "each tool output matches its assistant call")
      (test-assert (equal '(0 1) (mapcar (lambda (marker) (second (first marker)))
                                        (provider-request-cache-breakpoints provider request)))
                   "a changed merged assistant group has no cache marker")
      (test-assert (equal '("one" "two")
                          (loop for index from 3 below (length messages)
                                collect (json-get (aref messages index) "content")))
                   "cache placement preserves both tool output bodies")))
  nil)

(defun test-request-escaped-error-credential ()
  "Redact decoded detail and omit the response snapshot within credential scope."
  (let* ((secret (format nil "test~Ctoken" #\"))
         (detail (format nil "Rejected: ~A" secret))
         (body   (json-encode (json-object "error" (json-object "message" detail)))))
    (dolist (secrets (list nil (list secret)))
      (let ((result (handler-case
                        (provider-execute-request
                         (make-instance 'responses-api-provider) (json-object "model" "test")
                         :secrets        secrets
                         :transport      (lambda (request)
                                           (declare (ignore request))
                                           (values (make-string-input-stream body) 400 nil))
                         :event-callback #'identity)
                      (provider-error (condition)
                        condition))))
        (test-assert (and (typep result 'provider-error) (= (provider-error-status result) 400))
                     "Returned HTTP failure carries the status.")
        (let ((message  (provider-api-error-message result))
              (snapshot (provider-error-response result)))
          (if secrets
              (progn
                (test-assert (and (search "Rejected:" message) (not (search secret message)))
                             "HTTP error detail redacts the decoded credential.")
                (test-assert (null snapshot) "No HTTP error body survives in credential scope."))
              (test-assert (string= detail (json-get (json-get (json-decode snapshot) "error") "message"))
                           "Outside credential scope the snapshot preserves the JSON body.")))))))

(defun run-request-tests ()
  "Exercise transport injection, cleanup, deadline, and redaction boundaries."
  (test-request-callback-condition-identity)
  (test-request-escaped-error-credential)
  (test-request-transport-conditions)
  (test-request-cleanup-failure-precedence)
  (test-request-tool-choice)
  (test-request-deferred-tools)
  (test-request-strict-tools)
  (test-request-suffix-follows-history)
  (test-request-responses-thinking-replay)
  (test-request-volatile-tail)
  (test-chat-projected-cache-prefix)
  (dolist (case '((200 :complete) (200 :interrupted) (429 :failure)))
    (destructuring-bind (status terminal) case
      (let* ((secret      (make-string 19 :initial-element #\k))
             (raw-headers (list (cons "x-request-id" secret)))
             (source      (test-sse-event-string
                           (json-object "type" "response.completed"
                                        "response" (json-object "id" secret))))
             (stream      (make-string-input-stream
                           (if (eq terminal ':complete) source "")))
             (order       nil)
             (events      nil)
             (request     (json-object "model" "test"))
             (outcome
               (handler-case
                   (provider-execute-request
                    (make-instance 'responses-api-provider) request
                    :secrets            (list secret)
                    :transport          (lambda (received)
                                          (test-assert (eq request received)
                                                       "transport receives the request object")
                                          (values stream status raw-headers))
                    :event-callback     (lambda (event) (push event events))
                    :call-with-deadline (lambda (function)
                                          (push :deadline order)
                                          (funcall function))
                    :cleanup            (lambda (stream)
                                          (push :cleanup order)
                                          (provider--close-response-stream stream))
                    :completion         (lambda () (push :completion order)))
                 (provider-error (condition) condition))))
        (test-assert (not (open-stream-p stream)) "every response is closed")
        (test-assert (string= (rest (first raw-headers)) secret)
                     "sanitization does not mutate transport headers")
        (case terminal
          (:complete
           (test-assert (equal (reverse order) '(:deadline :cleanup :completion))
                        "completion follows deadline-wrapped consumption and cleanup")
           (test-assert (and (typep outcome 'provider-result)
                             (not (search secret (provider-result-response-id outcome))))
                        "semantic results contain no credential echo")
           (test-assert (not (search secret
                                    (provider-completed-event-response-id (first events))))
                        "callbacks receive redacted semantic events"))
          (:interrupted
           (test-assert (and (typep outcome 'response-stream-error)
                             (equal (reverse order) '(:deadline :cleanup)))
                        "interrupted streams clean up without completing"))
          (:failure
           (test-assert (and (typep outcome 'provider-retryable-error)
                             (= (provider-error-status outcome) 429)
                             (not (search secret (provider-error-request-id outcome)))
                             (equal order '(:cleanup)))
                        "HTTP failure classification precedes consumption"))))))
  (dolist (terminal-errors-p '(nil t))
    (let* ((failure (make-condition 'simple-error :format-control "request failed"))
           (result
             (handler-case
                 (provider--call-with-transport-normalization
                  (lambda () (error failure)) :terminal-errors-p terminal-errors-p)
               (error (condition) condition))))
      (test-assert
       (if terminal-errors-p
           (and (typep result 'provider-error)
                (not (typep result 'provider-retryable-error)))
           (eq failure result))
       "opening failures are terminal; application callback errors keep their identity")))
  (let ((attempts 0) (wrappers 0) (delays nil) (events nil))
    (test-assert
     (eq :complete
         (call-with-bounded-retries
          (lambda ()
            (case (incf attempts)
              (1
               (error 'provider-resample-requested :message "resample"
                                                 :attempt 1 :maximum-attempts 2))
              (2
               (error 'provider-retryable-error :message "transient"))
              (otherwise
               :complete)))
          (lambda (event) (push event events))
          :maximum-retries   1
          :delay-function    (lambda (number condition)
                               (test-assert (typep condition 'provider-retryable-error)
                                            "delay policy receives the failure")
                               (* number 3))
          :sleep-function    (lambda (delay) (push delay delays))
          :call-with-attempt (lambda (function) (incf wrappers) (funcall function))))
     "retry and resampling succeed within separate limits")
    (test-assert (and (= attempts 3) (= wrappers 3) (equal delays '(3))
                      (equal (mapcar #'provider-retry-event-delay (reverse events))
                             '(0 3 0)))
                 "resampling consumes no transient retry and invokes no delay")))
