(in-package #:cl-llm-provider-api)

(defun openai-compatible-provider-tests--stream-event
       (delta response-id &optional finish-reason)
  "Return one Chat Completions stream event containing DELTA."
  (json-object "id" response-id "choices"
   (json-array (json-object "delta" delta "finish_reason" finish-reason))))

(defun openai-compatible-provider-tests--terminal-semantics (provider)
  "Test that Chat Completions terminal outcomes match the streamed content."
  (labels ((consume (source &optional (callback #'identity))
             "Consume SOURCE and return either its result or typed condition."
             (handler-case
              (provider-consume-stream provider (make-string-input-stream source)
                                       callback
                                       :headers '(("x-request-id" . "chat-terminal-request")))
              (provider-error (condition) condition)))

           (finish-source (reason &key (done-p t) (delta (json-object "content" "partial")))
             "Return a Chat stream with DELTA, REASON, usage and optional DONE."
             (concatenate 'string
                          (test-sse-event-string
                           (openai-compatible-provider-tests--stream-event
                            delta "chat-terminal-response"))
                          (test-sse-event-string
                           (openai-compatible-provider-tests--stream-event
                            (json-object) "chat-terminal-response" reason))
                          (test-sse-event-string
                           (json-object "id" "chat-terminal-response" "choices"
                            (json-array) "usage"
                            (json-object "prompt_tokens" 4 "completion_tokens" 2
                             "total_tokens" 6)))
                          (if done-p
                              (format nil "data: [DONE]~%~%")
                              ""))))
    (dolist (reasons '(("stop" "repetition_detected") (nil "REPETITION")
                       ("repetition" nil) ("Repetition_Detected" "stop")))
      (let* ((partial (json-object "reasoning_content" "partial" "tool_calls"
                                   (vector (json-object "index" 0 "id" "call" "function"
                                                        (json-object "name" "read" "arguments" "{}")))))
             (choice  (json-object "delta" (json-object)))
             (events  nil))
        (when (first reasons) (setf (gethash "finish_reason" choice) (first reasons)))
        (when (second reasons) (setf (gethash "stop_reason" choice) (second reasons)))
        (let* ((source  (concatenate 'string
                                     (test-sse-event-string
                                      (openai-compatible-provider-tests--stream-event partial "loop"))
                                     (test-sse-event-string (json-object "choices" (vector choice)))
                                     (format nil "data: [DONE]~%~%")))
               (outcome (consume source (lambda (event) (push event events)))))
          (test-assert (and (typep outcome 'provider-repetition-error)
                            (equal (provider-error-code outcome) "reasoning_repeat")
                            (not (typep outcome 'provider-retryable-error))
                            (equal (provider-error-request-id outcome) "chat-terminal-request")
                            (equal (provider-error-response-id outcome) "loop")
                            (notany (lambda (event) (typep event '(or provider-item-event provider-completed-event)))
                                    events))
                       (format nil "A repetition stop discards partial calls for ~S." reasons)))))
    (dolist
        (case
         `(("normal completion" ,(finish-source "stop") provider-result)
           ("text without tool calls" ,(finish-source "tool_calls") provider-result)
           ("legacy text without a function call" ,(finish-source "function_call") provider-result)
           ("empty tool-call finish" ,(finish-source "tool_calls" :delta (json-object)) provider-result)
           ("reasoning-only tool-call finish"
            ,(finish-source "tool_calls" :delta (json-object "reasoning_content" "thinking")) provider-result)
           ("empty stop" ,(finish-source "stop" :delta (json-object)) provider-result)
           ("reasoning-only stop"
            ,(finish-source "stop" :delta (json-object "reasoning_content" "thinking")) provider-result)
           ("output truncation" ,(finish-source "length") provider-incomplete-response)
           ("output truncation before a clean EOF" ,(finish-source "length" :done-p nil)
            provider-incomplete-response)
           ("unknown finish reason" ,(finish-source "future_reason")
            provider-protocol-error)
           ("[DONE] before terminal"
            ,(concatenate 'string
                          (test-sse-event-string
                           (openai-compatible-provider-tests--stream-event
                            (json-object "content" "partial")
                            "chat-terminal-response"))
                          (format nil "data: [DONE]~%~%"))
            response-stream-error)
           ("clean EOF before terminal"
            ,(test-sse-event-string
              (openai-compatible-provider-tests--stream-event
               (json-object "content" "partial") "chat-terminal-response"))
            response-stream-error)
           ("clean EOF after a validated finish reason" ,(finish-source "stop" :done-p nil)
            provider-result)
           ("permanent structured error"
            ,(test-sse-event-string
              (json-object "error"
               (json-object "code" "invalid_request_error" "message"
                "invalid request")))
            provider-error)
           ("generation failure" ,(finish-source "error") provider-error)
           ("permanent native error"
            ,(test-sse-event-string
              (json-object "object" "error" "message" "invalid effort" "code" "3051"
                           "raw_status_code" 400))
            provider-error)
           ("transient native error"
            ,(test-sse-event-string
              (json-object "object" "error" "message" "no capacity" "code" "3505"
                           "raw_status_code" 503))
            provider-retryable-error)
           ("transient structured error"
            ,(test-sse-event-string
              (json-object "error"
               (json-object "code" "server_error" "message" "try again")))
            provider-retryable-error)))
      (destructuring-bind
          (name source expected-type)
          case
        (let ((outcome (consume source)))
          (test-assert (typep outcome expected-type)
           (format nil "Chat Completions ~A yields ~A" name expected-type))
          (when (typep outcome 'provider-result)
            (test-assert (= (json-get (provider-result-usage outcome) "total_tokens") 6)
                         "The result includes usage reported after the finish reason.")
            (test-assert (and (eq (provider-result-turn-completion outcome) ':end)
                              (null (provider-result-tool-calls outcome)))
                         "completions without actual tool calls end the turn")
            (let* ((items (provider-result-output-items outcome))
                   (item  (first items)))
              (cond ((member name '("empty tool-call finish" "empty stop") :test #'string=)
                     (test-assert (null items) "empty completions expose no fabricated output"))
                    ((member name '("reasoning-only tool-call finish" "reasoning-only stop") :test #'string=)
                     (test-assert (and (= 1 (length items))
                                       (equal (json-get item "content") "thinking")
                                       (equal (json-get item "type") "reasoning_content"))
                                  "reasoning-only completions expose native reasoning without a visible answer"))
                    (t
                     (test-assert (equal (json-get (aref (json-get item "content") 0) "text") "partial")
                                  "text completions retain the usable answer")))))
          (when (typep outcome 'provider-incomplete-response)
            (test-assert
             (and (string= (provider-incomplete-response-reason outcome) "length")
                  (string= (provider-error-request-id outcome) "chat-terminal-request")
                  (string= (provider-error-response-id outcome)
                           "chat-terminal-response")
                  (typep outcome 'provider-retryable-error))
             "Chat truncation retains sanitized metadata and permits bounded retry"))
          (when (typep outcome 'response-stream-error)
            (test-assert (typep outcome 'provider-retryable-error)
             "unterminated Chat streams remain retryable"))
          (when (member name '("permanent structured error" "permanent native error" "generation failure")
                        :test #'string=)
            (test-assert (not (typep outcome '(or provider-retryable-error provider-protocol-error)))
             "permanent Chat stream errors do not retry"))
          (when (string= name "permanent native error")
            (test-assert (and (equal (provider-error-code outcome) "3051")
                              (eql (provider-error-status outcome) 400))
             "a native stream error retains the code and the status"))))))
  nil)

(defun openai-compatible-provider-tests--sse-framing (provider)
  "Test that Chat Completions chunks tolerate missing SSE separators."
  (let* ((first     (json-encode
                     (openai-compatible-provider-tests--stream-event
                      (json-object "content" "hello ") "chat-framing")))
         (second    (json-encode
                     (openai-compatible-provider-tests--stream-event
                      (json-object "content" "world") "chat-framing" "stop")))
         (multiline (format nil "data: {~%data:~%data: ~A~%~%"
                            (subseq first 1))))
    (dolist (source (list (format nil "data: ~A~%data: ~A~%data: [DONE]~%" first second)
                         (format nil "data: ~A~C~%data: ~A~C~%data: [DONE]~C~%"
                                 first #\Return second #\Return #\Return)
                         (format nil "data: ~A~%~%: keepalive~%data: ~A~%data: [DONE]"
                                 first second)
                         (format nil "~Adata: ~A~%data: [DONE]~%~%" multiline second)))
      (let* ((deltas nil)
             (result (provider-consume-stream
                      provider (make-string-input-stream source)
                      (lambda (event)
                        (when (typep event 'assistant-delta-event)
                          (push (assistant-delta-event-text event) deltas))))))
        (test-assert (equal (reverse deltas) '("hello " "world"))
                     "Chat Completions emits adjacent chunks in order")
        (test-assert (equal (provider-result-assistant-text result) "hello world")
                     "Chat Completions retains the text of every chunk")))
    (dolist (payload '("{broken}" "{\"choices\": []} trailing"))
      (test-assert
       (handler-case
           (progn
             (provider-consume-stream
              provider (make-string-input-stream
                        (format nil "data: ~A~%data: ~A~%~%data: [DONE]~%~%"
                                first payload)) #'identity)
             nil)
         (provider-protocol-error () t))
       "Chat Completions rejects malformed JSON after a complete chunk"))))

(defun openai-compatible-provider-tests--object-parameters ()
  "Project composed tool schemas at the wire boundary without changing validation."
  (let* ((nested     (json-object "oneOf"
                                 (vector (json-object "type" "string")
                                         (json-object "type" "integer"))))
         (properties (json-object "id" (json-object "type" "string") "value" nested)))
    (dolist (keyword '("oneOf" "anyOf" "allOf" "not" "enum" "const"))
      (let* ((schema
               (json-object "type" "object" "properties" properties
                            "required" #("id") "additionalProperties" yason:false
                            keyword
                            (cond ((string= keyword "const")
                                   (json-object "id" "fixed"))
                                  ((string= keyword "enum")
                                   (vector (json-object "id" "fixed")))
                                  ((string= keyword "not")
                                   (json-object "required" #("excluded")))
                                  (t
                                   (vector
                                    (json-object "properties"
                                                 (json-object "query" (json-object "type" "string"))
                                                 "required" #("query"))
                                    (json-object "properties"
                                                 (json-object "query" (json-object "type" "integer")
                                                              "patterns" (json-object "type" "array"))
                                                 "required" #("patterns")))))))
             (before          (json-encode schema))
             (tool            (json-object "name" "content" "description" "Choose a query or patterns."
                                           "parameters" schema))
             (wire            (json-get (aref (provider-wire-tools
                                               (make-instance 'chat-completions-provider)
                                               (vector (json-object "type" "namespace" "name" "search"
                                                                    "tools" (vector tool)))) 0)
                                        "function"))
             (parameters      (json-get wire "parameters"))
             (wire-properties (json-get parameters "properties")))
        (test-assert
         (and (json-string= (json-get parameters "type") "object")
              (every (lambda (key) (not (nth-value 1 (gethash key parameters))))
                     '("oneOf" "anyOf" "allOf" "not" "enum" "const"))
              (equalp (json-get parameters "required") #("id"))
              (eq (json-get parameters "additionalProperties") yason:false)
              (eq (json-get wire "strict") yason:false))
         "Chat tool parameters have an acceptable non-strict object root")
        (test-assert
         (and (string= before (json-encode schema))
              (eq (json-get wire-properties "value") nested)
              (json-string= (json-get (json-get wire-properties "id") "type") "string"))
         "wire projection preserves the original schema and nested argument constraints")
        (when (member keyword '("oneOf" "anyOf" "allOf") :test #'string=)
          (test-assert
           (and (json-get wire-properties "patterns")
                (= (length (json-get (json-get wire-properties "query") "anyOf")) 2))
           "branch properties and alternative property types are advertised"))))))

(defun test-chat-tool-arguments ()
  "Test that string fragments and complete objects both produce the tool arguments."
  (let ((object (json-object "n" 42)))
    (dolist (case (list (list '("{\"n\":" "42}") "{\"n\":42}")
                        (list (list object) "{\"n\":42}")
                        (list (list "" object) "{\"n\":42}")
                        (list (list (json-object) "{\"n\":" "42}") "{\"n\":42}")
                        (list (list (json-object)) "{}")
                        (list '() "{}")))
      (destructuring-bind (fragments expected) case
        (let ((states (make-hash-table)))
          (openai-compatible--append-tool-delta
           states 0 (json-object "id" "call" "function" (json-object "name" "read")))
          (dolist (fragment fragments)
            (openai-compatible--append-tool-delta
             states 0 (json-object "function" (json-object "arguments" fragment))))
          (test-assert (equal (json-get (openai-compatible--function-call-item (gethash 0 states) nil)
                                        "arguments")
                              expected)
                       "the tool arguments are complete")))))
  nil)

(defun test-chat-tool-object-fragments ()
  "Test object arguments from interleaved calls at the Chat SSE boundary."
  (flet ((tool (index arguments &key id name)
           "Return one indexed tool delta."
           (let ((function (json-object "arguments" arguments))
                 (entry    (json-object "index" index)))
             (when id (setf (gethash "id" entry) id))
             (when name (setf (gethash "name" function) name))
             (setf (gethash "function" entry) function)
             entry)))
    (let* ((deltas
             (list (tool 0 (json-object "input" "hel" "nested" (json-object "a" 1 "text" "say ")
                                        "items" (vector 1) "null" nil "false" yason:false "flag" yason:false
                                        "objects" (vector (json-object "id" "a")) "case" (vector "A"))
                         :id "call-a" :name "read")
                   (tool 1 (json-object "other" "z") :id "call-b" :name "write")
                   (tool 0 (json-object "input" "lo" "nested" (json-object "b" 2 "text" "hi")
                                        "items" (vector 1 2) "flag" t "case" (vector "a")
                                        "objects" (vector (json-object "id" "a") (json-object "id" "b"))))
                   (tool 1 (json-object "later" t))
                   (tool 0 (json-object "input" "hello" "nested" (json-object "text" "say hi")
                                        "items" (vector 3)))))
           (source
             (with-output-to-string (stream)
               (dolist (tool deltas)
                 (write-string
                  (test-sse-event-string
                   (openai-compatible-provider-tests--stream-event
                    (json-object "tool_calls" (vector tool)) "object-fragments"))
                  stream))
               (write-string (test-sse-event-string
                              (openai-compatible-provider-tests--stream-event
                               (json-object) "object-fragments" "tool_calls"))
                             stream)
               (format stream "data: [DONE]~%~%")))
           (result (provider-consume-stream (make-instance 'chat-completions-provider)
                                            (make-string-input-stream source) #'identity))
           (calls  (provider-result-tool-calls result))
           (first  (json-decode (json-get (find "call-a" calls :key (lambda (item) (json-get item "call_id"))
                                                       :test        #'equal)
                                          "arguments")))
           (second (json-decode (json-get (find "call-b" calls :key (lambda (item) (json-get item "call_id"))
                                                       :test        #'equal)
                                          "arguments")))
           (nested (json-get first "nested")))
      (test-assert (and (= (length calls) 2)
                        (equal (json-get first "input") "hello")
                        (equal (json-get nested "a") 1)
                        (equal (json-get nested "b") 2)
                        (equal (json-get nested "text") "say hi")
                        (equalp (json-get first "items") #(1 2 3))
                        (= (length (json-get first "objects")) 2)
                        (equal (json-get (aref (json-get first "objects") 1) "id") "b")
                        (= (length (json-get first "case")) 2)
                        (string= (aref (json-get first "case") 1) "a")
                        (nth-value 1 (gethash "null" first))
                        (null (gethash "null" first))
                        (eq (gethash "false" first) *json-decoded-false*)
                        (eq (json-get first "flag") t))
                   (format nil "object fragments lost first-call fields: ~A" (json-encode first)))
      (test-assert (and (equal (json-get second "other") "z") (eq (json-get second "later") t))
                   (format nil "interleaved call arguments are incomplete: ~A" (json-encode second)))))
  nil)

(defun test-chat-tool-delta-indexes ()
  "Test that streamed IDs and indexes identify complete tool calls."
  (flet ((tool (id name arguments &optional index)
           "Return a tool delta. ID, NAME and INDEX can be NIL."
           (let ((delta (json-object "function" (json-object "arguments" arguments))))
             (when id (setf (gethash "id" delta) id))
             (when name (setf (gethash "name" (json-get delta "function")) name))
             (when index (setf (gethash "index" delta) index))
             delta)))
    (loop for (name chunks expected)
            in (list (list "separate calls"
                           (list (list (tool "a" "read" "{}")) (list (tool "b" "write" "{}")))
                           '(("a" "read" "{}") ("b" "write" "{}")))
                     (list "fragments with an identifier"
                           (list (list (tool "a" "read" "{\"n\":")) (list (tool "b" "write" "{}"))
                                 (list (tool "a" nil "1}")))
                           '(("a" "read" "{\"n\":1}") ("b" "write" "{}")))
                     (list "fragments without an identifier"
                           (list (list (tool "a" "read" "{}")) (list (tool "b" "write" "{\"n\":"))
                                 (list (tool nil nil "1}")))
                           '(("a" "read" "{}") ("b" "write" "{\"n\":1}")))
                     (list "several calls in one chunk"
                           (list (list (tool "a" "read" "{") (tool "b" "write" "{"))
                                 (list (tool nil nil "}") (tool nil nil "}")))
                           '(("a" "read" "{}") ("b" "write" "{}")))
                     (list "ambiguous calls without indexes or identifiers"
                           (list (list (tool "a" "read" nil) (tool "b" "write" nil))
                                 (list (tool nil nil "{}") (tool nil nil "{}")))
                           'provider-protocol-error)
                     (list "mixed continuations in wire order"
                           (list (list (tool "a" "read" "{") (tool "b" "write" "{"))
                                 (list (tool nil nil "\"n\":") (tool "b" nil "}"))
                                 (list (tool nil nil "1}" 0)))
                           '(("a" "read" "{\"n\":1}") ("b" "write" "{}")))
                     (list "a call ID in conflict with a positional delta"
                           (list (list (tool "a" "read" "{}") (tool "b" "write" "{"))
                                 (list (tool "b" nil "\"n\":") (tool nil nil "1}")))
                           'provider-protocol-error)
                     (list "anonymous deltas after complete arguments"
                           (list (list (tool "a" "read" "{}") (tool "b" "write" "{}"))
                                 (list (tool "null" nil "{}") (tool nil nil "{}")))
                           'provider-protocol-error)
                     (list "ordered object continuations"
                           (list (list (tool "a" "read" (json-object "x" "a"))
                                       (tool "b" "write" (json-object "y" "b")))
                                 (list (tool nil nil (json-object "x" "1"))
                                       (tool nil nil (json-object "y" "2"))))
                           '(("a" "read" "{\"x\":\"a1\"}") ("b" "write" "{\"y\":\"b2\"}")))
                     (list "explicit indexes"
                           (list (list (tool "b" "write" "{" 1)) (list (tool "a" "read" "{}" 0))
                                 (list (tool nil nil "}" 1)))
                           '(("a" "read" "{}") ("b" "write" "{}")))
                     (list "split identifiers"
                           (list (list (tool "abc" "read" "{" 0))
                                 (list (tool "123" nil "}" 0)) (list (tool "456" nil nil 0)))
                           '(("abc123456" "read" "{}")))
                     (list "repeated complete identifiers"
                           (list (list (tool "abc123456" "read" "{" 0))
                                 (list (tool "abc123456" nil "}" 0)))
                           '(("abc123456" "read" "{}")))
                     (list "cumulative identifiers"
                           (list (list (tool "abc" "read" "{" 0))
                                 (list (tool "abc123456" nil "}" 0)))
                           '(("abc123456" "read" "{}")))
                     (list "string sentinel after an identifier without an index"
                           (list (list (tool "abc123456" "read" "{"))
                                 (list (tool "null" nil "}")))
                           '(("abc123456" "read" "{}")))
                     (list "JSON null after an identifier"
                           (list (list (tool "abc123456" "read" "{" 0))
                                 (list (json-object "id" nil "index" 0 "function"
                                                    (json-object "arguments" "}"))))
                           '(("abc123456" "read" "{}")))
                     (list "string sentinel before an identifier"
                           (list (list (tool "null" "read" "{" 0))
                                 (list (tool "abc123456" nil "}" 0)))
                           '(("abc123456" "read" "{}")))
                     (list "JSON null before an identifier"
                           (list (list (json-object "id" nil "index" 0 "function"
                                                    (json-object "name" "read" "arguments" "{")))
                                 (list (tool "abc123456" nil "}" 0)))
                           '(("abc123456" "read" "{}")))
                     (list "unresolved missing identifier"
                           (list (list (tool nil "read" "{}" 0))) 'provider-protocol-error)
                     (list "unresolved string sentinel"
                           (list (list (tool "null" "read" "{}" 0))) 'provider-protocol-error)
                     (list "unresolved JSON null"
                           (list (list (json-object "id" nil "index" 0 "function"
                                                    (json-object "name" "read" "arguments" "{}"))))
                           'provider-protocol-error))
          for source = (with-output-to-string (stream)
                         (dolist (chunk chunks)
                           (write-string (test-sse-event-string
                                          (openai-compatible-provider-tests--stream-event
                                           (json-object "tool_calls" (coerce chunk 'vector)) "tools"))
                                         stream))
                         (write-string (test-sse-event-string
                                        (openai-compatible-provider-tests--stream-event
                                         (json-object) "tools" "tool_calls"))
                                       stream)
                         (format stream "data: [DONE]~2%"))
          for events = nil
          for outcome = (handler-case
                            (provider-consume-stream
                             (make-instance 'chat-completions-provider) (make-string-input-stream source)
                             (lambda (event) (push event events))
                             :headers '(("x-request-id" . "tools-request")))
                          (provider-protocol-error (condition) condition))
          do (if (eq expected 'provider-protocol-error)
                 (test-assert (and (typep outcome 'provider-protocol-error)
                                   (not (typep outcome 'provider-retryable-error))
                                   (equal (provider-error-request-id outcome) "tools-request")
                                   (notany (lambda (event)
                                             (typep event '(or provider-item-event provider-completed-event)))
                                           events))
                              (format nil "~A fails before any completed item is exposed" name))
                 (test-assert
                  (and (typep outcome 'provider-result)
                       (eq (provider-result-turn-completion outcome) ':continue)
                       (equal (loop for item in (provider-result-tool-calls outcome)
                                    collect (list (json-get item "call_id") (json-get item "name")
                                                  (json-get item "arguments")))
                              expected))
                  (format nil "~A are decoded" name)))))
  nil)

(defun test-chat-content-references ()
  "Test that references and adjacent thinking blocks have the same order in the replay as in the stream."
  (labels ((text-part (text)
             "Return a text chunk that contains TEXT."
             (json-object "type" "text" "text" text))

           (reference (&rest identifiers)
             "Return a reference chunk that contains IDENTIFIERS."
             (json-object "type" "reference" "reference_ids" (coerce identifiers 'vector)))

           (thinking (text &rest fields)
             "Return a thinking chunk that contains TEXT and FIELDS."
             (apply #'json-object "type" "thinking" (append fields (list "thinking" (vector (text-part text)))))))
    (let ((provider (make-instance 'chat-completions-provider)))
      (loop for (deltas expected)
              in (list (list (list (vector (thinking "First.") (thinking "Second." "signature" "sig")))
                             (vector (thinking "First.") (thinking "Second." "signature" "sig")))
                       (list (list "Paris is " (vector (text-part "large") (reference 0)) (vector (reference 1)) ".")
                             (vector (text-part "Paris is large") (reference 0) (reference 1) (text-part ".")))
                       (list (list (vector (thinking "Look.") (reference 0) (text-part "Yes.")))
                             (vector (thinking "Look.") (reference 0) (text-part "Yes.")))
                       (list (list (vector (reference 0)) (vector (thinking "Again.")) "Done.")
                             (vector (reference 0) (thinking "Again.") (text-part "Done."))))
            for source = (with-output-to-string (stream)
                           (dolist (delta deltas)
                             (write-string (test-sse-event-string
                                            (openai-compatible-provider-tests--stream-event
                                             (json-object "content" delta) "references"))
                                           stream))
                           (write-string (test-sse-event-string
                                          (openai-compatible-provider-tests--stream-event
                                           (json-object) "references" "stop"))
                                         stream)
                           (format stream "data: [DONE]~2%"))
            for items = (provider-result-output-items
                         (provider-consume-stream provider (make-string-input-stream source) #'identity))
            for messages = (json-get (provider-request-object
                                      provider (make-instance 'wire-request :model "m" :items items) #())
                                     "messages")
            do (test-assert (and (= (length messages) 2)
                                 (equalp (json-get (aref messages 1) "content") expected))
                            "one assistant message contains all chunks in their order"))))
  nil)

(defun test-chat-native-thinking ()
  "Test that native thinking blocks survive streaming and assistant replay in order."
  (labels ((text-part (text)
             "Return a text chunk that contains TEXT."
             (json-object "type" "text" "text" text))

           (thinking (text &rest fields)
             "Return a thinking chunk that contains TEXT and FIELDS."
             (apply #'json-object "type" "thinking" (append fields (list "thinking" (vector (text-part text))))))

           (message (role text)
             "Return a message item from ROLE that contains TEXT."
             (json-object "type" "message" "role" role "content"
                          (vector (json-object "type" (if (string= role "user") "input_text" "output_text")
                                               "text" text)))))
    (let* ((provider  (make-instance 'chat-completions-provider))
           (reference (json-object "type" "tool_reference" "title" "Manual"))
           (events    nil)
           (source
             (with-output-to-string (stream)
               (loop for (delta finish)
                       in (list (list (json-object "content" (vector (thinking "Let "))))
                                (list (json-object "content" (vector (thinking "me see." "signature" "sig-a"))))
                                (list (json-object "content" (vector (json-object "type" "thinking"
                                                                                  "thinking" (vector reference)))))
                                (list (json-object "content" (vector (thinking "More.") (text-part "Answer "))))
                                (list (json-object "content" "one."))
                                (list (json-object "content" (vector (thinking "Again."))))
                                (list (json-object "content" "Two."))
                                (list (json-object "tool_calls"
                                                   (vector (json-object "id" "call-n" "function"
                                                                        (json-object "name" "read" "arguments"
                                                                                     (json-object "n" 42)))))
                                      "tool_calls"))
                     do (write-string (test-sse-event-string
                                       (openai-compatible-provider-tests--stream-event delta "native" finish))
                                      stream))
               (format stream "data: [DONE]~2%")))
           (items     (provider-result-output-items
                       (provider-consume-stream provider (make-string-input-stream source)
                                                (lambda (event) (push event events)))))
           (blocks    (vector (thinking "Let me see." "signature" "sig-a")
                              (json-object "type" "thinking" "thinking" (vector reference (text-part "More.")))))
           (output    (json-object "type" "function_call_output" "call_id" "call-n" "output" "Done.")))
      (flet ((replay (items)
               "Return the encoded messages for ITEMS without the system message."
               (subseq (json-get (provider-request-object
                                  provider (make-instance 'wire-request :model "m" :items items) #())
                                 "messages")
                       1)))
        (test-assert (equalp (butlast items)
                             (list (json-object "type" "reasoning_content" "thinking" blocks)
                                   (message "assistant" "Answer one.")
                                   (json-object "type" "reasoning_content" "thinking" (vector (thinking "Again.")))
                                   (message "assistant" "Two.")))
                     "thinking blocks and visible text have the order of the chunks")
        (test-assert (equal (loop for event in (reverse events)
                                  when (typep event 'reasoning-delta-event)
                                    collect (reasoning-delta-event-text event))
                            '("Let " "me see." "More." "Again."))
                     "thinking is reported during the stream")
        (let ((messages (replay (append (list (message "user" "Start.")) items (list output)))))
          (test-assert (and (= (length messages) 3)
                            (equalp (json-get (aref messages 1) "content")
                                    (concatenate 'vector blocks
                                                 (vector (text-part "Answer one.") (thinking "Again.")
                                                         (text-part "Two."))))
                            (= (length (json-get (aref messages 1) "tool_calls")) 1)
                            (not (nth-value 1 (gethash "reasoning_content" (aref messages 1)))))
                       "one assistant message contains all chunks and the tool call"))
        (let ((messages (replay (list (message "user" "Start.") (first items) (second items)
                                      (message "user" "Next.") (first items)))))
          (test-assert (and (equal (map 'list (lambda (message) (json-get message "role")) messages)
                                   '("user" "assistant" "user" "assistant"))
                            (= (length (json-get (aref messages 1) "content")) 3)
                            (equalp (json-get (aref messages 3) "content") blocks))
                       "answers without tool calls replay the thinking of their own response")))))
  nil)

(defclass test-openrouter-chat-provider (chat-completions-provider)
  ()
  (:documentation "An offline OpenRouter Chat Completions provider."))

(defmethod provider-family ((provider test-openrouter-chat-provider))
  "Identify the offline OpenRouter family."
  (declare (ignore provider))
  ':openrouter)

(defclass test-minimax-chat-provider (chat-completions-provider)
  ()
  (:documentation "An offline MiniMax Chat Completions provider."))

(defmethod provider-family ((provider test-minimax-chat-provider))
  "Identify the offline MiniMax family."
  (declare (ignore provider))
  ':minimax)

(defun test-chat-reasoning-chunks ()
  "Test reasoning snapshots and incremental chunks across provider routes."
  (let ((minimax (make-instance 'test-minimax-chat-provider))
        (router  (make-instance 'test-openrouter-chat-provider))
        (generic (make-instance 'chat-completions-provider)))
    (dolist (case (list (list "MiniMax family snapshots" minimax nil nil "reasoning_content"
                              '("A" "AB" "ABC" "ABC") '("A" "B" "C"))
                        (list "OpenRouter MiniMax snapshots" router nil "minimax/minimax-m3" "reasoning"
                              '("A" "AB" "ABC") '("A" "B" "C"))
                        (list "requested MiniMax through a gateway" router "minimax/minimax-m3" "gateway" "thinking"
                              '("A" "AB" "ABC") '("A" "B" "C"))
                        (list "repeated MiniMax deltas" minimax nil nil "reasoning_content"
                              '("A" "A" "B" "B") '("A" "A" "B" "B"))
                        (list "incremental run after a snapshot" minimax nil nil "reasoning_content"
                              '("A" "AB" "C" "C") '("A" "B" "C" "C"))
                        (list "ordinary ambiguous and repeated deltas" generic nil "other/model" "reasoning_content"
                              '("A" "AB" "AB") '("A" "AB" "AB"))
                        (list "OpenRouter ordinary deltas" router nil "deepseek/model" "reasoning_content"
                              '("A" "AB" "AB") '("A" "AB" "AB"))
                        (list "requested model takes precedence" router "deepseek/model" "minimax/minimax-m3" "reasoning_content"
                              '("A" "AB" "AB") '("A" "AB" "AB"))))
      (destructuring-bind (label provider requested model field chunks expected) case
        (let* ((source
                 (with-output-to-string (stream)
                   (dolist (chunk chunks)
                     (let ((event (openai-compatible-provider-tests--stream-event
                                   (json-object field chunk) "reasoning-test")))
                       (when model (setf (gethash "model" event) model))
                       (write-string (test-sse-event-string event) stream)))
                   (write-string (test-sse-event-string
                                  (openai-compatible-provider-tests--stream-event
                                   (json-object) "reasoning-test" "stop"))
                                 stream)
                   (format stream "data: [DONE]~%~%")))
               (events nil)
               (result (provider-execute-request
                        provider (if requested (json-object "model" requested) (json-object))
                        :transport      (lambda (request)
                                          (declare (ignore request))
                                          (values (make-string-input-stream source) 200 nil))
                        :event-callback (lambda (event) (push event events))))
               (deltas (loop for event in (nreverse events)
                             when (typep event 'reasoning-delta-event)
                               collect (reasoning-delta-event-text event)))
               (text   (json-get (first (provider-result-output-items result)) "content")))
          (test-assert (equal deltas expected)
                       (format nil "~A: reasoning events ~S, expected ~S" label deltas expected))
          (test-assert (equal text (format nil "~{~A~}" expected))
                       (format nil "~A: assembled reasoning ~S" label text))))))
  nil)

(defun test-openrouter-chat-reasoning-details ()
  "Test that OpenRouter reasoning details survive streaming and assistant replay in order."
  (let* ((provider (make-instance 'test-openrouter-chat-provider))
         (detail-a (json-object "id" "repeat" "index" 8 "type" "reasoning.encrypted" "data" "opaque"))
         (detail-b (json-object "id" "repeat" "index" 8 "extra" (json-array (json-object "unknown" nil))))
         (expected (json-encode (vector detail-a detail-b detail-a))))
    (labels ((consume (deltas &key (finish "stop") callback message)
               "Consume DELTAS and an optional terminal MESSAGE without transport."
               (let ((source (with-output-to-string (stream)
                               (dolist (delta deltas)
                                 (write-string (test-sse-event-string
                                                (openai-compatible-provider-tests--stream-event delta "router"))
                                               stream))
                               (write-string
                                (test-sse-event-string
                                 (json-object "choices"
                                  (json-array (json-object "message" message "finish_reason" finish))))
                                stream)
                               (format stream "data: [DONE]~%~%"))))
                 (provider-consume-stream provider (make-string-input-stream source) (or callback #'identity))))

             (replay (items &optional (target provider))
               "Return the actual encoded messages for ITEMS and TARGET."
               (json-get (provider-request-object target (make-instance 'wire-request :model "m" :items items) #())
                         "messages"))

             (rejected-p (condition-type &rest chunks)
               "Return true if CHUNKS fail with CONDITION-TYPE before any item is emitted."
               (let ((emitted-p nil))
                 (handler-case
                     (progn
                       (consume (mapcar (lambda (value) (json-object "reasoning_details" value)) chunks)
                                :callback (lambda (event)
                                            (when (typep event 'provider-item-event) (setf emitted-p t))))
                       nil)
                   (provider-error (condition)
                     (and (typep condition condition-type) (not emitted-p)))))))
      (let* ((tool   (json-object "index" 0 "id" "call-or" "function"
                       (json-object "name" "read" "arguments" "{}")))
             (result (consume (list (json-object "reasoning" "plain " "reasoning_details" (vector detail-a detail-b))
                                    (json-object "reasoning" "text" "reasoning_details" (vector detail-a))
                                    (json-object "content" "Run it." "tool_calls" (vector tool)))
                              :finish "tool_calls"))
             (items  (provider-result-output-items result))
             (stored (first items))
             (output (json-object "type" "function_call_output" "call_id" "call-or" "output" "Done."))
             (wire   (replay (append items (list output))))
             (answer (aref wire 1)))
        (test-assert (and (clinker-transcript:family-private-item-p stored)
                          (equal (json-get stored "content") "plain text")
                          (equal (json-encode (json-get stored "reasoning_details")) expected))
                     "the full streamed sequence is private, ordered and separate from plaintext")
        (test-assert (and (= (length wire) 3)
                          (equal (json-get (aref (json-get answer "content") 0) "text") "Run it.")
                          (equal (json-get answer "reasoning_content") "plain text")
                          (equal (json-encode (json-get answer "reasoning_details")) expected)
                          (equal (json-get (aref (json-get answer "tool_calls") 0) "id") "call-or")
                          (equal (json-get (aref wire 2) "tool_call_id") "call-or"))
                     "the reasoning and visible text accompany the original assistant call on replay")
        (test-assert (notany (lambda (message) (json-get message "reasoning_details"))
                             (replay items (make-instance 'chat-completions-provider)))
                     "other Chat Completions providers do not encode OpenRouter reasoning details"))
      (dolist (content '(nil "Answer without a call."))
        (let* ((result (consume nil :message (json-object "content" content "reasoning_details" (vector detail-a))))
               (items  (provider-result-output-items result))
               (wire   (replay items))
               (answer (aref wire 1)))
          (test-assert (and (= (length wire) 2)
                            (if content
                                (equal (json-get (aref (json-get answer "content") 0) "text") content)
                                (equal (json-get answer "content") ""))
                            (not (nth-value 1 (gethash "content" (first items))))
                            (equal (json-encode (json-get answer "reasoning_details")) (json-encode (vector detail-a))))
                       "details-only and ordinary assistant responses replay without invented plaintext reasoning")))
      (let* ((fragments (list (json-object "type" "reasoning.text" "index" 0 "text" "a" "signature" nil)
                              (json-object "type" "reasoning.text" "index" 0 "text" "b" "id" "r0" "signature" "signed")
                              (json-object "type" "reasoning.text" "index" 0 "text" "" "signature" nil)
                              (json-object "type" "reasoning.summary" "summary" "s")
                              (json-object "type" "reasoning.summary" "summary" "t")
                              (json-object "type" "reasoning.text" "index" 1 "id" "x" "text" "c")
                              (json-object "type" "reasoning.text" "index" 1 "id" "y" "text" "d")
                              (json-object "type" "reasoning.encrypted" "index" 1 "id" "y" "data" "opaque")
                              (json-object "type" "reasoning.text" "index" 1 "id" "y" "text" "e")))
             (expected  (vector (json-object "type" "reasoning.text" "index" 0 "text" "ab" "signature" "signed" "id" "r0")
                                (json-object "type" "reasoning.summary" "summary" "st")
                                (nth 5 fragments) (nth 6 fragments) (nth 7 fragments) (nth 8 fragments)))
             (result    (consume (mapcar (lambda (fragment) (json-object "reasoning_details" (vector fragment))) fragments)))
             (actual    (json-get (first (provider-result-output-items result)) "reasoning_details")))
        (test-assert (equalp actual expected)
                     "adjacent fragments merge by type, index and compatible id without crossing another entry"))
      (let* ((first                               (json-object "type" "reasoning.text" "index" 0 "text" "é"))
             (second                              (json-object "type" "reasoning.text" "index" 0 "text" "é" "signature" "signed"))
             (expected                            (json-object "type" "reasoning.text" "index" 0 "text" "éé" "signature" "signed"))
             (*openrouter-reasoning-detail-limit* 1)
             (*openrouter-reasoning-detail-byte-limit*
               (length (babel:string-to-octets (json-encode (vector expected)) :encoding ':utf-8))))
        (test-assert (typep (consume (list (json-object "reasoning_details" (vector first))
                                          (json-object "reasoning_details" (vector second))))
                            'provider-result)
                     "fragment count and repeated metadata do not consume the retained entry budget")
        (decf *openrouter-reasoning-detail-byte-limit*)
        (test-assert (rejected-p 'response-stream-limit-error (vector first) (vector second))
                     "the merged UTF-8 entry must fit the exact retained byte limit"))
      (dolist (type '("reasoning.text" "reasoning.summary"))
        (let* ((field                               (if (string= type "reasoning.text") "text" "summary"))
               (text                                (with-output-to-string (stream)
                                                      (dotimes (index 8)
                                                        (format stream "é水~C~C~%~C" #\" #\\ #\Tab))))
               (metadata-key                        (format nil "méta~C~C" #\" #\\))
               (fragments
                 (list (json-object "type" type field nil "signature" nil metadata-key nil)
                       (json-object "type" type field text "signature" "original"
                                    metadata-key (json-object "nested" (vector "é" *json-decoded-false* nil)))
                       (json-object "type" type field text "signature" "s" metadata-key nil "id" "late")
                       (json-object "type" type field text "signature" nil metadata-key *json-decoded-false*)
                       (json-object "type" type "signature" "final-signature")))
               (expected                            (json-object "type" type field (concatenate 'string text text text)
                                                                 "signature" "final-signature" metadata-key *json-decoded-false* "id" "late"))
               (*openrouter-reasoning-detail-limit* 1)
               (*openrouter-reasoning-detail-byte-limit*
                 (length (babel:string-to-octets (json-encode (vector expected)) :encoding ':utf-8)))
               (result                              (consume (mapcar (lambda (fragment) (json-object "reasoning_details" (vector fragment))) fragments)))
               (actual                              (json-get (first (provider-result-output-items result)) "reasoning_details")))
          (test-assert (equalp actual (vector expected))
                       "exact byte budgets include escaped text, new keys, replacement metadata and late signatures")
          (decf *openrouter-reasoning-detail-byte-limit*)
          (test-assert (apply #'rejected-p 'response-stream-limit-error (mapcar #'vector fragments))
                       "a one-byte overflow in late metadata fails before an item is emitted")))
      (dolist (malformed (list nil "not an array" (json-object) (vector detail-a 42)))
        (test-assert (rejected-p 'provider-protocol-error malformed)
                     "invalid detail arrays and elements fail before any provider item is emitted"))
      (let ((*openrouter-reasoning-detail-limit* 2))
        (test-assert (rejected-p 'response-stream-limit-error (vector detail-a) (vector detail-b detail-a))
                     "the object limit applies across SSE events"))
      (let* ((nested                                   (json-object "extra" (vector (json-object "string" "ééé"))))
             (bytes                                    (length (babel:string-to-octets (json-encode (vector nested nested)) :encoding ':utf-8)))
             (*openrouter-reasoning-detail-byte-limit* bytes))
        (test-assert (typep (consume (list (json-object "reasoning_details" (vector nested))
                                          (json-object "reasoning_details" (vector nested))))
                            'provider-result)
                     "a compact UTF-8 array that exactly fills the budget is accepted")
        (decf *openrouter-reasoning-detail-byte-limit*)
        (test-assert (rejected-p 'response-stream-limit-error (vector nested) (vector nested))
                     "the UTF-8 limit includes nested fields, multibyte text and array punctuation"))))
  nil)

(defun test-openrouter-chat-multiturn-reasoning ()
  "Test that streamed reasoning fragments replay as complete entries on each tool turn."
  (let ((provider (make-instance 'test-openrouter-chat-provider))
        (history  (list (json-object "role" "user" "content" "Check both cities."))))
    (labels ((detail (text &rest fields)
               "Return a fragment of the first reasoning entry."
               (apply #'json-object "type" "reasoning.text" "index" 0 "text" text fields))

             (consume (turn)
               "Consume a tool turn with mirrored text and a late reasoning signature."
               (let* ((id     (format nil "call-~D" turn))
                      (source
                        (with-output-to-string (stream)
                          (dolist (delta
                                   (list (json-object "reasoning" "Check " "reasoning_details"
                                                      (vector (detail "Check " "signature" nil)))
                                         (json-object "reasoning" "the city." "reasoning_details"
                                                      (vector (detail "the city.")))
                                         (json-object "reasoning_details"
                                                      (vector (detail "" "signature" (format nil "sig-~D" turn))))
                                         (json-object "reasoning_details"
                                                      (vector (json-object "type" "reasoning.encrypted" "index" 1
                                                                           "id" id "data" "opaque"))
                                                      "tool_calls"
                                                      (vector (json-object "index" 0 "id" id "type" "function"
                                                                           "function" (json-object "name" "weather"
                                                                                                   "arguments" "{}"))))))
                            (write-string
                             (test-sse-event-string
                              (openai-compatible-provider-tests--stream-event delta id)) stream))
                          (write-string
                           (test-sse-event-string
                            (openai-compatible-provider-tests--stream-event (json-object) id "tool_calls")) stream)
                          (format stream "data: [DONE]~%~%"))))
                 (provider-consume-stream provider (make-string-input-stream source) #'identity))))
      (dotimes (turn 2)
        (let* ((items (provider-result-output-items (consume turn)))
               (id    (format nil "call-~D" turn)))
          ;; Persist and restore the portable items before the next request.
          (setf history (append history (coerce (json-decode (json-encode (coerce items 'vector))) 'list)
                                (list (json-object "type" "function_call_output" "call_id" id "output" "18C"))))
          (let* ((wire       (provider-request-object provider (make-instance 'wire-request :model "m" :items history) #()))
                 (assistants (remove-if-not (lambda (message) (json-string= (json-get message "role") "assistant"))
                                            (coerce (json-get wire "messages") 'list))))
            (test-assert (= (length assistants) (1+ turn)) "each tool turn has its own assistant replay")
            (loop for assistant in assistants
                  for index from 0
                  for details = (json-get assistant "reasoning_details")
                  do (test-assert
                      (and (= (length details) 2)
                           (equal (json-get (aref details 0) "text") "Check the city.")
                           (equal (json-get (aref details 0) "signature") (format nil "sig-~D" index))
                           (equal (json-get (aref details 1) "data") "opaque")
                           (equal (json-get (aref details 1) "id") (format nil "call-~D" index))
                           (equal (json-get (aref (json-get assistant "tool_calls") 0) "id")
                                  (format nil "call-~D" index))
                           (equal (json-get assistant "reasoning_content") "Check the city."))
                      "merged reasoning and opaque entries accompany only their original tool call")))))))
  nil)

(defun test-compatible-responses ()
  "Test compatible Responses requests, streamed tool calls, replay and failures."
  (let* ((provider   (make-instance 'openai-compatible-responses-provider))
         (name       "run-name")
         (schema     (json-object "oneOf"
                                  (vector (json-object "type" "object" "properties"
                                                       (json-object "path" (json-object "type" "string"))))))
         (tool       (json-object "name" name "description" "Run" "parameters" schema))
         (namespaces (vector (json-object "type" "namespace" "name" "demo"
                                         "tools" (vector tool))))
         (history    (json-object "type" "function_call" "call_id" "call-1"
                                  "namespace" "demo" "name" name "arguments" "{}"))
         (projection (make-instance 'wire-request :model "model" :items (list history)))
         (request    (provider-request-object provider projection namespaces))
         (wire-tool  (aref (json-get request "tools") 0))
         (wire-input (aref (json-get request "input") 0)))
    (test-assert (eq (provider-wire-protocol provider) :responses-api)
                 "compatible Responses uses the Responses protocol")
    (test-assert (and (equal (json-get wire-tool "name") name)
                      (equal (json-get wire-input "name") name)
                      (not (nth-value 1 (gethash "namespace" wire-input))))
                 "declarations and history use the same compatible function name")
    (test-assert (and (equal (json-get (json-get wire-tool "parameters") "type") "object")
                      (json-get (json-get (json-get wire-tool "parameters") "properties") "path")
                      (json-get schema "oneOf"))
                 "the compatible schema is projected without mutating the original")
    (let* ((events nil)
           (source (concatenate
                    'string
                    (test-sse-event-string
                     (json-object "type" "response.output_text.delta" "delta" "hello"))
                    (test-sse-event-string
                     (json-object "type" "response.output_item.done" "item"
                                  (json-object "type" "function_call" "call_id" "call-1"
                                               "name" name "arguments" "{}")))
                    (test-sse-event-string
                     (json-object "type" "response.completed" "response"
                                  (json-object "id" "response-1" "usage"
                                               (json-object "input_tokens" 7))))))
           (result (provider-consume-stream provider (make-string-input-stream source)
                                            (lambda (event) (push event events))))
           (call   (first (provider-result-tool-calls result)))
           (replay (provider-wire-input-item provider call)))
      (test-assert (and (equal (json-get call "name") name)
                        (equal (json-get replay "name") name))
                   "streamed tool calls preserve their bare names on replay")
      (test-assert (and (equal (provider-result-response-id result) "response-1")
                        (= (json-get (provider-result-usage result) "input_tokens") 7)
                        (some (lambda (event) (typep event 'assistant-delta-event)) events)
                        (some (lambda (event) (typep event 'provider-completed-event)) events))
                   "Responses text, terminal event and usage are preserved"))
    (let* ((source  (test-sse-event-string
                     (json-object "type" "response.failed" "response"
                                  (json-object "error" (json-object "message" "failure")))))
           (failure (handler-case
                        (progn (provider-consume-stream provider (make-string-input-stream source)
                                                        #'identity)
                               nil)
                      (provider-error (condition) condition))))
      (test-assert (typep failure 'provider-error)
                   "a failed Responses stream signals a provider error")))
  nil)

(defun run-chat-tests ()
  "Run Chat Completions encoding and streamed terminal fixtures."
  (test-compatible-responses)
  (openai-compatible-provider-tests--object-parameters)
  (test-chat-tool-arguments)
  (test-chat-tool-object-fragments)
  (test-chat-tool-delta-indexes)
  (test-chat-content-references)
  (test-chat-native-thinking)
  (test-chat-reasoning-chunks)
  (test-openrouter-chat-reasoning-details)
  (test-openrouter-chat-multiturn-reasoning)
  (let ((provider (make-instance 'chat-completions-provider)))
    (let* ((call-a
            (json-object "type" "function_call" "call_id" "call-a" "namespace" "fs"
             "name" "read" "arguments" "{}"))
           (call-b
            (json-object "type" "function_call" "call_id" "call-b" "namespace" "fs"
             "name" "write" "arguments" "{}"))
           (tool-output
            (json-object "type" "function_call_output" "call_id" "call-a" "output"
             "done"))
           (reasoning-item
            (json-object "type" "reasoning_content" "content" "let me think"))
           (messages
            (openai-compatible--chat-input-messages
             (list reasoning-item call-a call-b tool-output))))
      (test-assert
       (and (= (length messages) 2)
            (string= (json-get (first messages) "role") "assistant")
            (= (length (json-get (first messages) "tool_calls")) 2))
       "multiple function calls share one Chat Completions assistant message")
      (test-assert
       (string= (json-get (first messages) "reasoning_content") "let me think")
       "captured thinking rides on the same round's tool-call message")
      (test-assert (clinker-transcript:family-private-item-p reasoning-item)
       "thinking items stay private to their producing family")
      (test-assert (string= (json-get (second messages) "role") "tool")
                   "Chat Completions tool results follow the grouped assistant message")
      (let ((boundary (json-object "type" "message" "role" "developer" "content" "Next task.")))
        (test-assert (notany (lambda (message) (json-get message "reasoning_content"))
                             (openai-compatible--chat-input-messages (list reasoning-item boundary call-a)))
                     "orphan reasoning does not cross a message boundary into a later call")))
    (let* ((user       (json-object "type" "message" "role" "user" "content" "start"))
           (call       (json-object "type" "function_call" "call_id" "call-c" "name" "read"
                        "arguments" "{}"))
           (output     (json-object "type" "function_call_output" "call_id" "call-c"
                        "output" "done"))
           (breakpoint (json-object "type" "ephemeral")))
      (flet ((request-messages (options)
               "Return the encoded messages of a fixed projection with OPTIONS."
               (json-get (provider-request-object
                          provider
                          (make-instance 'wire-request :model "m"
                                         :items               (list user call output)
                                         :prefix              (list "stable")
                                         :suffix              (list "temporary")
                                         :options             options)
                          #())
                         "messages")))
        (let ((marked (request-messages
                       (list :cache-breakpoint-fields
                             (list "cache_control" breakpoint))))
              (plain  (request-messages nil)))
          (test-assert
           (and (eq (json-get (aref (json-get (aref marked 0) "content") 0) "cache_control")
                    breakpoint)
                (eq (json-get (aref (json-get (aref marked 3) "content") 0) "cache_control")
                    breakpoint)
                (equal (json-get (aref (json-get (aref marked 3) "content") 0) "text") "done"))
           "the system message and the final durable history message carry the breakpoint")
          (test-assert
           (and (equal (json-get (aref marked 1) "content") "start")
                (equal (json-get (aref marked 4) "content") "temporary"))
           "earlier history and the trailing context stay unmarked")
          (test-assert
           (every (lambda (message)
                    (let ((content (json-get message "content")))
                      (or (null content) (stringp content))))
                  plain)
           "without breakpoint fields the request is unchanged"))
        (let* ((volatile-call   (json-object "type" "function_call" "call_id" "call-v"
                                             "name" "write" "arguments" "{}"))
               (volatile-output (json-object "type" "function_call_output"
                                             "call_id" "call-v" "output" "blocked"))
               (marked          (request-messages
                                 (list :cache-breakpoint-fields (list "cache_control" breakpoint)
                                       :ephemeral-items         (list volatile-call volatile-output)))))
          (test-assert
           (and (= (length marked) 7)
                (eq (json-get (aref (json-get (aref marked 3) "content") 0) "cache_control")
                    breakpoint)
                (equal (json-get (aref (json-get (aref marked 4) "tool_calls") 0) "id")
                       "call-v")
                (equal (json-get (aref marked 5) "content") "blocked")
                (equal (json-get (aref marked 6) "content") "temporary"))
           "one-response exchanges follow the breakpoint at the end of durable history"))
        (let ((marked (request-messages
                       (list :cache-breakpoint-fields (list "cache_control" breakpoint)
                             :shared-items
                             (list (json-object "type" "message" "role" "user"
                                                "content" "views"))))))
          (test-assert
           (and (= (length marked) 6)
                (eq (json-get (aref (json-get (aref marked 1) "content") 0) "cache_control")
                    breakpoint)
                (equal (json-get (aref (json-get (aref marked 1) "content") 0) "text") "views")
                (equal (json-get (aref marked 2) "content") "start")
                (eq (json-get (aref (json-get (aref marked 4) "content") 0) "cache_control")
                    breakpoint))
           "shared items precede the history and end at their own breakpoint"))))
    (openai-compatible-provider-tests--terminal-semantics provider)
    (openai-compatible-provider-tests--sse-framing provider)
    (let* ((text-event
            (openai-compatible-provider-tests--stream-event
             (json-object "content" "hello") "chat-test"))
           (reasoning-event
            (openai-compatible-provider-tests--stream-event
             (json-object "reasoning_content" "pondering") "chat-test"))
           (first-tool
            (json-object "index" 0 "id" "call-test" "function"
             (json-object "name" "read" "arguments" "{\"path\":")))
           (second-tool
            (json-object "index" 0 "function" (json-object "arguments" "\"x\"}")))
           (first-tool-event
            (openai-compatible-provider-tests--stream-event
             (json-object "tool_calls" (json-array first-tool)) "chat-test"))
           (second-tool-event
            (openai-compatible-provider-tests--stream-event
             (json-object "tool_calls" (json-array second-tool)) "chat-test"))
           (usage
            (json-object "prompt_tokens" 7 "completion_tokens" 3 "total_tokens" 10))
           (finish-event
            (openai-compatible-provider-tests--stream-event (json-object) "chat-test"
             "tool_calls"))
           (usage-event
            (json-object "id" "chat-test" "choices" (json-array) "usage" usage))
           (source
            (concatenate 'string (format nil "data:~%~%")
                         (test-sse-event-string reasoning-event)
                         (test-sse-event-string text-event)
                         (test-sse-event-string first-tool-event)
                         (test-sse-event-string second-tool-event)
                         (test-sse-event-string finish-event)
                         (test-sse-event-string usage-event)
                         (format nil "data: [DONE]~%~%")))
           (events nil)
           (result
            (provider-consume-stream provider (make-string-input-stream source)
                                     (lambda (event) (push event events))))
           (call   (first (provider-result-tool-calls result))))
      (test-assert
       (and (string= (provider-result-response-id result) "chat-test")
            (eq (provider-result-turn-completion result) ':continue)
            (= (length (provider-result-output-items result)) 3)
            (= (json-get (provider-result-usage result) "prompt_tokens") 7)
            (= (json-get (provider-result-usage result) "completion_tokens") 3))
       "Chat Completions streams produce usage-aware continuing results")
      (test-assert
       (let ((item (first (provider-result-output-items result))))
         (and (clinker-transcript:chat-reasoning-item-p item)
              (string= (json-get item "content") "pondering")))
       "streamed thinking persists as the leading reasoning item")
      (test-assert
       (and call (string= (json-get call "name") "read")
            (string= (json-get call "arguments") "{\"path\":\"x\"}"))
       "fragmented Chat Completions tool calls preserve their bare name")
      (dolist (reasoning '("pondering" nil))
        (let* ((output   (json-object "type" "function_call_output" "call_id" "call-test" "output" "done"))
               (history  (provider-result-output-items result))
               (items    (append (if reasoning history (rest history)) (list output)))
               (request  (make-instance 'wire-request :model "m" :items items))
               (messages (json-get (provider-request-object provider request #()) "messages"))
               (answer   (aref messages 1)))
          (test-assert (and (= (length messages) 3)
                            (equal (json-get answer "role") "assistant")
                            (equal (json-get answer "reasoning_content") reasoning)
                            (equal (json-get (aref (json-get answer "content") 0) "text") "hello")
                            (equal (json-get (aref (json-get answer "tool_calls") 0) "id") "call-test")
                            (equal (json-get (aref messages 2) "tool_call_id") "call-test"))
                       "The text and call replay as one assistant message with or without reasoning.")))
      (test-assert
       (and (find-if (lambda (event) (typep event 'assistant-delta-event)) events)
            (find-if (lambda (event) (typep event 'provider-completed-event)) events))
       "Chat Completions streams emit assistant and completion events")
      (test-assert
       (handler-case
        (progn
         (provider-consume-stream provider
                                  (make-string-input-stream
                                   (test-sse-event-string text-event))
                                  #'identity)
         nil)
        (response-stream-error nil t))
       "truncated Chat Completions streams remain retryable failures"))
    (test-assert
     (handler-case
      (progn
       (provider-consume-stream provider
                                (make-string-input-stream (format nil "data: {~%~%"))
                                #'identity)
       nil)
      (provider-protocol-error (condition)
       (not (typep condition 'provider-retryable-error))))
     "malformed Chat Completions events are terminal protocol failures")
    (let* ((tool-event
            (openai-compatible-provider-tests--stream-event
             (json-object "tool_calls"
              (json-array
               (json-object "index" 0 "id" "call-empty" "function"
                 (json-object "name" "read"))))
             "chat-empty"))
           (finish-event
            (openai-compatible-provider-tests--stream-event (json-object) "chat-empty"
             "tool_calls"))
           (result
            (provider-consume-stream provider
                                     (make-string-input-stream
                                      (concatenate 'string
                                                   (test-sse-event-string tool-event)
                                                   (test-sse-event-string finish-event)
                                                   (format nil "data: [DONE]~%~%")))
                                     #'identity))
           (call (first (provider-result-tool-calls result))))
      (test-assert (and call (string= (json-get call "arguments") "{}"))
       "empty Chat Completions tool arguments normalize to an object"))
    (dolist
        (case
         (list
          (list "missing call id"
                (json-object "index" 0 "function"
                 (json-object "name" "read" "arguments" "{}")))
          (list "missing function name"
                (json-object "index" 0 "id" "call-missing-name" "function"
                 (json-object "arguments" "{}")))))
      (let* ((tool-event
              (openai-compatible-provider-tests--stream-event
               (json-object "tool_calls" (json-array (second case)))
               "chat-incomplete"))
             (finish-event
              (openai-compatible-provider-tests--stream-event (json-object)
               "chat-incomplete" "tool_calls"))
             (source
              (concatenate 'string (test-sse-event-string tool-event)
                           (test-sse-event-string finish-event)
                           (format nil "data: [DONE]~%~%"))))
        (test-assert
         (handler-case
          (progn
           (provider-consume-stream provider (make-string-input-stream source)
                                    #'identity)
           nil)
          (provider-protocol-error (condition)
           (not (typep condition 'provider-retryable-error))))
         (format nil "Chat Completions rejects ~A as a terminal protocol failure"
                 (first case)))))
    (dolist
        (item
         (list (json-object "type" 17 "role" "assistant")
               (json-object "type" "message" "role" 17)
               (json-object "type" 17 "summary" (json-array))))
      (test-assert
       (and (null (response-item-assistant-text item))
            (null (response-item-reasoning-summary item))
            (not (clinker-transcript:function-call-item-p item)))
       "non-string response discriminators are ignored safely"))
    (let* ((malformed-event
            (openai-compatible-provider-tests--stream-event
             (json-object "content" 17 "tool_calls"
              (json-array
               (json-object "index" 0 "id" 17 "function"
                (json-object "name" 17 "arguments" 17))))
             "chat-malformed"))
           (finish-event
            (openai-compatible-provider-tests--stream-event (json-object)
             "chat-malformed" "stop"))
           (source
            (concatenate 'string (test-sse-event-string malformed-event)
                         (test-sse-event-string finish-event)
                         (format nil "data: [DONE]~%~%"))))
      (test-assert
       (handler-case
        (progn
         (provider-consume-stream provider (make-string-input-stream source)
                                  #'identity)
         nil)
        (provider-protocol-error (condition)
         (not (typep condition 'provider-retryable-error))))
       "malformed tool fields become terminal protocol failures"))))
