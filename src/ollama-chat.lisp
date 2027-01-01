(in-package #:cl-llm-provider-api)

;;;; -- Native Ollama Chat Projection --

(defmethod provider-wire-tools ((provider ollama-cloud-provider) (tools vector))
  "Flatten tool namespaces and omit unsupported strict-output flags."
  (declare (ignore provider))
  (map 'vector (lambda (tool)
                 (let* ((copy     (json-object-copy tool))
                        (function (json-object-copy (json-get tool "function"))))
                   (remhash "strict" function)
                   (setf (gethash "function" copy) function)
                   copy))
       (openai-compatible--wire-tools tools)))

(defun ollama--image-data (part)
  "Return the bare base64 data of input_image PART, the only image form Ollama takes."
  (let* ((url    (json-get part "image_url"))
         (marker (and (stringp url) (uiop:string-prefix-p "data:" url) (search ";base64," url)))
         (data   (and marker (subseq url (+ marker (length ";base64,"))))))
    (unless (non-empty-string-p data)
      (error 'configuration-error :message "Ollama can only receive images given as base64 data URLs."))
    data))

(defun ollama--content (content)
  "Return the text and the list of base64 images of portable CONTENT.

Signal a CONFIGURATION-ERROR for any other modality instead of discarding it."
  (flet ((unsupported ()
           (error 'configuration-error :message "Unsupported Ollama message content.")))
    (cond ((null content)
           (values "" nil))
          ((stringp content)
           (values content nil))
          ((vectorp content)
           (loop for part across content
                 for type = (and (hash-table-p part) (json-get part "type"))
                 if (json-string= type "input_image")
                   collect (ollama--image-data part) into images
                 else if (and (json-string-member-p type '("input_text" "output_text" "text" "refusal"))
                              (stringp (json-get part "text")))
                   collect (json-get part "text") into texts
                 else do (unsupported)
                 finally (return (values (format nil "~{~A~}" texts) images))))
          (t
           (unsupported)))))

(defun ollama--add-content (message content)
  "Append portable CONTENT to the text and images of native MESSAGE and return MESSAGE."
  (multiple-value-bind (text images) (ollama--content content)
    (setf (gethash "content" message)
          (concatenate 'string (json-get message "content") text))
    (when images
      (setf (gethash "images" message)
            (concatenate 'vector (json-get message "images") images)))
    message))

(defun ollama--arguments (arguments)
  "Return a detached native argument object, refusing non-object tool arguments."
  (let ((object (if (stringp arguments) (json-decode arguments) arguments)))
    (unless (hash-table-p object)
      (error 'configuration-error :message "Ollama tool arguments must be JSON objects."))
    (json-object-copy object)))

(defun ollama--input-messages (items)
  "Project portable ITEMS preserving thinking, content, parallel calls and every reply."
  (let ((messages nil) (assistant nil) (calls nil)
        (call-names (make-hash-table :test #'equal)))
    (labels ((pending ()
               (or assistant (setf assistant (json-object "role" "assistant" "content" ""))))

             (flush ()
               (when assistant
                 (when calls (setf (gethash "tool_calls" assistant) (coerce (nreverse calls) 'vector)))
                 (push assistant messages))
               (setf assistant nil calls nil)))
      (dolist (item items)
        (when (hash-table-p item)
          (let ((type (json-get item "type")))
            (cond
              ((json-string= type "reasoning_content")
               (let ((thinking (or (json-get item "ollama_thinking") (json-get item "content"))))
                 (when (stringp thinking)
                   (setf (gethash "thinking" (pending))
                         (concatenate 'string (or (json-get (pending) "thinking") "") thinking)))))
              ((json-string= type "message")
               (let ((role (json-get item "role")) (content (json-get item "content")))
                 (if (equal role "assistant")
                     (ollama--add-content (pending) content)
                     (progn
                       (flush)
                       (unless (member role '("user" "developer" "system") :test #'equal)
                         (error 'configuration-error :message "Unsupported Ollama message role."))
                       (push (ollama--add-content
                              (json-object "role" (if (equal role "developer") "system" role)) content)
                             messages)))))
              ((json-string= type "function_call")
               (let ((name       (json-get item "name"))
                     (identifier (json-get item "call_id")))
                 (unless (and (non-empty-string-p name) (non-empty-string-p identifier))
                   (error 'configuration-error :message "Incomplete Ollama tool call history."))
                 (pending)
                 (setf (gethash identifier call-names) name)
                 (push (json-object "function"
                                    (json-object "name" name "arguments"
                                                 (ollama--arguments (json-get item "arguments")))) calls)))
              ((json-string= type "function_call_output")
               (flush)
               (let ((name (gethash (json-get item "call_id") call-names)))
                 (unless name
                   (error 'configuration-error :message "Ollama tool reply has no preceding tool call."))
                 (push (ollama--add-content (json-object "role" "tool" "tool_name" name)
                                            (json-get item "output"))
                       messages)))
              (t
               (error 'configuration-error :message "Unsupported Ollama transcript item."))))))
      (flush))
    (nreverse messages)))

(defmethod provider-request-object ((provider ollama-cloud-provider) (projection wire-request) (tools vector)
                                    &key goal-context compaction-p)
  "Encode a native streaming request using flattened TOOLS and explicit :THINK."
  (declare (ignore provider goal-context compaction-p))
  (let* ((options (wire-request-options projection))
         (choice  (getf options :tool-choice ':auto))
         (suffix  (remove-if-not #'non-empty-string-p (wire-request-suffix projection)))
         (messages
           (append (when (wire-request-prefix projection)
                     (list (json-object "role" "system" "content"
                                        (format nil "~{~A~^~%~%~}" (wire-request-prefix projection)))))
                   (ollama--input-messages
                    (append (getf options :shared-items) (wire-request-items projection)
                            (getf options :ephemeral-items)))
                   (when suffix
                     (list (json-object "role" "user" "content" (format nil "~{~A~^~%~%~}" suffix))))))
         (request (json-object "model" (wire-request-model projection)
                               "messages" (coerce messages 'vector) "stream" t)))
    (when (or (getf options :format) (getf options :response-format) (getf options :output-schema))
      (error 'configuration-error :message "Ollama Cloud does not support structured output."))
    (unless (member choice '(:auto :none))
      (error 'configuration-error :message "Ollama does not support forced tool choice."))
    (when (and (not (eq choice ':none)) (plusp (length tools)))
      (setf (gethash "tools" request) tools))
    (when (member :think options)
      (let ((think (getf options :think)))
        (unless (or (member think '(t nil :json-false)) (non-empty-string-p think))
          (error 'configuration-error :message "Invalid Ollama thinking control."))
        (setf (gethash "think" request) (or think *json-decoded-false*))))
    (when (getf options :maximum-output-tokens)
      (let ((limit (getf options :maximum-output-tokens)))
        (unless (typep limit '(integer 1))
          (error 'configuration-error :message "Ollama output limit must be positive."))
        (setf (gethash "options" request) (json-object "num_predict" limit))))
    (values request (if suffix 1 0))))

(defmethod provider-output-ceiling-p ((provider ollama-cloud-provider))
  "Advertise native num_predict output ceilings."
  (declare (ignore provider))
  t)

(defmethod provider-request-output-paths ((provider ollama-cloud-provider))
  "Declare the native generation limit used for encoded ceiling reads and writes."
  (declare (ignore provider))
  '(("options" "num_predict")))

(defmethod provider-request-context-body ((provider ollama-cloud-provider) (request hash-table))
  "Exclude the native output limit from measured-input comparison."
  (request-analysis--context-body provider request))

(defmethod request-analysis--image-string-p ((provider ollama-cloud-provider) path)
  "Recognize the base64 strings in the images array of a native message."
  (declare (ignore provider))
  (and (equal (second path) "images")
       (request-analysis--content-image-location-p path "messages" "images")))


;;;; -- Native NDJSON Consumption --

(defun ollama--read-event (stream headers)
  "Read one bounded native JSON line without treating NDJSON as SSE."
  (let ((line
          (handler-case
              (provider--read-stream-line stream)
            (provider-error (condition) (error condition))
            (error () (provider--signal-stream-interruption headers "The Ollama stream could not be read.")))))
    (when (eq line *sse-end-of-stream*)
      (provider--signal-stream-interruption headers "The Ollama stream ended before done:true."))
    (handler-case
        (let ((event (provider--sanitize-wire-value (json-decode line))))
          (unless (hash-table-p event)
            (provider--signal-stream-protocol-failure headers "Ollama NDJSON must contain objects."))
          event)
      (provider-api-error ()
        (provider--signal-stream-protocol-failure headers "Malformed Ollama NDJSON.")))))

(defun ollama--usage (event)
  "Map reported native counters without inventing absent usage or cost."
  (let ((usage (json-object)))
    (loop for (native portable) in '(("prompt_eval_count" "input_tokens") ("eval_count" "output_tokens"))
          for value = (json-get event native)
          when (typep value '(integer 0)) do (setf (gethash portable usage) value))
    (when (and (nth-value 1 (gethash "input_tokens" usage))
               (nth-value 1 (gethash "output_tokens" usage)))
      (setf (gethash "total_tokens" usage) (+ (gethash "input_tokens" usage) (gethash "output_tokens" usage))))
    (when (plusp (hash-table-count usage)) usage)))

(defun ollama--stream-call (call headers)
  "Validate one native complete tool CALL and return a detached object."
  (let* ((function  (and (hash-table-p call) (json-get call "function")))
         (name      (and (hash-table-p function) (json-get function "name")))
         (arguments (and (hash-table-p function) (json-get function "arguments"))))
    (unless (and (non-empty-string-p name) (hash-table-p arguments))
      (provider--signal-stream-protocol-failure headers "Malformed Ollama tool call; arguments must be objects."))
    (json-object "function" (json-object "name" name "arguments" (json-object-copy arguments)))))

(defun ollama--json-equal-p (left right)
  "Compare finite decoded JSON call trees without folding string case."
  (cond
    ((stringp left)
     (and (stringp right) (string= left right)))
    ((hash-table-p left)
     (and (hash-table-p right) (= (hash-table-count left) (hash-table-count right))
          (loop for key being the hash-keys of left using (hash-value value)
                always (multiple-value-bind (other present-p) (gethash key right)
                         (and present-p (ollama--json-equal-p value other))))))
    ((vectorp left)
     (and (vectorp right) (not (stringp right)) (= (length left) (length right))
          (every #'ollama--json-equal-p left right)))
    ((numberp left)
     (and (numberp right) (= left right)))
    (t
     (eql left right))))

(defmethod provider-consume-stream ((provider ollama-cloud-provider) stream event-callback &key headers)
  "Consume native NDJSON, requiring done:true and rejecting errors after HTTP 200."
  (let ((event-callback (or event-callback (constantly nil)))
        (text (make-string-output-stream)) (thinking (make-string-output-stream))
        (calls nil) (indexed (make-hash-table)) (usage nil)
        (metadata (make-instance 'provider-response-metadata)) (finish nil)
        (identifier     (symbol-name (gensym "OLLAMA-CALL-"))))
    (loop
      for event = (ollama--read-event stream headers)
      do (when (nth-value 1 (gethash "error" event))
           (error 'provider-error :message
                  (format nil "Ollama stream failed: ~A" (bounded-string (json-get event "error") :limit 1000))
                  :status 200 :request-id (provider--response-request-id headers)))
         (let ((event-usage (ollama--usage event)))
           (when event-usage (setf usage event-usage))
           (setf metadata (provider--observe-response-metadata
                           provider metadata event-callback :model (json-get event "model")
                           :usage usage :finish-reason (json-get event "done_reason"))))
         (multiple-value-bind (message present-p) (gethash "message" event)
           (when present-p
             (unless (and (hash-table-p message) (equal (json-get message "role") "assistant"))
               (provider--signal-stream-protocol-failure headers "Malformed Ollama assistant message."))
             (dolist (field '("content" "thinking"))
               (multiple-value-bind (value present-p) (gethash field message)
                 (when present-p
                   (unless (stringp value)
                     (provider--signal-stream-protocol-failure headers "Malformed Ollama text delta."))
                   (when (plusp (length value))
                     (write-string value (if (string= field "content") text thinking))
                     (funcall event-callback
                              (make-instance (if (string= field "content") 'assistant-delta-event 'reasoning-delta-event)
                                             :text value))))))
             (multiple-value-bind (tool-calls present-p) (gethash "tool_calls" message)
               (when present-p
                 (unless (and (vectorp tool-calls) (not (stringp tool-calls)))
                   (provider--signal-stream-protocol-failure headers "Malformed Ollama tool call array."))
                 (loop for call across tool-calls
                       for normalized = (ollama--stream-call call headers)
                       for function = (json-get call "function")
                       for index = (json-get function "index")
                       do (if (typep index '(integer 0))
                              (let ((previous (gethash index indexed)))
                                (if previous
                                    (unless (ollama--json-equal-p previous normalized)
                                      (provider--signal-stream-protocol-failure headers "Conflicting Ollama tool call index."))
                                    (progn (setf (gethash index indexed) normalized) (push normalized calls))))
                              (push normalized calls))
                          (funcall event-callback (make-instance 'generation-progress-event)))))))
         (let ((done (gethash "done" event)))
           (unless (member done '(t :json-false))
             (provider--signal-stream-protocol-failure headers "Ollama event lacks a boolean done field."))
           (when (eq done t)
              (multiple-value-bind (reason present-p) (gethash "done_reason" event)
                (when (and present-p (not (stringp reason)))
                  (provider--signal-invalid-terminal-reason reason headers))
                (setf finish reason))
              (return))))
    (when (equal finish "length")
      (provider--signal-incomplete-terminal finish headers))
    (let ((items nil) (tool-items nil)
          (reasoning (get-output-stream-string thinking)) (content (get-output-stream-string text)))
      (when (plusp (length reasoning))
        (push (json-object "type" "reasoning_content" "content" reasoning "ollama_thinking" reasoning) items))
      (when (plusp (length content))
        (push (json-object "type" "message" "role" "assistant" "content"
                           (vector (json-object "type" "output_text" "text" content))) items))
      (loop for call in (nreverse calls) for index from 0
            for function = (json-get call "function")
            do (let ((item (json-object "type" "function_call" "call_id" (format nil "~A-~D" identifier index)
                                       "name" (json-get function "name") "arguments"
                                       (json-encode (json-get function "arguments")) "status" "completed")))
                 (push item tool-items)
                 (push item items)))
      (setf items (nreverse items) tool-items (nreverse tool-items))
      (dolist (item items) (funcall event-callback (make-instance 'provider-item-event :item item)))
      (let ((turn (cond (tool-items
                         ':continue)
                        ((equal finish "stop")
                         ':end)
                        (t
                         ':unspecified))))
        (funcall event-callback (make-instance 'provider-completed-event :usage usage :metadata metadata :turn-completion turn))
        (make-instance 'provider-result :output-items items :tool-calls tool-items :usage usage
                                       :metadata metadata :turn-completion turn)))))
