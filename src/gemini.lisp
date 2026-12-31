(in-package #:cl-llm-provider-api)

;;;; -- Gemini GenerateContent Wire Protocol --

(defclass gemini-generate-content-provider (model-provider)
  ()
  (:documentation "A streaming Gemini GenerateContent client over projected request data."))

(defgeneric provider-gemini-stream-response (provider event)
  (:documentation
   "Return the GenerateContent response carried by stream EVENT and its response identifier.

Hosts that wrap each response in an envelope, as Gemini Code Assist does,
specialize this to unwrap it."))

(defmethod provider-gemini-stream-response
    ((provider gemini-generate-content-provider) event)
  "Read a plain GenerateContent stream EVENT as the response itself."
  (declare (ignore provider))
  (values event (json-get event "responseId")))

(defmethod provider-wire-protocol ((provider gemini-generate-content-provider))
  "Identify the Gemini GenerateContent wire protocol."
  (declare (ignore provider))
  ':gemini-generate-content)

(defmethod provider-output-ceiling-p ((provider gemini-generate-content-provider))
  "GenerateContent's generationConfig accepts maxOutputTokens."
  (declare (ignore provider))
  t)

(defmethod provider-retryable-status-p
    ((provider gemini-generate-content-provider) (status integer) headers)
  "Retry Google's cancelled status and every server error as transient."
  (or (call-next-method)
      (= status 499)
      (<= 500 status 599)))

(defmethod provider-wire-tools
    ((provider gemini-generate-content-provider) (tool-namespaces vector))
  "Flatten projected tool namespaces into Gemini function declarations."
  (declare (ignore provider))
  (gemini--function-declarations tool-namespaces))

(defmethod provider-request-object
    ((provider gemini-generate-content-provider) (projection wire-request) (tools vector)
     &key goal-context compaction-p)
  "Encode projected contents, instruction texts, declarations, and generation options.

PREFIX texts form the systemInstruction, history ITEMS become contents, and
SUFFIX texts trail them as one user content. TOOLS is the result of
PROVIDER-WIRE-TOOLS. Options are :MAXIMUM-OUTPUT-TOKENS, :INCLUDE-THOUGHTS-P,
:REASONING-EFFORT, :THINKING-LEVEL, :THINKING-BUDGET, :TOOL-CHOICE and
:FAILED-OUTPUT-P, a function of one function-call output item;
where it returns true, the function response holds the output under error.
Return the request and 1 when a trailing suffix content follows the history,
else 0."
  (declare (ignore goal-context compaction-p))
  (let* ((options    (wire-request-options projection))
         (contents   (gemini--contents (wire-request-items projection)
                                       :model           (wire-request-model projection)
                                       :failed-output-p (getf options :failed-output-p)))
         (trailing   (gemini--text-content (wire-request-suffix projection)))
         (system     (gemini--text-content (wire-request-prefix projection)))
         (request    (json-object "contents" (if trailing
                                                  (concatenate 'vector contents (vector trailing))
                                                  contents)))
         (generation (json-object)))
    (when system
      (setf (gethash "systemInstruction" request) system))
    (when (plusp (length tools))
      (setf (gethash "tools" request)
            (json-array (json-object "functionDeclarations" (map 'vector #'json-object-copy tools))))
      (let ((forced (wire-request-forced-tool projection)))
        (cond
          (forced
           (setf (gethash "toolConfig" request)
                 (json-object "functionCallingConfig"
                              (json-object "mode" "ANY"
                                           "allowedFunctionNames" (json-array forced)))))
          ((string= (wire-request-tool-choice projection) "none")
           (setf (gethash "toolConfig" request)
                 (json-object "functionCallingConfig" (json-object "mode" "NONE")))))))
    (when (getf options :maximum-output-tokens)
      (setf (gethash "maxOutputTokens" generation) (getf options :maximum-output-tokens)))
    (let ((thinking (gemini--thinking-config (wire-request-model projection) options)))
      (when thinking (setf (gethash "thinkingConfig" generation) thinking)))
    (when (plusp (hash-table-count generation))
      (setf (gethash "generationConfig" request) generation))
    (values request (if trailing 1 0))))

(defun gemini--thinking-config (model options)
  "Return Gemini reasoning depth and summary controls for MODEL from OPTIONS.

Gemini 2.5 uses token budgets; later models use thinking levels. Explicit
:THINKING-LEVEL or :THINKING-BUDGET overrides the portable :REASONING-EFFORT."
  (let* ((effort    (getf options :reasoning-effort))
         (level     (getf options :thinking-level))
         (budget    (getf options :thinking-budget))
         (model-id  (string-downcase (subseq model (1+ (or (position #\/ model :from-end t) -1)))))
         (legacy-p  (uiop:string-prefix-p "gemini-2.5-" model-id))
         (pro-p     (member "pro" (uiop:split-string model-id :separator "-") :test #'equal))
         (summary-p (loop for tail on options by #'cddr
                          thereis (eq (first tail) ':include-thoughts-p))))
    (when (and level budget)
      (error 'provider-api-error :message "Choose a Gemini thinking level or budget, not both."))
    (when (and effort (not (or level budget)))
      (unless (and (stringp effort)
                   (member effort '("none" "off" "minimal" "low" "medium" "high" "max" "xhigh" "auto" "on")
                           :test #'string-equal))
        (error 'provider-api-error :message "Unknown Gemini reasoning effort."))
      (if legacy-p
          (setf budget (cond
                         ((member effort '("none" "off") :test #'string-equal)
                          (if pro-p 128 0))
                         ((string-equal effort "minimal")
                          (if pro-p 128 512))
                         ((string-equal effort "low")
                          1024)
                         ((string-equal effort "medium")
                          8192)
                         ((string-equal effort "high")
                          16384)
                         ((member effort '("max" "xhigh") :test #'string-equal)
                          (if pro-p 32768 24576))
                         (t
                          -1)))
          (setf level (cond
                        ((member effort '("none" "off" "minimal") :test #'string-equal)
                         (if pro-p "LOW" "MINIMAL"))
                        ((and (uiop:string-prefix-p "gemini-3-pro" model-id)
                              (string-equal effort "medium"))
                         "HIGH")
                        ((member effort '("max" "xhigh" "on" "auto") :test #'string-equal)
                         "HIGH")
                        (t
                         (string-upcase effort))))))
    (when (or level budget summary-p)
      (let ((thinking (json-object)))
        (when level (setf (gethash "thinkingLevel" thinking) (string-upcase level)))
        (when budget (setf (gethash "thinkingBudget" thinking) budget))
        (when summary-p
          (setf (gethash "includeThoughts" thinking)
                (if (getf options :include-thoughts-p) t *json-decoded-false*)))
        thinking))))

(defmethod provider-consume-stream
    ((provider gemini-generate-content-provider) stream event-callback &key headers)
  "Consume a GenerateContent SSE stream into a provider result.

Thought text streams as reasoning deltas and other text as assistant deltas.
STOP completes the response; MAX_TOKENS and MODEL_CONTEXT_WINDOW_EXCEEDED
signal an incomplete response, any other finish reason a protocol error, and an
error object the typed failure it describes. A stream that ends before a finish
reason is a retryable interruption."
  (let ((response-id nil)
        (metadata    (make-instance 'provider-response-metadata))
        (usage       nil)
        (parts       nil)
        (completed-p nil))
    (loop until completed-p
          for data = (provider--read-sse-data stream headers)
          do (cond
               ((eq data *sse-end-of-stream*)
                (provider--signal-stream-interruption
                 headers "The provider stream closed before a validated finish reason."))
               ((string= data "[DONE]")
                (provider--signal-stream-interruption
                 headers "The provider stream ended before a validated finish reason."))
               (t
                (let ((event (provider--decode-sse-data data headers)))
                  (when (json-object-p event)
                    (when (json-object-p (json-get event "error"))
                      (provider--signal-event-failure event :type "error" :data data
                                                            :headers     headers
                                                            :response-id response-id))
                    (multiple-value-bind (response event-response-id)
                        (provider-gemini-stream-response provider event)
                      (when (non-empty-string-p event-response-id)
                        (setf response-id event-response-id))
                      (when (json-object-p response)
                        (let ((event-usage (json-get response "usageMetadata")))
                          (when (json-object-p event-usage)
                            (setf usage (gemini--usage event-usage)))
                          (setf metadata
                                (provider--observe-response-metadata
                                 provider metadata event-callback
                                 :model (json-get response "modelVersion")
                                 :usage event-usage :portable-usage usage)))
                        (let ((candidates (json-get response "candidates")))
                          (when (vectorp candidates)
                            (loop for candidate across candidates
                                  when (json-object-p candidate)
                                  do (setf metadata
                                           (provider--observe-response-metadata
                                            provider metadata event-callback
                                            :finish-reason (json-get candidate "finishReason")))
                                     (when (gemini--candidate-finished-p
                                              (json-get candidate "finishReason")
                                              headers response-id)
                                         (setf completed-p t))
                                     (dolist (part (gemini--candidate-parts candidate))
                                       (push part parts)
                                       (let ((text (json-get part "text")))
                                         (when (stringp text)
                                           (funcall event-callback
                                                    (if (json-get part "thought")
                                                        (make-instance 'reasoning-delta-event :text text)
                                                        (make-instance 'assistant-delta-event :text text))))))))))))))))
    (let ((items (gemini--output-items provider (nreverse parts) headers)))
      (gemini--finish-result
       :response-id    response-id
       :usage          usage
       :metadata       metadata
       :items          items
       :calls          (remove-if-not #'clinker-transcript:function-call-item-p items)
       :event-callback event-callback))))

(defun gemini--signal-request-conversion-failure (message)
  "Signal a terminal Gemini request conversion failure described by MESSAGE."
  (error 'provider-error
         :message     message
         :status      nil
         :code        "unsupported_content"
         :request-id  nil
         :response-id nil
         :response    nil))

(defun gemini--decoded-object (value)
  "Return VALUE when it is a JSON object or a string encoding one, otherwise NIL."
  (cond
    ((json-object-p value)
     value)
    ((stringp value)
     (let ((decoded (handler-case (json-decode value)
                      (error ()
                        nil))))
       (and (json-object-p decoded) decoded)))
    (t
     nil)))

(defun gemini--call-arguments (arguments)
  "Return call ARGUMENTS as Gemini args, wrapping a non-object string under value."
  (or (gemini--decoded-object arguments)
      (if (stringp arguments)
          (json-object "value" arguments)
          (json-object))))

(defun gemini--function-response (output &key failed-p)
  "Return tool OUTPUT as a Gemini functionResponse response object.

With FAILED-P the object holds OUTPUT under error, the key Gemini reads as the
details of a failed call."
  (if failed-p
      (json-object "error" output)
      (or (gemini--decoded-object output)
          (json-object "output" output))))

(defun gemini--image-part (part)
  "Translate one portable input_image PART into a Gemini inlineData part.

Gemini takes an image inline as its MIME type and base64 data, which the
portable data URL carries. Any other image cannot be sent and signals a
terminal PROVIDER-ERROR instead of being dropped from the request."
  (let* ((image-url (json-get part "image_url"))
         (url       (if (json-object-p image-url) (json-get image-url "url") image-url))
         (marker    (and (stringp url) (search ";base64," url))))
    (unless (and marker
                 (eql 0 (search "data:" url))
                 (> marker (length "data:")))
      (gemini--signal-request-conversion-failure
       "Gemini can only receive images given as base64 data URLs."))
    (json-object "inlineData"
                 (json-object "mimeType" (subseq url (length "data:") marker)
                              "data" (subseq url (+ marker (length ";base64,")))))))

(defun gemini--message-parts (content)
  "Translate portable message CONTENT into Gemini text and inline image parts."
  (coerce
   (cond
     ((stringp content)
      (list (json-object "text" content)))
     ((vectorp content)
      (loop for part across content
            when (json-object-p part)
              append (let ((type (json-get part "type"))
                           (text (json-get part "text")))
                       (cond
                         ((json-string= type "input_image")
                          (list (gemini--image-part part)))
                         ((and (stringp text)
                               (or (plusp (length text))
                                   (json-string-member-p type '("input_text" "output_text"))))
                          (list (json-object "text" text)))
                         (t
                          nil)))))
     (t
      (list (json-object "text" (bounded-string content :limit 2000)))))
   'vector))

(defun gemini--contents (items &key model failed-output-p)
  "Translate portable conversation ITEMS into Gemini contents.

Function responses carry the name of the call they answer, found by call_id.
FAILED-OUTPUT-P, when given, is called with each function-call output item and
returns true for the result of a failed tool call."
  (let ((contents   nil)
        (call-names (make-hash-table :test #'equal)))
    (dolist (item items)
      (when (json-object-p item)
        (let ((type (json-get item "type")))
          (cond
            ((and (json-get item "gemini_parts")
                  (non-empty-string-p model)
                  (equal model (json-get item "gemini_model")))
             (when (clinker-transcript:function-call-item-p item)
               (setf (gethash (json-get item "call_id") call-names)
                     (json-get (json-get (aref (json-get item "gemini_parts") 0) "functionCall") "name")))
             (push (json-object "role" "model" "parts" (json-get item "gemini_parts")) contents))
            ((json-string= type "message")
             (let ((role (json-get item "role")))
               (when (json-string-member-p role '("user" "assistant"))
                 (push (json-object "role" (if (string= role "assistant") "model" "user")
                                    "parts" (gemini--message-parts (json-get item "content")))
                       contents))))
            ((clinker-transcript:function-call-item-p item)
             (let ((name (json-get item "name")))
               (setf (gethash (json-get item "call_id") call-names) name)
               (push (json-object
                      "role" "model"
                      "parts" (json-array
                               (json-object
                                "functionCall"
                                (json-object "name" name
                                             "args" (gemini--call-arguments
                                                     (json-get item "arguments"))))))
                     contents)))
            ((json-string= type "function_call_output")
             (push (json-object
                    "role" "user"
                    "parts" (json-array
                             (json-object
                              "functionResponse"
                              (json-object "name" (or (gethash (json-get item "call_id") call-names)
                                                      (json-get item "name")
                                                      "unknown_function")
                                           "response" (gemini--function-response
                                                       (json-get item "output")
                                                       :failed-p (and failed-output-p
                                                                      (funcall failed-output-p
                                                                               item)))))))
                   contents))
            ((json-string= type "reasoning_content")
             (push (json-object "role" "model"
                                "parts" (json-array
                                         (json-object "text" (or (json-get item "content") "")
                                                      "thought" t)))
                   contents))))))
    (let ((grouped nil))
      (dolist (content (nreverse contents))
        (let ((role (json-get content "role")))
          (unless (and grouped (equal role (json-get (first grouped) "role")))
            (push (json-object "role" role "parts" (make-array 0 :adjustable t :fill-pointer 0)) grouped))
          (loop with parts = (json-get (first grouped) "parts")
                for part across (json-get content "parts")
                do (vector-push-extend part parts))))
      (coerce (nreverse grouped) 'vector))))

(defun gemini--text-content (texts)
  "Return the nonempty TEXTS joined into one user content, or NIL when none remain."
  (let ((text (format nil "~{~A~^~%~%~}" (remove-if-not #'non-empty-string-p texts))))
    (when (plusp (length text))
      (json-object "role" "user" "parts" (json-array (json-object "text" text))))))

(defun gemini--function-declarations (tools)
  "Project namespace groups and bare functions as Gemini declarations."
  (map 'vector
       (lambda (tool)
         (json-object "name" (json-get tool "name")
                      "description" (json-get tool "description")
                      "parameters" (json-get tool "parameters")))
       (remove-if-not (lambda (entry) (json-string= (json-get entry "type") "function"))
                      (provider--flat-tools tools))))

(defun gemini--candidate-finished-p (finish-reason headers response-id)
  "Return true when FINISH-REASON completes the response; signal for failing reasons."
  (cond
    ((null finish-reason)
     nil)
    ((not (non-empty-string-p finish-reason))
     (provider--signal-invalid-terminal-reason finish-reason headers :response-id response-id))
    ((member finish-reason '("MAX_TOKENS" "MODEL_CONTEXT_WINDOW_EXCEEDED") :test #'string=)
     (provider--signal-incomplete-terminal finish-reason headers :response-id response-id))
    ((string= finish-reason "STOP")
     t)
    (t
     (provider--signal-invalid-terminal-reason finish-reason headers :response-id response-id))))

(defun gemini--candidate-parts (candidate)
  "Return CANDIDATE's content parts that are JSON objects."
  (let* ((content (json-get candidate "content"))
         (parts   (and (json-object-p content) (json-get content "parts"))))
    (and (vectorp parts)
         (remove-if-not #'json-object-p (coerce parts 'list)))))

(defun gemini--call-identifier (index)
  "Return a fresh call identifier for the INDEXth call of a response that named none."
  (format nil "gemini-call-~D-~36R" index (random (expt 2 64) (make-random-state t))))

(defun gemini--normalize-call (provider function-call &key index headers)
  "Return the portable function_call item for Gemini FUNCTION-CALL.

INDEX numbers the call within its response for a generated identifier, and
HEADERS supply the request identifier."
  (let* ((wire-name (json-get function-call "name"))
         (item      (json-object "type" "function_call"
                                 "call_id" (or (json-get function-call "id")
                                               (gemini--call-identifier index))
                                 "name" wire-name
                                 "arguments" (json-encode (or (json-get function-call "args")
                                                              (json-object))))))
    (when (provider--response-request-id headers)
      (setf (gethash "request_id" item) (provider--response-request-id headers)))
    (provider-normalize-output-item provider item)))

(defun gemini--usage (metadata)
  "Translate Gemini usage METADATA into portable usage counters."
  (let ((usage (json-object)))
    (loop for (wire-name . name) in '(("promptTokenCount" . "input_tokens")
                                      ("candidatesTokenCount" . "output_tokens")
                                      ("totalTokenCount" . "total_tokens")
                                      ("cachedContentTokenCount" . "cached_input_tokens")
                                      ("thoughtsTokenCount" . "reasoning_tokens"))
          for value = (json-get metadata wire-name)
          when (typep value '(integer 0))
            do (setf (gethash name usage) value))
    ;; Gemini reports thoughts separately from candidates. Portable output includes both.
    (when (gethash "output_tokens" usage)
      (incf (gethash "output_tokens" usage) (gethash "reasoning_tokens" usage 0)))
    usage))

(defun gemini--part-kind (part)
  "Return the portable kind of PART or NIL if it has no portable content."
  (cond
    ((json-object-p (json-get part "functionCall"))
     ':call)
    ((json-get part "thought")
     ':thought)
    ((or (stringp (json-get part "text")) (json-get part "thoughtSignature"))
     ':text)))

(defun gemini--output-items (provider parts headers)
  "Join consecutive text deltas into portable items. Keep the original signed PARTS in order."
  (loop with call-index = 0
        while parts
        for part = (pop parts)
        for kind = (gemini--part-kind part)
        when kind
          collect (if (eq kind ':call)
                      (let ((item (gemini--normalize-call provider (json-get part "functionCall")
                                                         :index (incf call-index) :headers headers)))
                        (setf (gethash "gemini_parts" item) (vector part))
                        item)
                      (let* ((native (list part))
                             (text   (with-output-to-string (stream)
                                       (write-string (or (json-get part "text") "") stream)
                                       (loop while (and parts (eq kind (gemini--part-kind (first parts))))
                                             do (push (pop parts) native)
                                                (write-string (or (json-get (first native) "text") "") stream))))
                             (item   (if (eq kind ':thought)
                                         (json-object "type" "reasoning_content" "content" text)
                                         (json-object "type" "message" "role" "assistant" "content"
                                                      (json-array (json-object "type" "output_text" "text" text))))))
                        (setf (gethash "gemini_parts" item) (coerce (nreverse native) 'vector))
                        item))))

(defun gemini--finish-result (&key response-id usage metadata items calls event-callback)
  "Emit ordered portable ITEMS with model-scoped native parts and complete the response."
  (let ((turn-completion (if calls ':continue ':end))
        (model           (or *provider-request-model* (provider-response-metadata-model metadata))))
    (dolist (item items)
      (when model (setf (gethash "gemini_model" item) model)))
    (dolist (item items)
      (funcall event-callback (make-instance 'provider-item-event :item item)))
    (funcall event-callback (make-instance 'provider-completed-event
                                           :response-id     response-id
                                           :usage           usage
                                           :metadata        metadata
                                           :turn-completion turn-completion))
    (make-instance 'provider-result
                   :response-id     response-id
                   :output-items    items
                   :tool-calls      calls
                   :usage           usage
                   :metadata        metadata
                   :turn-state      nil
                   :turn-completion turn-completion)))

(defmethod provider-request-history ((provider gemini-generate-content-provider) (request hash-table))
  "Read the encoder's declared history sequence."
  (request-analysis--history provider request "contents"))

(defmethod provider-request-output-paths ((provider gemini-generate-content-provider))
  "Return the encoder's output paths, with the write path first."
  (declare (ignore provider))
  '(("generationConfig" "maxOutputTokens")))

(defmethod provider-request-context-body ((provider gemini-generate-content-provider) (request hash-table))
  "Exclude cache annotations and output controls from measured-input comparison."
  (request-analysis--context-body provider request))

(defmethod provider-request-cache-breakpoints ((provider gemini-generate-content-provider) (request hash-table))
  "This protocol has no standard explicit cache_control annotations."
  (declare (ignore provider request))
  nil)

(defmethod provider-request-image-p ((provider gemini-generate-content-provider) (value hash-table))
  "Recognize GenerateContent inlineData/fileData parts with an image MIME type."
  (declare (ignore provider))
  (not (null (some (lambda (field)
                    (let* ((data (json-get value field))
                           (mime (and (json-object-p data) (json-get data "mimeType"))))
                      (and (stringp mime) (uiop:string-prefix-p "image/" mime))))
                  '("inlineData" "fileData")))))

(defmethod request-analysis--image-location-p ((provider gemini-generate-content-provider) path owner)
  "Recognize images only in the encoder's history/content part positions."
  (declare (ignore provider owner))
  (request-analysis--content-image-location-p path "contents" "parts"))
