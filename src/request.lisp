(in-package #:cl-llm-provider-api)

;;;; -- Projected Requests --

(defclass wire-request ()
  ((model :initarg :model :reader wire-request-model :type string
          :documentation "The selected model identifier.")
   (items :initarg :items :reader wire-request-items :initform nil :type list
          :documentation "Already-projected portable transcript items.")
   (prefix :initarg :prefix :reader wire-request-prefix :initform nil :type list
           :documentation "Stable instruction texts preceding the history.")
   (suffix :initarg :suffix :reader wire-request-suffix :initform nil :type list
           :documentation "Request-local instruction texts separate from durable history.")
   (options :initarg :options :reader wire-request-options :initform nil :type list
            :documentation "Wire options as a keyword property list."))
  (:documentation "An application-independent projection for a provider request."))

(defun wire-request-tool-choice (projection)
  "Return PROJECTION's tool choice, \"none\" or \"auto\".

The :TOOL-CHOICE option ':NONE keeps the tool definitions, and so the cached
prefix they begin, while asking the model to answer without calling one."
  (if (eq (getf (wire-request-options projection) :tool-choice ':auto) ':none)
      "none"
      "auto"))

(defun wire-request-forced-tool (provider projection)
  "Return the wire name of the tool PROJECTION makes the model call, or NIL.

A :TOOL-CHOICE option that lists a namespace and a tool name forces that tool."
  (let ((choice (getf (wire-request-options projection) :tool-choice)))
    (when (consp choice)
      (destructuring-bind (namespace name) choice
        (provider-wire-tool-name provider namespace name)))))

(defun responses--eager-namespaces (options)
  "Return the namespace names to declare as eager for OPTIONS."
  (let ((choice (getf options :tool-choice))
        (names  (getf options :always-eager-namespaces)))
    (if (consp choice)
        (cons (first choice) names)
        names)))

(defun responses--project-wire-tools (provider tools &key deferred-p eager-namespaces
                                                       search-description)
  "Return TOOLS in the request wire format for PROVIDER."
  (if deferred-p
      (flet ((eager-p (entry)
               (and (json-object-p entry)
                    (json-string= (json-get entry "type") "namespace")
                    (member (json-get entry "name") eager-namespaces :test #'equal))))
        (concatenate 'vector
                     (provider-deferred-wire-tools (remove-if #'eager-p tools)
                                                   :description search-description)
                     (provider-wire-tools provider (remove-if-not #'eager-p tools))))
      (provider-wire-tools provider tools)))

(defun responses--project-wire-input-item (provider item &key deferred-p always-eager-namespaces)
  "Encode historical ITEM independently of the current forced tool choice."
  (if (and deferred-p (json-object-p item)
           (clinker-transcript:function-call-item-p item)
           (non-empty-string-p (json-get item "namespace"))
           (not (responses--historical-wire-name provider item))
           (not (member (json-get item "namespace") always-eager-namespaces :test #'equal)))
      (responses--without-wire-name item)
      (provider-wire-input-item provider item)))

(defun responses--portable-input (items)
  "Return ITEMS without Messages thinking blocks embedded in message content.

Copy changed messages and omit only messages emptied by removal. Preserve other
items and content blocks without changing the source history."
  (labels ((messages-thinking-p (block)
             (and (json-object-p block)
                  (json-string-member-p (json-get block "type")
                                        '("thinking" "redacted_thinking")))))
    (loop for item in items
          for content = (and (json-object-p item) (json-get item "content"))
          if (and (json-object-p item)
                  (or (json-string= (json-get item "type") "message")
                      (and (null (json-get item "type"))
                           (non-empty-string-p (json-get item "role"))))
                  (typep content '(or list vector))
                  (not (stringp content))
                  (some #'messages-thinking-p content))
            append (let ((portable (remove-if #'messages-thinking-p content)))
                     (unless (zerop (length portable))
                       (let ((copy (json-object-copy item)))
                         (setf (gethash "content" copy) portable)
                         (list copy))))
          else
            collect item)))

(defmethod provider-request-object
    ((provider responses-api-provider) (projection wire-request) (tools vector)
     &key goal-context compaction-p)
  "Encode projected Responses input, instructions, tools, and model options.

By default, the provider selects where to put the prefix. The suffix follows
history as developer messages. The :RESPONSES-INSTRUCTIONS-PLACEMENT value
:INPUT-PREFIX-AND-TOP-LEVEL-SUFFIX puts the prefix in leading developer messages
and the suffix in the top-level instructions field. Return the request and the
number of trailing input messages added for the suffix."
  (declare (ignore goal-context compaction-p))
  (let* ((options          (wire-request-options projection))
         (placement        (or (getf options :responses-instructions-placement)
                               (provider-responses-instructions-placement provider)))
         (suffix-field-p   (eq placement ':input-prefix-and-top-level-suffix))
         (prefix           (wire-request-prefix projection))
         (suffix           (wire-request-suffix projection))
         (deferred-p       (getf options :deferred-tool-loading-p))
         (eager-namespaces (and deferred-p (responses--eager-namespaces options)))
         (wire-tools       (responses--project-wire-tools
                            provider tools :deferred-p deferred-p :eager-namespaces eager-namespaces
                            :search-description (getf options :tool-search-description
                                                     *provider-tool-search-description*)))
         (volatile         (unless suffix-field-p
                             (mapcar #'responses-developer-message
                                     (remove-if-not #'non-empty-string-p suffix))))
         (input            (responses--portable-input
                            (append
                             (when (or suffix-field-p (eq placement ':input))
                               (mapcar #'responses-developer-message
                                       (remove-if-not #'non-empty-string-p prefix)))
                             (mapcar (lambda (item)
                                       (responses--project-wire-input-item
                                         provider item :deferred-p deferred-p
                                         :always-eager-namespaces
                                         (getf options :always-eager-namespaces)))
                                     (wire-request-items projection))
                             volatile)))
         (request          (json-object "model" (wire-request-model projection)
                                        "input" (coerce input 'vector)
                                        "tools" wire-tools
                                        "parallel_tool_calls" yason:false
                                        "store" yason:false "stream" t)))
    (unless (member placement '(:input :top-level :input-prefix-and-top-level-suffix))
      (error 'provider-api-error
             :message (format nil "Unsupported Responses instruction placement ~S."
                              placement)))
    (cond
      ((eq placement ':top-level)
       (setf (gethash "instructions" request) (responses-standard-instructions prefix)))
      (suffix-field-p
       (let ((instructions (responses-standard-instructions suffix)))
         (when (non-empty-string-p instructions)
           (setf (gethash "instructions" request) instructions)))))
    (when (plusp (length wire-tools))
      (setf (gethash "tool_choice" request)
            (let ((forced (wire-request-forced-tool provider projection)))
              (if forced
                  (json-object "type" "function" "name" forced)
                  (wire-request-tool-choice projection)))))
    (when (getf options :reasoning-effort)
      (setf (gethash "reasoning" request)
            (apply #'json-object
                   (append (list "effort" (getf options :reasoning-effort))
                           (when (getf options :reasoning-summary)
                             (list "summary" (getf options :reasoning-summary)))
                           (when (getf options :reasoning-context)
                             (list "context" (getf options :reasoning-context)))))))
    (when (getf options :maximum-output-tokens)
      (setf (gethash "max_output_tokens" request)
            (getf options :maximum-output-tokens)))
    (loop for (name value) on (getf options :fields) by (lambda (tail) (nthcdr 2 tail))
          do (setf (gethash name request) value))
    (values request (length volatile))))

(defun request--shared-chat-prefix (previous current)
  "Count complete leading messages with identical wire bytes before adding markers."
  (loop for old in previous
        for new in current
        while (string= (json-encode old) (json-encode new))
        count t))

(defmethod provider-request-object
    ((provider chat-completions-provider) (projection wire-request) (tools vector)
     &key goal-context compaction-p)
  "Encode projected Chat Completions history and model options.

Encode shared, ordinary and ephemeral source items together so assistant/tool
exchanges are never split at a cache boundary. :DURABLE-ITEMS, when supplied,
is the complete projected durable source prefix, including shared items; an
explicit NIL means no durable history. Cache only whole unchanged wire messages.
Return the request and the count of volatile history and suffix messages."
  (declare (ignore goal-context compaction-p))
  (let* ((options      (wire-request-options projection))
         (openrouter-p (eq (provider-family provider) ':openrouter))
         (context      (openai-compatible--chat-context-message
                        (wire-request-suffix projection)))
         (system       (openai-compatible--chat-system-message
                        (wire-request-prefix projection)))
         (items        (append (getf options :shared-items) (wire-request-items projection)))
         (history      (openai-compatible--chat-input-messages
                        (append items (getf options :ephemeral-items)) :openrouter-p openrouter-p))
         (durable      (openai-compatible--chat-input-messages
                        (getf options :durable-items items) :openrouter-p openrouter-p))
         (stable       (request--shared-chat-prefix durable history))
         (shared       (request--shared-chat-prefix
                        (openai-compatible--chat-input-messages
                         (getf options :shared-items) :openrouter-p openrouter-p)
                        history))
         (fields       (getf options :cache-breakpoint-fields))
         (messages     (append (list system) history (when context (list context))))
         (request      (json-object "model" (wire-request-model projection)
                                    "messages" (coerce messages 'vector) "stream" t)))
    (when fields
      (openai-compatible--chat-cache-breakpoint system fields)
      (loop for message in (reverse (subseq history 0 (min shared stable)))
            thereis (openai-compatible--chat-cache-breakpoint message fields))
      (loop for message in (reverse (subseq history 0 stable))
            thereis (openai-compatible--chat-cache-breakpoint message fields)))
    (when (getf options :stream-usage-p t)
      (setf (gethash "stream_options" request)
            (json-object "include_usage" t)))
    (when (plusp (length tools))
      (setf (gethash "tools" request) tools
            (gethash "tool_choice" request)
            (let ((forced (wire-request-forced-tool provider projection)))
              (if forced
                  (json-object "type" "function" "function" (json-object "name" forced))
                  (wire-request-tool-choice projection)))))
    (when (getf options :reasoning-parameter)
      (setf (gethash (getf options :reasoning-parameter) request)
            (getf options :reasoning-effort)))
    (when (getf options :maximum-output-tokens)
      (setf (gethash (getf options :output-ceiling-field "max_completion_tokens")
                     request)
            (getf options :maximum-output-tokens)))
    (values request (+ (- (length history) stable) (if context 1 0)))))


;;;; -- Request Execution --

(defgeneric provider-account-label (provider)
  (:documentation "Return the provider account label for sanitized failures."))

(defmethod provider-account-label ((provider model-provider))
  "Return the label PROVIDER's registration declares, or a neutral one."
  (or (provider-account-label-for-registration (model-provider-registration provider))
      "provider"))

(defgeneric provider-note-response-headers (provider headers)
  (:documentation "Observe detached, credential-redacted HTTP response headers."))

(defmethod provider-note-response-headers ((provider model-provider) headers)
  "Ignore response metadata unless a provider specializes this hook."
  (declare (ignore provider headers))
  nil)

(defun provider-execute-request
    (provider request &key transport event-callback
                           (cleanup #'provider--close-response-stream)
                           (call-with-deadline #'funcall)
                           secrets completion)
  "Execute REQUEST using an injected TRANSPORT accepting the request object.

TRANSPORT returns a stream, HTTP status, and response headers. CLEANUP runs on
all exits after obtaining the stream. Cleanup is best effort: its errors and
deadline failures cannot replace the request result, failure, or nonlocal exit.
CALL-WITH-DEADLINE wraps the stream consumer. COMPLETION runs after a valid
terminal response and cleanup. Secrets are scoped to this call and redacted
before emitting detached wire values."
  (let* ((*provider-active-credential-values* secrets)
         (*provider-active-credential-redaction-marker*
           (cl-rfc8628:safe-redaction-marker
            *provider-credential-redaction-marker* secrets)))
    (multiple-value-bind (stream status raw-headers)
        (funcall *provider-transport-operation-wrapper*
                 (lambda () (funcall transport request)) :terminal-errors-p t)
      (let ((result
              (unwind-protect
                   (let ((headers (provider--sanitize-wire-value raw-headers)))
                     (provider-note-response-headers provider headers)
                     (unless (= status 200)
                       (provider--signal-http-status-failure
                        provider status :headers headers :raw-body stream))
                     (funcall call-with-deadline
                              (lambda ()
                                (provider-consume-stream
                                 provider stream event-callback :headers headers))))
                (handler-case (funcall cleanup stream)
                  (sb-sys:deadline-timeout () nil)
                  (error () nil)))))
        (when completion (funcall completion))
        result))))

(defmethod provider-request-history ((provider responses-api-provider) (request hash-table))
  "Read the encoder's declared history sequence."
  (request-analysis--history provider request "input"))

(defmethod provider-request-output-paths ((provider responses-api-provider))
  "Return the encoder's output paths, with the write path first."
  (declare (ignore provider))
  '(("max_output_tokens")))

(defmethod provider-request-context-body ((provider responses-api-provider) (request hash-table))
  "Exclude cache annotations and output controls from measured-input comparison."
  (request-analysis--context-body provider request))

(defmethod provider-request-cache-breakpoints ((provider responses-api-provider) (request hash-table))
  "This protocol has no standard explicit cache_control annotations."
  (declare (ignore provider request))
  nil)

(defmethod provider-request-image-p ((provider responses-api-provider) (value hash-table))
  "Recognize image input in this encoder's wire representation."
  (declare (ignore provider))
  (equal (json-get value "type") "input_image"))

(defmethod provider-request-history ((provider chat-completions-provider) (request hash-table))
  "Read the encoder's declared history sequence."
  (request-analysis--history provider request "messages"))

(defmethod provider-request-output-paths ((provider chat-completions-provider))
  "Return the encoder's output paths, with the write path first."
  (declare (ignore provider))
  '(("max_completion_tokens") ("max_tokens")))

(defmethod provider-request-context-body ((provider chat-completions-provider) (request hash-table))
  "Exclude cache annotations and output controls from measured-input comparison."
  (request-analysis--context-body provider request))

(defmethod provider-request-cache-breakpoints ((provider chat-completions-provider) (request hash-table))
  "Locate explicit controls at declared wire annotation positions."
  (request-analysis--cache-breakpoints (provider-request-body provider request)
                                       :history-field "messages" :tools-p t))

(defmethod provider-request-image-p ((provider chat-completions-provider) (value hash-table))
  "Recognize image input in this encoder's wire representation."
  (declare (ignore provider))
  (equal (json-get value "type") "image_url"))

(defmethod request-analysis--image-location-p ((provider responses-api-provider) path owner)
  "Recognize Responses content parts and direct image parts of function outputs in history."
  (declare (ignore provider))
  (or (request-analysis--content-image-location-p path "input" "content")
      (destructuring-bind (&optional part field item &rest request-path) path
        (and (integerp part) (equal field "output") (integerp item)
             (or (null request-path) (equal request-path '("input")))
             (equal (json-get owner "type") "function_call_output")))))

(defmethod request-analysis--image-location-p ((provider chat-completions-provider) path owner)
  "Recognize images only in the encoder's history/content part positions."
  (declare (ignore provider owner))
  (request-analysis--content-image-location-p path "messages" "content"))
