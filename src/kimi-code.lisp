(in-package #:cl-llm-provider-api)

;;;; -- Kimi Code Messages --

(defclass kimi-code-messages-provider (anthropic-messages-provider)
  ()
  (:documentation "A Kimi Code client for the Anthropic Messages wire protocol."))

(defmethod anthropic--unsigned-thinking-p ((provider kimi-code-messages-provider))
  "Accept unsigned thinking returned by Kimi Code."
  (declare (ignore provider))
  t)

(defun kimi-code--configurable-effort-p (effort)
  "Return true if EFFORT is a supported Kimi Code effort."
  (json-string-member-p effort '("low" "high" "max")))

(defun kimi-code--configurable-model-p (model)
  "Return true if MODEL accepts an explicit thinking effort."
  (not (json-string= model "kimi-for-coding-highspeed")))

(defmethod provider-request-object :around
    ((provider kimi-code-messages-provider) (projection wire-request) (tools vector)
     &key goal-context compaction-p)
  "Encode a Kimi Messages request and return the trailing message count.

Read the configured effort from the :REASONING-EFFORT option in PROJECTION."
  (declare (ignore goal-context compaction-p))
  (multiple-value-bind (request trailing-count) (call-next-method)
    (let ((effort (getf (wire-request-options projection) :reasoning-effort)))
      (setf (gethash "thinking" request) (json-object "type" "enabled"))
      (when (and (kimi-code--configurable-effort-p effort)
                 (kimi-code--configurable-model-p (wire-request-model projection)))
        (setf (gethash "output_config" request) (json-object "effort" effort))))
    (values request trailing-count)))

(defun kimi-code--base-url (region)
  "Return the Kimi Code API base URL for REGION."
  (ecase region
    (:global
     "https://api.kimi.ai/coding/v1")
    (:mainland-cn
     "https://api.kimi.com/coding/v1")))

(defun kimi-code-messages-endpoint (region)
  "Return the Kimi Code Messages URL for :GLOBAL or :MAINLAND-CN."
  (concatenate 'string (kimi-code--base-url region) "/messages"))

(defun kimi-code-models-endpoint (region)
  "Return the Kimi Code models URL for :GLOBAL or :MAINLAND-CN."
  (concatenate 'string (kimi-code--base-url region) "/models"))

(defun kimi-code--header-token (credentials user-agent)
  "Return the access token after validating the token and USER-AGENT as header values."
  (let ((token (cl-rfc8628:oauth-credentials-access-token credentials)))
    (unless (and (non-empty-string-p token)
                 (every (lambda (character) (<= 33 (char-code character) 126)) token)
                 (non-empty-string-p user-agent)
                 (every (lambda (character) (<= 32 (char-code character) 126)) user-agent))
      (error 'provider-api-error :message "Invalid Kimi Code request headers."))
    token))

(defun kimi-code-messages-headers (credentials request &key (user-agent "cl-llm-provider-api"))
  "Return the HTTP headers for a Kimi Code Messages REQUEST.

Use the OAuth access token from CREDENTIALS as the Messages API key."
  (declare (ignore request))
  (list (cons "x-api-key" (kimi-code--header-token credentials user-agent))
        (cons "anthropic-version" "2023-06-01")
        (cons "Content-Type" "application/json")
        (cons "Accept" "text/event-stream")
        (cons "User-Agent" user-agent)))

(defun kimi-code-models-headers (credentials &key (user-agent "cl-llm-provider-api"))
  "Return the HTTP headers for Kimi Code model discovery using OAuth CREDENTIALS."
  (list (cons "Authorization" (concatenate 'string "Bearer " (kimi-code--header-token credentials user-agent)))
        (cons "Accept" "application/json")
        (cons "User-Agent" user-agent)))


;;;; -- Kimi Code Model Discovery --

(defun kimi-code--catalog-field (object key)
  "Return the value and presence of KEY in a JSON OBJECT."
  (if (hash-table-p object)
      (json-get-present object key)
      (values nil nil)))

(defun kimi-code--catalog-efforts (value)
  "Return the supported effort names in the catalog array VALUE."
  (when (and (vectorp value) (not (stringp value)))
    (remove-duplicates (remove-if-not #'kimi-code--configurable-effort-p (coerce value 'list))
                       :test #'string= :from-end t)))

(defun kimi-code--model-efforts (entry model)
  "Return the effort choices for MODEL in ENTRY. Use (\"on\") for fixed thinking."
  (or (when (kimi-code--configurable-model-p model)
        (let ((reasoning (kimi-code--catalog-field entry "reasoning"))
              (legacy    (kimi-code--catalog-field entry "think_efforts")))
          (multiple-value-bind (current present-p)
              (kimi-code--catalog-field (kimi-code--catalog-field reasoning "effort") "valid")
            (kimi-code--catalog-efforts (if present-p
                                           current
                                           (kimi-code--catalog-field legacy "valid_efforts"))))))
      (list "on")))

(defun kimi-code-decode-models (body)
  "Decode Kimi Code catalog BODY into model specifications.

Skip entries without an identifier or a positive integer in limit.context.
Use (\"on\") as the :REASONING-EFFORTS value for models with fixed thinking.
Signal PROVIDER-MODEL-LIST-ERROR if BODY is not JSON or lacks a data array."
  (let* ((document (handler-case (json-decode body)
                     (provider-api-error ()
                       (error 'provider-model-list-error
                              :message "The Kimi Code models response was not valid JSON."))))
         (data     (kimi-code--catalog-field document "data")))
    (unless (and (vectorp data) (not (stringp data)))
      (error 'provider-model-list-error
             :message "The Kimi Code models response did not contain a data array."))
    (loop for entry across data
          for identifier = (kimi-code--catalog-field entry "id")
          for context = (kimi-code--catalog-field (kimi-code--catalog-field entry "limit") "context")
          when (and (non-empty-string-p identifier) (typep context '(integer 1)))
            collect (list :name identifier :context-window context
                          :reasoning-efforts (kimi-code--model-efforts entry identifier)))))
