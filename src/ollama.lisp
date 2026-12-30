(in-package #:cl-llm-provider-api)

;;;; -- Hosted Ollama Client --

(defclass ollama-cloud-provider (subscription-provider)
  ((base-url :initarg :base-url :initform "https://ollama.com/api"
             :reader        ollama-base-url
             :documentation "The native hosted API base, without a trailing slash.")
   (http-function :initarg :http-function :initform nil
                  :reader        ollama-http-function
                  :documentation "Optional request transport; credentials are never retained here."))
  (:documentation "A credential-free client for hosted Ollama's native JSON and NDJSON API."))

(defgeneric ollama-http-request (url &key method headers content want-stream)
  (:documentation "Return body, status and headers for a native request. Load the Dexador system for its method."))

(defmethod provider-wire-protocol ((provider ollama-cloud-provider))
  "Identify the native Ollama chat protocol, not Chat Completions or SSE."
  (declare (ignore provider))
  :ollama-cloud)

(defun ollama-request-headers (api-key &key stream-p)
  "Return validated bearer headers using request-local API-KEY."
  (unless (and (non-empty-string-p api-key)
               (every (lambda (character) (<= 33 (char-code character) 126)) api-key))
    (error 'configuration-error :message "A valid Ollama Cloud API key is required."))
  (list (cons "Authorization" (concatenate 'string "Bearer " api-key))
        (cons "Content-Type" "application/json")
        (cons "Accept" (if stream-p "application/x-ndjson" "application/json"))))

(defun ollama--request (provider path &key api-key (method ':get) object stream-p)
  "Perform one native request and return body, status and sanitized headers.

The injected transport accepts URL, :METHOD, :HEADERS, :CONTENT and :WANT-STREAM.
No automatic retries, redirects, or deadlines are introduced by this client."
  (let* ((*provider-active-credential-values*
           (append (when api-key (list api-key)) *provider-active-credential-values*))
         (*provider-active-credential-redaction-marker*
           (cl-rfc8628:safe-redaction-marker
            *provider-credential-redaction-marker* *provider-active-credential-values*))
         (headers   (if (and (null api-key) (string= path "/tags"))
                        (list (cons "Accept" "application/json"))
                        (ollama-request-headers api-key :stream-p stream-p)))
         (content   nil)
         (transport (or (ollama-http-function provider)
                        (and (compute-applicable-methods #'ollama-http-request (list ""))
                             #'ollama-http-request))))
    (unless transport
      (error 'configuration-error :message "Load cl-llm-provider-api/dexador or supply :http-function."))
    (multiple-value-bind (body status raw-headers)
        (handler-case
            (funcall *provider-transport-operation-wrapper*
                     (lambda ()
                       (setf content (when object (json-encode object)))
                       (funcall transport
                                (concatenate 'string (string-right-trim "/" (ollama-base-url provider)) path)
                                :method method :headers headers
                                :content content :want-stream stream-p))
                     :terminal-errors-p t)
          (provider-error (condition)
            (error (type-of condition)
                   :message    (provider--sanitize-wire-string (provider-api-error-message condition))
                   :status     (provider-error-status condition)
                   :code       (provider--sanitize-wire-value (provider-error-code condition))
                   :request-id (provider--sanitize-wire-value (provider-error-request-id condition))
                   :response nil :retry-after (provider-error-retry-after condition)))
          (error ()
            (error 'provider-transport-error :message "The Ollama transport failed before a response was received.")))
      (let ((response-headers (provider--sanitize-wire-value raw-headers)))
        (provider-note-response-headers provider response-headers)
        (unless (eql status 200)
          ;; Do not drain an arbitrary failed stream under an implicit deadline.
          (unwind-protect
               (let ((*provider-request-body-bytes*
                       (when (and (eql status 413) content)
                         (provider--encoded-body-bytes content))))
                 (provider--signal-http-status-failure
                  provider (or status 0)
                  :headers  response-headers
                  :raw-body (unless (streamp body) body)))
            (when (streamp body) (provider--close-response-stream body))))
        (values body status response-headers)))))

(defun ollama--json-request (provider path &key api-key (method ':get) object)
  "Return one decoded native object and response headers, with credentials redacted."
  (let* ((*provider-active-credential-values*
           (append (when api-key (list api-key)) *provider-active-credential-values*))
         (*provider-active-credential-redaction-marker*
           (cl-rfc8628:safe-redaction-marker
            *provider-credential-redaction-marker* *provider-active-credential-values*)))
    (multiple-value-bind (body status headers)
        (ollama--request provider path :api-key api-key :method method :object object)
      (declare (ignore status))
      (let ((document
              (handler-case
                  (provider--sanitize-wire-value (json-decode body))
                (provider-api-error ()
                  (error 'provider-protocol-error :message "The Ollama response was not valid JSON."
                         :status 200 :request-id (provider--response-request-id headers))))))
        (unless (hash-table-p document)
          (error 'provider-protocol-error :message "The Ollama response was not a JSON object."
                 :status 200 :request-id (provider--response-request-id headers)))
        (when (nth-value 1 (gethash "error" document))
          (error 'provider-error :message
                 (format nil "Ollama rejected the request: ~A"
                         (bounded-string (json-get document "error") :limit 1000))
                 :status 200 :request-id (provider--response-request-id headers)))
        (values document headers)))))

(defun ollama-web-search (provider query &key api-key (max-results 3))
  "Search the web and return the native results object and HTTP headers."
  (unless (and (non-empty-string-p query) (typep max-results '(integer 1 10)))
    (error 'configuration-error :message "Ollama search requires a query and max-results from 1 to 10."))
  (multiple-value-bind (document headers)
      (ollama--json-request provider "/web_search" :api-key api-key :method ':post
                            :object (json-object "query" query "max_results" max-results))
    (let ((results (json-get document "results")))
      (unless (and (vectorp results) (not (stringp results))
                   (every (lambda (entry)
                            (and (hash-table-p entry)
                                 (every (lambda (key) (stringp (json-get entry key)))
                                        '("title" "url" "content"))))
                          results))
        (error 'provider-protocol-error :message "Malformed Ollama web search results." :status 200)))
    (values document headers)))

(defun ollama-web-fetch (provider url &key api-key)
  "Fetch URL and return the native title/content/links object and HTTP headers."
  (unless (non-empty-string-p url)
    (error 'configuration-error :message "Ollama web fetch requires a URL."))
  (multiple-value-bind (document headers)
      (ollama--json-request provider "/web_fetch" :api-key api-key :method ':post
                            :object (json-object "url" url))
    (multiple-value-bind (links present-p) (gethash "links" document)
      (unless (and (stringp (json-get document "title")) (stringp (json-get document "content"))
                   present-p (or (null links)
                                 (and (vectorp links) (not (stringp links)) (every #'stringp links))))
        (error 'provider-protocol-error :message "Malformed Ollama web fetch result." :status 200)))
    (values document headers)))

(defun ollama-account-usage (provider &key api-key (range "7d") scope group-by)
  "Return native usage history and headers without filling absent tokens or cost.

RANGE is 24h, 7d or 30d. SCOPE is self or team; GROUP-BY is model or NIL."
  (unless (and (member range '("24h" "7d" "30d") :test #'equal)
               (or (null scope) (member scope '("self" "team") :test #'equal))
               (or (null group-by) (equal group-by "model")))
    (error 'configuration-error :message "Invalid Ollama usage query options."))
  (ollama--json-request provider
                        (format nil "/usage?range=~A~@[&scope=~A~]~@[&group_by=~A~]"
                                range scope group-by)
                        :api-key api-key))

(defun ollama-account-balance (provider &key api-key)
  "Return native included/purchased balances and headers, preserving legacy plans."
  (ollama--json-request provider "/balance" :api-key api-key))

(defun ollama-list-models (provider &key api-key)
  "Return the native /tags catalog object and HTTP headers."
  (ollama--json-request provider "/tags" :api-key api-key))

(defun ollama-show-model (provider model &key api-key)
  "Return native capabilities, thinking controls and model_info for MODEL."
  (unless (non-empty-string-p model)
    (error 'configuration-error :message "Ollama model details require a model identifier."))
  (ollama--json-request provider "/show" :api-key api-key :method ':post
                        :object (json-object "model" model)))

(defun ollama-open-response-stream (provider request &key api-key)
  "Open a native NDJSON chat response, returning stream, status and headers.

Consume through PROVIDER-EXECUTE-REQUEST with :SECRETS containing API-KEY and
close the stream on every exit. The client never retains the key."
  (ollama--request provider "/chat" :api-key api-key :method ':post :object request :stream-p t))
