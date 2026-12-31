(in-package #:cl-llm-provider-api)

(defun provider-tool-strict (tool)
  "Return whether TOOL declares a strict schema, as a JSON boolean."
  (if (eq (json-get tool "strict") t)
      t
      yason:false))

(defmethod provider-wire-tool
    ((provider responses-api-provider) (tool hash-table))
  "Encode TOOL as a Responses function declaration."
  (declare (ignore provider))
  (json-object "type" "function" "name" (json-get tool "name")
               "description" (json-get tool "description") "strict" (provider-tool-strict tool)
               "parameters" (json-get tool "parameters")))

(defun provider--flat-tools (tools)
  "Flatten TOOLS to function leaves and hosted declarations. Reject duplicate leaves."
  (let ((names (make-hash-table :test #'equal))
        (flat  nil))
    (labels ((function-tool (tool)
               "Append a detached function declaration with the supplied leaf name."
               (let ((name (json-get tool "name")))
                 (unless (non-empty-string-p name)
                   (error 'configuration-error :message "Function names must be nonempty strings."))
                 (when (gethash name names)
                   (error 'configuration-error :message (format nil "Duplicate function leaf name ~S." name)))
                 (setf (gethash name names) t)
                 (let ((copy (json-object-copy tool)))
                   (setf (gethash "type" copy) "function")
                   (push copy flat)))))
      (loop for entry across tools
            when (json-object-p entry)
              do (cond
                   ((json-string= (json-get entry "type") "namespace")
                    (loop for tool across (json-get entry "tools")
                          do (function-tool tool)))
                   ((json-string= (json-get entry "type") "function")
                    (function-tool entry))
                   (t
                    (push entry flat)))))
    (coerce (nreverse flat) 'vector)))

(defmethod provider-wire-tools
    ((provider responses-api-provider) (tool-namespaces vector))
  "Project bare function leaves and hosted tools for Responses."
  (map 'vector
       (lambda (entry)
         (if (json-string= (json-get entry "type") "function")
             (provider-wire-tool provider entry)
             entry))
       (provider--flat-tools tool-namespaces)))

(defun responses--messages-thinking-p (block)
  "Return true if BLOCK contains thinking in the Messages format."
  (and (json-object-p block)
       (json-string-member-p (json-get block "type") '("thinking" "redacted_thinking"))))

(defmethod provider-wire-input-item ((provider responses-api-provider) item)
  "Project ITEM without local metadata or Messages thinking blocks.
Return NIL if removing those blocks leaves the message empty."
  (declare (ignore provider))
  (when (json-object-p item)
    (let ((copy    (json-object-copy item))
          (content (json-get item "content")))
      (remhash "responses_wire_name" copy)
      (remhash "gemini_parts" copy)
      (remhash "gemini_model" copy)
      (when (clinker-transcript:function-call-item-p copy)
        (remhash "namespace" copy))
      (when (and (or (clinker-transcript:message-item-p item)
                     (and (null (json-get item "type")) (non-empty-string-p (json-get item "role"))))
                 (typep content '(or list vector))
                 (not (stringp content))
                 (some #'responses--messages-thinking-p content))
        (let ((visible (remove-if #'responses--messages-thinking-p content)))
          (when (zerop (length visible))
            (return-from provider-wire-input-item nil))
          (setf (gethash "content" copy) visible)))
      copy)))
