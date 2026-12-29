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
        (flat nil))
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
                   (remhash "defer_loading" copy)
                   (push copy flat)))))
      (loop for entry across tools
            when (json-object-p entry)
              do (cond
                   ((json-string= (json-get entry "type") "namespace")
                    (loop for tool across (json-get entry "tools")
                          do (function-tool tool)))
                   ((json-string= (json-get entry "type") "function")
                    (function-tool entry))
                   ((not (json-string= (json-get entry "type") "tool_search"))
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

(defmethod provider-wire-input-item ((provider responses-api-provider) item)
  "Project ITEM with bare function names and strip local wire metadata."
  (declare (ignore provider))
  (when (and (json-object-p item)
             (not (json-string-member-p (json-get item "type") '("tool_search_call" "tool_search_output"))))
    (let ((copy (json-object-copy item)))
      (remhash "responses_wire_name" copy)
      (when (clinker-transcript:function-call-item-p copy)
        (remhash "namespace" copy))
      copy)))
