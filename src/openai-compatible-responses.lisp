(in-package #:cl-llm-provider-api)

(defmethod provider-wire-tool-name
    ((provider openai-compatible-responses-provider) (namespace string) (name string))
  "Encode NAMESPACE and NAME in the OpenAI function-name grammar."
  (declare (ignore provider))
  (openai-compatible--wire-tool-name namespace name))

(defmethod provider-wire-tool
    ((provider openai-compatible-responses-provider) (namespace string) (tool hash-table))
  "Project TOOL parameters into a compatible Responses function declaration."
  (let ((wire (call-next-method)))
    (setf (gethash "parameters" wire)
          (openai-compatible--wire-parameters (json-get tool "parameters")))
    wire))

(defmethod provider-normalize-output-item
    ((provider openai-compatible-responses-provider) (item hash-table))
  "Restore encoded function names in ITEM for local dispatch."
  (call-next-method)
  (when (and (clinker-transcript:function-call-item-p item)
             (not (non-empty-string-p (json-get item "namespace"))))
    (multiple-value-bind (namespace name)
        (openai-compatible--decode-wire-tool-name (json-get item "name"))
      (when (and namespace name)
        (setf (gethash "namespace" item) namespace
              (gethash "name" item) name))))
  item)
