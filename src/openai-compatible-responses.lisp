(in-package #:cl-llm-provider-api)

(defmethod provider-wire-tool
    ((provider openai-compatible-responses-provider) (tool hash-table))
  "Project TOOL parameters into a compatible Responses function declaration."
  (let ((wire (call-next-method)))
    (setf (gethash "parameters" wire)
          (openai-compatible--wire-parameters (json-get tool "parameters")))
    wire))
