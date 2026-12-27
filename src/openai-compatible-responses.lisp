(in-package #:cl-llm-provider-api)

(defun openai-compatible-responses--encode-component (component)
  "Encode COMPONENT without creating an escape across a character boundary."
  (with-output-to-string (output)
    (loop for index below (length component)
          for character = (char component index)
          do (if (or (provider-wire-function-name--escape-sequence-p component index)
                     (and (< (+ index 8) (length component))
                          (char= character #\LOW_LINE)
                          (char= (char component (1+ index)) #\LATIN_SMALL_LETTER_X)
                          (loop for position from (+ index 2) below (+ index 8)
                                always (digit-char-p (char component position) 16))
                          (not (provider-wire-function-name--literal-character-p
                                (char component (+ index 8))))))
                 (write-string "_x00005F_" output)
                 (write-string (provider-wire-function-name--encode-component
                                (string character))
                               output)))))

(defmethod provider-wire-tool-name
    ((provider openai-compatible-responses-provider) (namespace string) (name string))
  "Encode NAMESPACE and NAME in the OpenAI function-name grammar."
  (declare (ignore provider))
  (let ((wire (openai-compatible--wire-tool-name namespace name)))
    (multiple-value-bind (decoded-namespace decoded-name)
        (openai-compatible--decode-wire-tool-name wire)
      (if (and (equal namespace decoded-namespace) (equal name decoded-name))
          wire
          (let* ((encoded-namespace (openai-compatible-responses--encode-component namespace))
                 (encoded-name      (openai-compatible-responses--encode-component name))
                 (corrected         (format nil "t_~D_~A__~A" (length encoded-namespace)
                                            encoded-namespace encoded-name)))
            (unless (<= (length corrected) *openai-compatible-wire-tool-name-maximum-length*)
              (error 'configuration-error :message
                     (format nil "Encoded tool name ~A.~A is ~D characters; the provider limit is ~D."
                             namespace name (length corrected)
                             *openai-compatible-wire-tool-name-maximum-length*)))
            corrected)))))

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
