(in-package #:cl-llm-provider-api)

(defun openai-compatible--wire-parameters (schema)
  "Project SCHEMA to a non-strict object hint accepted by Chat Completions.

Root composition constraints are enforced by the host against the original
schema, not by this wire hint. Keep nested schemas and collect the properties
of positive alternatives without mutating the host's validation schema."
  (let ((forbidden '("oneOf" "anyOf" "allOf" "enum" "const" "not")))
    (if (and (json-object-p schema)
             (json-string= (json-get schema "type") "object")
             (notany (lambda (key) (nth-value 1 (gethash key schema))) forbidden))
        schema
        (let ((projected  (json-object))
              (properties (json-object)))
          (labels ((add-property (name value)
                     "Keep every alternative for one named property."
                     (multiple-value-bind (previous present-p) (gethash name properties)
                       (setf (gethash name properties)
                             (if (and present-p (not (equalp previous value)))
                                 (json-object "anyOf" (vector previous value))
                                 value))))

                   (collect-properties (node)
                     "Collect object properties from positive compositions and literals."
                     (when (json-object-p node)
                       (let ((declared (json-get node "properties")))
                         (when (json-object-p declared)
                           (maphash #'add-property declared)))
                       (dolist (key '("oneOf" "anyOf" "allOf"))
                         (let ((alternatives (json-get node key)))
                           (when (and (vectorp alternatives) (not (stringp alternatives)))
                             (map nil #'collect-properties alternatives))))
                       (dolist (literal
                                (cons (json-get node "const")
                                      (let ((values (json-get node "enum")))
                                        (when (and (vectorp values) (not (stringp values)))
                                          (coerce values 'list)))))
                         (when (json-object-p literal)
                           (maphash (lambda (name value)
                                      (declare (ignore value))
                                      (unless (nth-value 1 (gethash name properties))
                                        (add-property name (json-object))))
                                    literal))))))
            (when (json-object-p schema)
              (maphash (lambda (key value)
                         (unless (member key forbidden :test #'string=)
                           (setf (gethash key projected) value)))
                       schema)
              (collect-properties schema))
            (setf (gethash "type" projected) "object"
                  (gethash "properties" projected) properties)
            projected)))))

(defun openai-compatible--wire-function (name tool)
  "Return one Chat Completions function declaration for TOOL NAME."
  (json-object "name" name "description" (json-get tool "description") "parameters"
   (openai-compatible--wire-parameters (json-get tool "parameters"))
   "strict" (provider-tool-strict tool)))

(defun openai-compatible--wire-tools (tools)
  "Project bare function leaves as Chat Completions tools."
  (map 'vector
       (lambda (entry)
         (json-object "type" "function" "function"
                      (openai-compatible--wire-function (json-get entry "name") entry)))
       (remove-if-not (lambda (entry) (json-string= (json-get entry "type") "function"))
                      (provider--flat-tools tools))))

(defun openai-compatible--chat-content-part (part)
  "Translate one Responses content PART into a Chat Completions part."
  (let ((type (json-get part "type")))
    (cond
     ((and (json-string-member-p type '("input_text" "output_text" "text" "refusal"))
           (stringp (json-get part "text")))
      (json-object "type" "text" "text" (json-get part "text")))
     ((and (json-string= type "input_image")
           (non-empty-string-p (json-get part "image_url")))
      (json-object "type" "image_url" "image_url"
       (json-object "url" (json-get part "image_url"))))
     ((and (json-string= type "image_url") (non-empty-string-p (json-get part "url")))
      (json-object "type" "image_url" "image_url"
       (json-object "url" (json-get part "url"))))
     (t
      nil))))

(defun openai-compatible--chat-content (content)
  "Translate Responses CONTENT into a Chat Completions content value."
  (cond ((stringp content)
         content)
        ((vectorp content)
         (coerce
          (loop for part across content
                for translated = (and (json-object-p part)
                                      (openai-compatible--chat-content-part part))
                when translated
                collect translated)
          'vector))
        ((null content)
         "")
        (t
         (bounded-string content :limit 2000))))

(defun openai-compatible--chat-message (item)
  "Translate a Responses message ITEM into a Chat Completions message."
  (let ((role (json-get item "role")))
    (when (json-string-member-p role '("user" "assistant" "developer" "system"))
      (json-object "role"
       (if (json-string-member-p role '("developer" "system"))
           "system"
           role)
       "content" (openai-compatible--chat-content (json-get item "content"))))))

(defun openai-compatible--chat-function-call-entry (item)
  "Translate one Responses function-call ITEM into a Chat tool-call entry."
  (json-object "id" (json-get item "call_id") "type" "function" "function"
   (json-object "name" (json-get item "name") "arguments" (or (json-get item "arguments") "{}"))))

(defun openai-compatible--chat-function-calls (items &key content)
  "Translate consecutive function-call ITEMS into one assistant message with CONTENT."
  (json-object "role" "assistant" "content" content "tool_calls"
   (map 'vector #'openai-compatible--chat-function-call-entry items)))

(defun openai-compatible--chat-tool-output (item)
  "Translate a Responses function-call output ITEM into a tool message."
  (json-object "role" "tool" "tool_call_id" (json-get item "call_id") "content"
   (openai-compatible--chat-content (json-get item "output"))))

(defun openai-compatible--chat-input-item (item)
  "Translate one portable Responses input ITEM for Chat Completions."
  (when (json-object-p item)
    (cond
     ((json-string= (json-get item "type") "message")
      (openai-compatible--chat-message item))
     ((json-string= (json-get item "type") "function_call_output")
      (openai-compatible--chat-tool-output item))
     (t
      nil))))

(defun openai-compatible--content-chunks (content references)
  "Return CONTENT, a Chat Completions content value, as a list of content chunks.

REFERENCES is a vector of native references. Each reference is placed at the
recorded position in the text of CONTENT."
  (let ((chunks  nil)
        (offset  0)
        (pending (coerce references 'list)))
    (flet ((add-text (text start end)
             "Add the part of TEXT between START and END."
             (when (< start end)
               (push (json-object "type" "text" "text" (subseq text start end)) chunks))))
      (loop for part across (if (stringp content)
                                (vector (json-object "type" "text" "text" content))
                                content)
            for text  = (json-get part "text")
            for start = 0
            do (if (stringp text)
                   (progn
                     (loop while (and pending
                                      (<= (json-get (first pending) "position") (+ offset (length text))))
                           do (let* ((reference (pop pending))
                                     (end       (- (json-get reference "position") offset)))
                                (add-text text start end)
                                (push (json-get reference "reference") chunks)
                                (setf start end)))
                     (add-text text start (length text))
                     (incf offset (length text)))
                   (push part chunks)))
      (dolist (reference pending)
        (push (json-get reference "reference") chunks)))
    (nreverse chunks)))

(defun openai-compatible--chat-input-messages (items &key openrouter-p)
  "Translate portable Responses ITEMS into Chat Completions messages.

Group reasoning with the associated assistant text and tool calls. Include
reasoning_details only if OPENROUTER-P is true. Preserve the order of native
thinking blocks, text and references in the content of the assistant message."
  (let ((messages          nil)
        (chunks            nil)
        (references        nil)
        (function-calls    nil)
        (pending-reasoning nil)
        (pending-details   nil)
        (assistant         nil))
    (labels ((add-chunks (content)
               "Add the chunks for CONTENT and the pending references."
               (dolist (chunk (openai-compatible--content-chunks content references))
                 (push chunk chunks))
               (setf references nil))

             (flush-assistant ()
               "Append the pending assistant message and clear the group."
               (add-chunks "")
               (when (or assistant function-calls pending-details chunks)
                 (let* ((content (if chunks
                                     (coerce (reverse chunks) 'vector)
                                     (and assistant (json-get assistant "content"))))
                        (message (if function-calls
                                     (openai-compatible--chat-function-calls
                                       (nreverse function-calls) :content content)
                                     (or assistant
                                         (json-object "role" "assistant" "content" (or content ""))))))
                   (when pending-reasoning
                     (setf (gethash "reasoning_content" message) pending-reasoning))
                   (when pending-details
                     (setf (gethash "reasoning_details" message) pending-details))
                   (push message messages)))
               (setf assistant nil function-calls nil pending-reasoning nil pending-details nil
                     chunks nil)))
      (dolist (item items)
        (cond
         ((and (clinker-transcript:chat-reasoning-item-p item)
               (or (json-get item "thinking") (json-get item "references")))
          (when (or assistant function-calls) (flush-assistant))
          (add-chunks "")
          (loop for block across (json-get item "thinking" #())
                do (push block chunks))
          (setf references (json-get item "references")))
         ((and (or chunks references) (not function-calls) (clinker-transcript:message-item-p item)
               (json-string= (json-get item "role") "assistant"))
          (add-chunks (openai-compatible--chat-content (json-get item "content"))))
         ((clinker-transcript:chat-reasoning-item-p item)
          (flush-assistant)
          (setf pending-reasoning (json-get item "content")
                pending-details   (and openrouter-p (json-get item "reasoning_details"))))
         ((and (json-object-p item) (clinker-transcript:function-call-item-p item))
          (push item function-calls))
         ((and (clinker-transcript:message-item-p item)
               (json-string= (json-get item "role") "assistant"))
          (when (or assistant function-calls) (flush-assistant))
          (setf assistant (openai-compatible--chat-message item)))
         (t
          (flush-assistant)
          (let ((message (openai-compatible--chat-input-item item)))
            (when message (push message messages))))))
      (flush-assistant)
      (nreverse messages))))

(defun openai-compatible--chat-system-message (texts)
  "Return one leading Chat Completions system message joining nonempty TEXTS."
  (json-object "role" "system" "content"
   (format nil "~{~A~^~%~%~}" (remove-if-not #'non-empty-string-p texts))))

(defun openai-compatible--chat-cache-breakpoint (message fields)
  "Add FIELDS, a property list of names and values, to MESSAGE's last text part.

String content becomes one text part so the fields have a place. Return true
when MESSAGE had text content to mark, and NIL, leaving MESSAGE unchanged, when
it had none, such as an assistant message carrying only tool calls."
  (let ((content (json-get message "content")))
    (cond ((and (stringp content) (plusp (length content)))
           (setf (gethash "content" message)
                 (json-array (apply #'json-object "type" "text" "text" content fields)))
           t)
          ((and (vectorp content) (plusp (length content))
                (json-object-p (aref content (1- (length content)))))
           (let ((part (aref content (1- (length content)))))
             (loop for (name value) on fields by (lambda (tail) (nthcdr 2 tail))
                   do (setf (gethash name part) value)))
           t)
          (t
           nil))))

(defun openai-compatible--chat-context-message (texts)
  "Return volatile nonempty TEXTS as one trailing Chat Completions user message."
  (let ((content
         (format nil "~{~A~^~%~%~}" (remove-if-not #'non-empty-string-p texts))))
    (when (non-empty-string-p content) (json-object "role" "user" "content" content))))

;;; Streamed content

(defstruct
    (openai-compatible-thinking-state (:constructor openai-compatible--thinking-state ()))
  "Mutable accumulator for one native thinking block."
  (fields (json-object) :type json-object :read-only t)
  (text-stream (make-string-output-stream) :type stream :read-only t)
  (parts nil :type list))

(defstruct
    (openai-compatible-content-state (:constructor openai-compatible--content-state ()))
  "Mutable accumulator for the visible text, the native thinking and the references of one response."
  (text-stream (make-string-output-stream) :type stream :read-only t)
  (text-length 0 :type (integer 0))
  (references nil :type list)
  (thinking-states nil :type list)
  (items nil :type list))

(defun openai-compatible--finish-thinking-text (state)
  "Move the accumulated text of the thinking block STATE into a text part."
  (let ((text (get-output-stream-string (openai-compatible-thinking-state-text-stream state))))
    (when (plusp (length text))
      (push (json-object "type" "text" "text" text)
            (openai-compatible-thinking-state-parts state))))
  nil)

(defun openai-compatible--thinking-block (state)
  "Return the complete native thinking block for STATE."
  (openai-compatible--finish-thinking-text state)
  (let ((fields (openai-compatible-thinking-state-fields state)))
    (setf (gethash "thinking" fields)
          (coerce (reverse (openai-compatible-thinking-state-parts state)) 'vector))
    fields))

(defun openai-compatible--append-thinking (chunk state)
  "Add the streamed thinking CHUNK to the thinking block STATE and return the text of CHUNK."
  (maphash (lambda (name value)
             (unless (string= name "thinking")
               (setf (gethash name (openai-compatible-thinking-state-fields state)) value)))
           chunk)
  (let ((thinking (json-get chunk "thinking")))
    (with-output-to-string (chunk-text)
      (loop for part across (cond ((stringp thinking)
                                   (vector (json-object "type" "text" "text" thinking)))
                                  ((vectorp thinking)
                                   thinking)
                                  (t
                                   #()))
            for text = (and (json-object-p part) (json-get part "text"))
            do (cond ((stringp text)
                      (write-string text (openai-compatible-thinking-state-text-stream state))
                      (write-string text chunk-text))
                     (t
                      (openai-compatible--finish-thinking-text state)
                      (push part (openai-compatible-thinking-state-parts state))))))))

(defun openai-compatible--finish-content (state)
  "Move the accumulated thinking, references and text of STATE into output items.

References are recorded with their positions in the text. Returns all output
items of STATE, with the newest item first."
  (let ((thinking   (openai-compatible-content-state-thinking-states state))
        (references (openai-compatible-content-state-references state))
        (text       (get-output-stream-string (openai-compatible-content-state-text-stream state))))
    (when (or thinking references)
      (let ((item (json-object "type" "reasoning_content")))
        (when thinking
          (setf (gethash "thinking" item)
                (map 'vector #'openai-compatible--thinking-block (reverse thinking))))
        (when references
          (setf (gethash "references" item) (coerce (reverse references) 'vector)))
        (push item (openai-compatible-content-state-items state))))
    (when (plusp (length text))
      (push (json-object "type" "message" "role" "assistant" "content"
                         (json-array (json-object "type" "output_text" "text" text)))
            (openai-compatible-content-state-items state)))
    (setf (openai-compatible-content-state-thinking-states state) nil
          (openai-compatible-content-state-references state)      nil
          (openai-compatible-content-state-text-length state)     0)
    (openai-compatible-content-state-items state)))

(defun openai-compatible--consume-text (text state event-callback)
  "Add the visible TEXT to STATE and report the text to EVENT-CALLBACK."
  (write-string text (openai-compatible-content-state-text-stream state))
  (incf (openai-compatible-content-state-text-length state) (length text))
  (funcall event-callback (make-instance 'assistant-delta-event :text text))
  nil)

(defun openai-compatible--consume-reference (chunk state event-callback)
  "Add the native reference CHUNK to STATE and report the generation to EVENT-CALLBACK."
  (push (json-object "position" (openai-compatible-content-state-text-length state) "reference" chunk)
        (openai-compatible-content-state-references state))
  (funcall event-callback (make-instance 'generation-progress-event))
  nil)

(defun openai-compatible--consume-thinking (chunk state event-callback &key new-block-p)
  "Add the native thinking CHUNK to STATE and report the generation to EVENT-CALLBACK.

CHUNK continues the last thinking block unless NEW-BLOCK-P is true or that block
already has a signature. Thinking after visible text or a reference starts new
output items, because the items must have the order of the chunks."
  (when (or (plusp (openai-compatible-content-state-text-length state))
            (openai-compatible-content-state-references state))
    (openai-compatible--finish-content state))
  (let ((thinking (first (openai-compatible-content-state-thinking-states state))))
    (when (or (null thinking)
              new-block-p
              (json-get (openai-compatible-thinking-state-fields thinking) "signature"))
      (setf thinking (openai-compatible--thinking-state))
      (push thinking (openai-compatible-content-state-thinking-states state)))
    (let ((text (openai-compatible--append-thinking chunk thinking)))
      (funcall event-callback
               (if (plusp (length text))
                   (make-instance 'reasoning-delta-event :text text)
                   (make-instance 'generation-progress-event)))))
  nil)

(defun openai-compatible--consume-content (content state event-callback)
  "Add the delta CONTENT, a string or an array of chunks, to STATE in the order of the chunks.

A thinking block can continue in the next delta. However, two thinking chunks of
one array are two blocks."
  (cond ((stringp content)
         (openai-compatible--consume-text content state event-callback))
        ((vectorp content)
         (loop with thinking-p = nil
               for chunk across content
               when (json-object-p chunk)
                 do (cond ((json-string= (json-get chunk "type") "thinking")
                           (openai-compatible--consume-thinking chunk state event-callback
                                                                :new-block-p thinking-p)
                           (setf thinking-p t))
                          ((json-string= (json-get chunk "type") "reference")
                           (openai-compatible--consume-reference chunk state event-callback))
                          ((stringp (json-get chunk "text"))
                           (openai-compatible--consume-text (json-get chunk "text") state event-callback))))))
  nil)

;;; Streamed tool calls

(defstruct
    (openai-compatible-tool-state (:constructor openai-compatible--tool-state (index)))
  "Mutable accumulator for one Chat Completions tool call."
  (index 0 :type (integer 0) :read-only t)
  (id nil :type (option string))
  (name-stream (make-string-output-stream) :type stream :read-only t)
  (name-character-count 0 :type (integer 0))
  (arguments-stream (make-string-output-stream) :type stream :read-only t)
  (arguments-character-count 0 :type (integer 0))
  (positional-arguments-p nil :type boolean)
  (arguments-object nil :type (option json-object)))

(defun openai-compatible--tool-id-p (value)
  "Return true if VALUE is a nonempty tool ID rather than the string null sentinel."
  (and (non-empty-string-p value) (not (string= value "null"))))

(defun openai-compatible--merge-tool-id (previous fragment)
  "Merge FRAGMENT into PREVIOUS, preserving repeated or cumulative IDs."
  (cond ((not (openai-compatible--tool-id-p fragment))
         previous)
        ((null previous)
         fragment)
        ((string= previous fragment)
         previous)
        ((and (<= (length previous) (length fragment))
              (string= previous fragment :end2 (length previous)))
         fragment)
        (t
         (concatenate 'string previous fragment))))

(defun openai-compatible--argument-value-equal-p (left right)
  "Return true if JSON values LEFT and RIGHT have the same contents."
  (cond ((and (json-object-p left) (json-object-p right))
         (and (= (hash-table-count left) (hash-table-count right))
              (loop for key being the hash-keys of left using (hash-value value)
                    always (multiple-value-bind (other present-p) (gethash key right)
                             (and present-p (openai-compatible--argument-value-equal-p value other))))))
        ((and (vectorp left) (not (stringp left))
              (vectorp right) (not (stringp right)))
         (and (= (length left) (length right))
              (loop for value across left
                    for index from 0
                    always (openai-compatible--argument-value-equal-p value (aref right index)))))
        (t
         (equal left right))))

(defun openai-compatible--argument-array-prefix-p (prefix array)
  "Return true if JSON ARRAY starts with the elements of PREFIX."
  (and (<= (length prefix) (length array))
       (loop for value across prefix
             for index from 0
             always (openai-compatible--argument-value-equal-p value (aref array index)))))

(defun openai-compatible--merge-argument-values (previous fragment)
  "Merge a JSON argument FRAGMENT with PREVIOUS without mutating either value.

Objects merge by key. Strings and arrays may arrive as fragments or cumulative
snapshots. Other values take the latest value."
  (cond ((and (json-object-p previous) (json-object-p fragment))
         (let ((merged (json-object-copy previous)))
           (maphash (lambda (key value)
                      (multiple-value-bind (earlier present-p) (gethash key merged)
                        (setf (gethash key merged)
                              (if present-p
                                  (openai-compatible--merge-argument-values earlier value)
                                  value))))
                    fragment)
           merged))
        ((and (stringp previous) (stringp fragment))
         (if (and (<= (length previous) (length fragment))
                  (string= previous fragment :end2 (length previous)))
             fragment
             (concatenate 'string previous fragment)))
        ((and (vectorp previous) (not (stringp previous))
              (vectorp fragment) (not (stringp fragment)))
         (cond ((openai-compatible--argument-array-prefix-p previous fragment)
                fragment)
               ((openai-compatible--argument-array-prefix-p fragment previous)
                previous)
               (t
                (concatenate 'vector previous fragment))))
        (t
         fragment)))

(defun openai-compatible--append-tool-delta (states index delta)
  "Merge one Chat Completions tool DELTA into STATES and return the state at INDEX.

Arguments are fragments of a JSON string or JSON objects. Object fragments are
merged in stream order."
  (let ((state
         (or (gethash index states)
             (setf (gethash index states) (openai-compatible--tool-state index)))))
    (let* ((function (and (json-object-p delta) (json-get delta "function")))
           (id       (and (json-object-p delta) (json-get delta "id")))
           (name
            (or (and (json-object-p function) (json-get function "name"))
                (and (json-object-p delta) (json-get delta "name"))))
           (arguments
            (or (and (json-object-p function) (json-get function "arguments"))
                (and (json-object-p delta) (json-get delta "arguments")))))
      (setf (openai-compatible-tool-state-id state)
            (openai-compatible--merge-tool-id (openai-compatible-tool-state-id state) id))
      (when (non-empty-string-p name)
        (write-string name (openai-compatible-tool-state-name-stream state))
        (incf (openai-compatible-tool-state-name-character-count state) (length name)))
      (when (stringp arguments)
        (write-string arguments (openai-compatible-tool-state-arguments-stream state))
        (incf (openai-compatible-tool-state-arguments-character-count state)
              (length arguments)))
      (when (json-object-p arguments)
        (setf (openai-compatible-tool-state-arguments-object state)
              (if (openai-compatible-tool-state-arguments-object state)
                  (openai-compatible--merge-argument-values
                   (openai-compatible-tool-state-arguments-object state) arguments)
                  (json-object-copy arguments)))))
    state))

(defun openai-compatible--tool-delta-index (tool states position)
  "Return the index of the tool call in STATES that the delta TOOL belongs to.

A valid index in TOOL has priority. Without an index, an identifier selects the
call with the same identifier, or the last call if that call has no identifier.
Otherwise, a new identifier starts a new call. If TOOL has neither an index nor
an identifier, TOOL continues the call at POSITION, or the last call if POSITION
is NIL."
  (let ((index      (json-get tool "index"))
        (identifier (json-get tool "id"))
        (last-index (when (plusp (hash-table-count states))
                      (loop for index being the hash-keys of states maximize index))))
    (cond ((typep index '(integer 0))
           index)
          ((null last-index)
           (or position 0))
          ((openai-compatible--tool-id-p identifier)
           (or (loop for state being the hash-values of states using (hash-key index)
                     when (equal (openai-compatible-tool-state-id state) identifier)
                       return index)
               (if (openai-compatible-tool-state-id (gethash last-index states))
                   (1+ last-index)
                   last-index)))
          (t
           (or position last-index)))))

(defun openai-compatible--anonymous-tool-delta-p (tool)
  "Return true if TOOL has neither a valid index nor a call identifier."
  (not (or (typep (json-get tool "index") '(integer 0))
           (openai-compatible--tool-id-p (json-get tool "id")))))

(defun openai-compatible--ordered-tool-continuations-p (tools states)
  "Return true if TOOLS continues the arguments of each open call in wire order."
  (and (= (length tools) (hash-table-count states))
       (loop for tool across tools
             for position from 0
             for state = (gethash position states)
             always (and state
                         (if (openai-compatible--anonymous-tool-delta-p tool)
                             (or (plusp (openai-compatible-tool-state-arguments-character-count state))
                                 (openai-compatible-tool-state-arguments-object state))
                             (= position (openai-compatible--tool-delta-index tool states position)))))))

(defun openai-compatible--append-tool-deltas (states delta headers)
  "Merge the tool calls of the Chat Completions DELTA into STATES.

Returns true if DELTA contains tool calls."
  (let* ((tool-calls    (json-get delta "tool_calls"))
         (function-call (json-get delta "function_call"))
         (tools         (cond ((vectorp tool-calls)
                               (remove-if-not #'json-object-p tool-calls))
                              ((json-object-p function-call)
                               (vector function-call))
                              (t
                               #())))
         (parallel-p    (> (length tools) 1)))
    (when (and (> (count-if #'openai-compatible--anonymous-tool-delta-p tools) 1)
               (not (openai-compatible--ordered-tool-continuations-p tools states)))
      (provider--signal-stream-protocol-failure headers
       "The provider streamed several tool call deltas without a clear index or identifier."))
    (loop for tool across tools
          for position from 0
          for index = (openai-compatible--tool-delta-index tool states (when parallel-p position))
          do (when (and (/= index position) (< index (length tools))
                        (openai-compatible--anonymous-tool-delta-p (aref tools index)))
               (provider--signal-stream-protocol-failure headers
                "The index or ID of a tool call conflicts with the position of another delta."))
             (let ((state (openai-compatible--append-tool-delta states index tool)))
               (when (and parallel-p (openai-compatible--anonymous-tool-delta-p tool))
                 (setf (openai-compatible-tool-state-positional-arguments-p state) t))))
    (plusp (length tools))))

(defun openai-compatible--stream-tool-states (states)
  "Return accumulated tool STATES in wire index order."
  (sort
   (loop for state being the hash-values of states
         collect state)
   #'< :key #'openai-compatible-tool-state-index))

(defun openai-compatible--function-call-item (state headers)
  "Return one complete normalized Responses function-call item from STATE.

String fragments of the arguments have priority over an argument object, because
an empty object can be sent before the fragments."
  (let ((id     (openai-compatible-tool-state-id state))
        (name
         (get-output-stream-string (openai-compatible-tool-state-name-stream state)))
        (arguments
         (get-output-stream-string
          (openai-compatible-tool-state-arguments-stream state)))
        (object (openai-compatible-tool-state-arguments-object state)))
    (unless (and (openai-compatible--tool-id-p id) (non-empty-string-p name))
      (provider--signal-stream-protocol-failure headers
       "The provider returned an incomplete tool call."))
    ;; Check the assembled string once. Two complete objects cannot be fragments of one call.
    (when (and (openai-compatible-tool-state-positional-arguments-p state)
               (plusp (length arguments))
               (not (json-object-source-p arguments)))
      (provider--signal-stream-protocol-failure headers
       "The tool arguments grouped by position do not form one JSON object."))
    (json-object "type" "function_call" "call_id" id "name" name "arguments"
     (cond ((plusp (length arguments))
            arguments)
           (object
            (json-encode object))
           (t
            "{}")))))

(defparameter *openrouter-reasoning-detail-limit* 4096
  "The most reasoning detail objects retained from one OpenRouter response.")

(defparameter *openrouter-reasoning-detail-byte-limit* (* 1024 1024)
  "The maximum UTF-8 size of the compact array, including brackets and commas.")

(defun openrouter--reasoning-details-size-error (headers)
  "Signal that the retained reasoning details exceed the encoded size limit."
  (error 'response-stream-limit-error :message    "OpenRouter reasoning details exceed the size limit."
                                      :request-id (provider--response-request-id headers)))

(defun openrouter--reasoning-detail-budget (detail remaining headers)
  "Subtract the encoded size of DETAIL from REMAINING or signal a provider failure."
  (unless (json-object-p detail)
    (provider--signal-stream-protocol-failure headers
     "OpenRouter reasoning details must be JSON objects."))
  (when (< remaining 2)
    (openrouter--reasoning-details-size-error headers))
  (handler-case
      ;; The structural bounds apply before Argo encodes unknown fields.
      ;; Use the ingress limits recommended by Argo for depth and number length.
      (let* ((limits (argo:make-json-limits
                      :maximum-characters                  remaining
                      :maximum-depth                       64
                      :maximum-nodes                       remaining
                      :maximum-aggregate-string-characters remaining
                      :maximum-array-elements              remaining
                      :maximum-object-members              remaining
                      :maximum-number-characters           256))
             (bytes  (length (argo:json-encode-utf8 detail :limits limits :false-value *json-decoded-false*))))
        (when (> bytes remaining)
          (openrouter--reasoning-details-size-error headers))
        (- remaining bytes))
    (argo:json-limit-exceeded ()
      (openrouter--reasoning-details-size-error headers))
    (argo:json-error ()
      (provider--signal-stream-protocol-failure headers "OpenRouter returned invalid reasoning details."))))

(defun openrouter--reasoning-fragment-field (previous fragment)
  "Return the appendable field if FRAGMENT continues PREVIOUS, or NIL."
  (let* ((type   (json-get fragment "type"))
         (field  (cond ((json-string= type "reasoning.text")
                        "text")
                       ((json-string= type "reasoning.summary")
                        "summary")))
         (old-id (and previous (gethash "id" previous)))
         (new-id (gethash "id" fragment)))
    (when (and field previous
               (equal type (json-get previous "type"))
               (equal (gethash "index" previous) (gethash "index" fragment))
               (or (null old-id) (null new-id) (equal old-id new-id)))
      field)))

(defun openrouter--reasoning-value-size (value)
  "Return the encoded byte size of an already validated JSON VALUE."
  (length (argo:json-encode-utf8 value :false-value *json-decoded-false*)))

(defun openrouter--reasoning-value-sizes (detail)
  "Return cached encoded value sizes for the validated fields of DETAIL."
  (let ((sizes (make-hash-table :test #'equal)))
    (maphash (lambda (key value)
               (setf (gethash key sizes) (openrouter--reasoning-value-size value)))
             detail)
    sizes))

(defun openrouter--append-reasoning-text (previous fragment)
  "Append FRAGMENT to an owned, geometrically growing copy of PREVIOUS."
  (let ((buffer (if (and (stringp previous) (adjustable-array-p previous)
                         (array-has-fill-pointer-p previous))
                    previous
                    (let* ((length (if (stringp previous) (length previous) 0))
                           (copy   (make-array (max 64 length) :element-type 'character
                                                              :adjustable t :fill-pointer length)))
                      (when (stringp previous) (replace copy previous))
                      copy))))
    (loop for character across fragment
          do (vector-push-extend character buffer (max 64 (array-total-size buffer))))
    buffer))

(defun openrouter--merge-reasoning-detail (previous fragment &key field sizes remaining headers)
  "Merge FRAGMENT into owned PREVIOUS using cached SIZES and return the byte budget."
  (let ((updates nil))
    (maphash
     (lambda (key value)
       (when (or value (not (nth-value 1 (gethash key previous))))
         (multiple-value-bind (old-size present-p) (gethash key sizes)
           (let* ((append-p (and (string= key field) (stringp value)))
                  (new-size (openrouter--reasoning-value-size value))
                  (size     (if (and append-p (stringp (gethash key previous)))
                                (+ old-size (- new-size 2))
                                new-size)))
             ;; A new member adds its quoted key, colon and comma. PREVIOUS has a type.
             (decf remaining (- size (if present-p old-size 0)))
             (unless present-p
               (decf remaining (+ (openrouter--reasoning-value-size key) 2)))
             (push (list key value size append-p) updates)))))
     fragment)
    (when (minusp remaining)
      (openrouter--reasoning-details-size-error headers))
    (dolist (update updates)
      (destructuring-bind (key value size append-p) update
        (setf (gethash key previous)
              (if append-p (openrouter--append-reasoning-text (gethash key previous) value) value)
              (gethash key sizes) size)))
    remaining))

(defun openrouter--append-reasoning-details (delta retained remaining &key headers sizes)
  "Merge DELTA into RETAINED. Return the byte budget and the last entry's value SIZES."
  (multiple-value-bind (details present-p) (json-get-present delta "reasoning_details")
    (when present-p
      (unless (and (vectorp details) (not (stringp details)))
        (provider--signal-stream-protocol-failure headers
         "OpenRouter reasoning_details must be a JSON array."))
      (loop with maximum = (- *openrouter-reasoning-detail-byte-limit* 2)
            for detail across details
            for budget = (openrouter--reasoning-detail-budget detail maximum headers)
            for previous = (when (plusp (length retained)) (aref retained (1- (length retained))))
            for field = (openrouter--reasoning-fragment-field previous detail)
            do (if field
                   (progn
                     (unless sizes (setf sizes (openrouter--reasoning-value-sizes previous)))
                     (setf remaining (openrouter--merge-reasoning-detail
                                      previous detail :field field :sizes sizes :remaining remaining :headers headers)))
                   (progn
                     (when (>= (length retained) *openrouter-reasoning-detail-limit*)
                       (error 'response-stream-limit-error
                              :message    "OpenRouter returned too many reasoning details."
                              :request-id (provider--response-request-id headers)))
                     (when (plusp (length retained)) (decf remaining))
                     (decf remaining (- maximum budget))
                     (when (minusp remaining) (openrouter--reasoning-details-size-error headers))
                     (vector-push-extend (json-object-copy detail) retained)
                     (setf sizes nil)))))
    (values remaining sizes)))

(defun openrouter--finish-reasoning-details (retained)
  "Return RETAINED as a vector after freezing each appendable text buffer once."
  (map 'vector
       (lambda (detail)
         (let* ((type  (json-get detail "type"))
                (field (cond ((json-string= type "reasoning.text")
                              "text")
                             ((json-string= type "reasoning.summary")
                              "summary")))
                (text  (and field (json-get detail field))))
           (when (and (stringp text) (array-has-fill-pointer-p text))
             (setf (gethash field detail) (subseq text 0))))
         detail)
       retained))

(defun openai-compatible--repetition-p (reason)
  "Return true if the provider reported a repetition loop in REASON."
  (and (stringp reason)
       (or (string-equal reason "repetition") (string-equal reason "repetition_detected"))))

(defun openai-compatible--truncated-p (finish-reason)
  "Return true if FINISH-REASON says that a token limit ended the response."
  (not (null (member finish-reason
                     '("length" "max_tokens" "max_output_tokens" "model_context_window_exceeded")
                     :test #'equal))))

(defun openai-compatible--complete-sse-data-p (data)
  "Return true if DATA is a complete JSON object or the Chat Completions end marker."
  (or (string= data "[DONE]") (json-object-source-p data)))

(defstruct (openai-compatible-reasoning-state
            (:constructor openai-compatible--reasoning-state ()))
  "Track a possible cumulative reasoning run for one field."
  (previous nil :type (option string))
  (cumulative-p nil :type boolean))

(defun openai-compatible--minimax-name-p (name)
  "Return true if NAME identifies a MiniMax provider or model."
  (when (stringp name)
    (labels ((matches-p (start)
               "Return true if NAME starts a MiniMax component at START."
               (let ((end (+ start 7)))
                 (and (<= end (length name))
                      (string-equal name "minimax" :start1 start :end1 end)
                      (or (= end (length name))
                          (find (char name end) "-/" :test #'char=))))))
      (let ((slash (position #\/ name :from-end t)))
        (not (null (or (matches-p 0) (and slash (matches-p (1+ slash))))))))))

(defun openai-compatible--minimax-reasoning-p (provider metadata)
  "Return true if PROVIDER or the requested or response model identifies MiniMax."
  (or (openai-compatible--minimax-name-p (string (provider-family provider)))
      (openai-compatible--minimax-name-p
       (if (non-empty-string-p *provider-request-model*)
           *provider-request-model*
           (provider-response-metadata-model metadata)))))

(defun openai-compatible--reasoning-delta (reasoning state)
  "Return the new text in REASONING using the possible snapshot history in STATE.

A strict prefix extension starts a cumulative run. Equal chunks before that
point are treated as incremental. A non-prefix chunk starts a new run."
  (let* ((previous    (openai-compatible-reasoning-state-previous state))
         (extension-p (and previous
                           (< (length previous) (length reasoning))
                           (string= previous reasoning :end2 (length previous))))
         (repeated-p  (and previous
                           (openai-compatible-reasoning-state-cumulative-p state)
                           (string= previous reasoning)))
         (delta       (cond (extension-p
                             (subseq reasoning (length previous)))
                            (repeated-p
                             nil)
                            (t
                             reasoning))))
    (setf (openai-compatible-reasoning-state-previous state) reasoning
          (openai-compatible-reasoning-state-cumulative-p state)
          (or extension-p repeated-p))
    delta))

(defmethod provider-consume-stream
           ((provider chat-completions-provider) stream event-callback &key headers)
  "Consume a Chat Completions SSE stream into a provider result.

After a validated finish reason, accept either [DONE] or a clean end of stream.
Read the trailing usage before reporting a truncated response."
  (let ((response-id      nil)
        (metadata         (make-instance 'provider-response-metadata))
        (usage            nil)
        (finish-reason    nil)
        (content-state    (openai-compatible--content-state))
        (reasoning-stream (make-string-output-stream))
        (reasoning-states (make-hash-table :test #'equal))
        (openrouter-p     (eq (provider-family provider) ':openrouter))
        (details          (make-array 0 :adjustable t :fill-pointer 0))
        (detail-budget    (- *openrouter-reasoning-detail-byte-limit* 2))
        (detail-sizes     nil)
        (tool-states      (make-hash-table :test #'equal))
        (completed-p      nil))
    (loop until completed-p
          ;; Some compatible gateways omit blank lines between complete chunks.
          for data = (provider--read-sse-data
                      stream headers :complete-data-p #'openai-compatible--complete-sse-data-p)
          do (cond
              ((or (eq data *sse-end-of-stream*) (string= data "[DONE]"))
               (if finish-reason
                   (setf completed-p t)
                   (provider--signal-stream-interruption headers
                    "The provider stream ended before a validated finish reason.")))
              (t
               (let* ((event (provider--decode-sse-data data headers))
                      (event-usage
                       (and (json-object-p event) (json-get event "usage")
                            (provider-usage-complete provider (json-get event "usage"))))
                      (error-object
                       (and (json-object-p event)
                            (provider--event-error-object event))))
                 (when (json-object-p event)
                   (setf metadata
                         (provider--observe-response-metadata
                          provider metadata event-callback :model (json-get event "model")
                          :usage                                  event-usage)))
                 (when error-object
                   (provider--signal-event-failure event :type "error" :data data
                    :headers headers :response-id response-id))
                 (when (json-object-p event)
                   (let ((event-id (json-get event "id")))
                     (when (non-empty-string-p event-id) (setf response-id event-id))
                     (when event-usage (setf usage event-usage)))
                   (let ((choices (json-get event "choices")))
                     (if (vectorp choices)
                         (loop for choice across choices
                               when (json-object-p choice)
                               do (let* ((delta
                                          (or (json-get choice "delta")
                                              (json-get choice "message")))
                                         (reasoning-field
                                          (and (json-object-p delta)
                                               (find-if (lambda (field) (json-get delta field))
                                                        '("reasoning_content" "reasoning" "thinking"))))
                                         (reasoning (and reasoning-field (json-get delta reasoning-field)))
                                         (finish    (json-get choice "finish_reason")))
                                    (when (or (openai-compatible--repetition-p finish)
                                              (openai-compatible--repetition-p (json-get choice "stop_reason")))
                                      (error 'provider-repetition-error
                                             :message     "The provider stopped a repetition loop."
                                             :code        "reasoning_repeat"
                                             :request-id  (provider--condition-string
                                                           (provider--response-request-id headers))
                                             :response-id (provider--condition-string response-id)))
                                    (setf metadata
                                          (provider--observe-response-metadata
                                           provider metadata event-callback :finish-reason finish))
                                    (when (json-object-p delta)
                                      (openai-compatible--consume-content
                                       (json-get delta "content") content-state event-callback))
                                    (when (stringp reasoning)
                                      (let ((text
                                              (if (and (plusp (length reasoning))
                                                       (openai-compatible--minimax-reasoning-p provider metadata))
                                                  (openai-compatible--reasoning-delta
                                                   reasoning
                                                   (or (gethash reasoning-field reasoning-states)
                                                       (setf (gethash reasoning-field reasoning-states)
                                                             (openai-compatible--reasoning-state))))
                                                  reasoning)))
                                        (when text
                                          (write-string text reasoning-stream)
                                          (funcall event-callback
                                                   (make-instance 'reasoning-delta-event :text text)))))
                                    (when (json-object-p delta)
                                      (when openrouter-p
                                        (multiple-value-setq (detail-budget detail-sizes)
                                          (openrouter--append-reasoning-details
                                           delta details detail-budget :headers headers :sizes detail-sizes)))
                                      (when (openai-compatible--append-tool-deltas tool-states delta headers)
                                        (funcall event-callback
                                                 (make-instance 'generation-progress-event))))
                                    (when finish
                                      (unless (non-empty-string-p finish)
                                        (provider--signal-invalid-terminal-reason
                                         finish headers :response-id response-id))
                                      (cond
                                       ((or (openai-compatible--truncated-p finish)
                                            (member finish
                                                    '("stop" "tool_calls" "function_call")
                                                    :test #'string=))
                                        (setf finish-reason finish))
                                       ((string= finish "error")
                                        (provider--signal-generation-failure
                                         headers :response-id response-id))
                                       (t
                                        (provider--signal-invalid-terminal-reason
                                         finish headers :response-id
                                         response-id))))) (funcall event-callback
                                                                   (make-instance
                                                                    'provider-progress-event))))))))))
    (when (openai-compatible--truncated-p finish-reason)
      (provider--signal-incomplete-terminal finish-reason headers :response-id response-id))
    (let ((output-items   nil)
          (reasoning-text (get-output-stream-string reasoning-stream)))
      (when (or (plusp (length details)) (plusp (length reasoning-text)))
        (let ((item (json-object "type" "reasoning_content")))
          (when (plusp (length reasoning-text))
            (setf (gethash "content" item) reasoning-text))
          (when (plusp (length details))
            (setf (gethash "reasoning_details" item) (openrouter--finish-reasoning-details details)))
          (push item output-items)))
      (setf output-items (append (openai-compatible--finish-content content-state) output-items))
      (let* ((states (openai-compatible--stream-tool-states tool-states))
             (tool-call-p
              (some
               (lambda (state)
                 (plusp (openai-compatible-tool-state-name-character-count state)))
               states)))
        (dolist (state states)
          (let ((item (openai-compatible--function-call-item state headers)))
            (provider-normalize-output-item provider item)
            (push item output-items)))
        (setf output-items (nreverse output-items))
        (dolist (item output-items)
          (funcall event-callback (make-instance 'provider-item-event :item item)))
        (let ((turn-completion
                 (if tool-call-p ':continue ':end)))
          (funcall event-callback
                   (make-instance 'provider-completed-event :response-id response-id
                                  :usage usage :metadata metadata :turn-completion turn-completion))
          (make-instance 'provider-result :response-id response-id :output-items
                         output-items :tool-calls
                         (remove-if-not #'clinker-transcript:function-call-item-p
                                        output-items)
                         :usage usage :metadata metadata :turn-state nil :turn-completion
                         turn-completion))))))

(defmethod provider-wire-tools ((provider chat-completions-provider) (tools vector))
  "Encode projected namespaces as Chat Completions function declarations."
  (declare (ignore provider))
  (openai-compatible--wire-tools tools))
