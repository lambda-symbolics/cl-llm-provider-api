(in-package #:cl-llm-provider-api)

;;;; -- Encoded Request Analysis --

(defgeneric provider-request-body (provider request)
  (:documentation "Return the token-bearing body of REQUEST, retaining unknown envelopes intact."))

(defgeneric provider-request-history (provider request)
  (:documentation
   "Return REQUEST's encoded history vector and its field name, or two NIL values.
Unknown transports have no assumed history field."))

(defgeneric provider-request-output-paths (provider)
  (:documentation
   "Return supported output-limit paths, with the field used for writing first.
Paths are field-name lists relative to PROVIDER-REQUEST-BODY. NIL means that
remote output enforcement is unknown."))

(defgeneric provider-request-output-limits (provider request)
  (:documentation "Return the positive output limits encoded in REQUEST, without host policy."))

(defgeneric provider-request-with-output-ceiling (provider request ceiling)
  (:documentation
   "Return a request-local copy with CEILING in the supported output field.
Unknown or non-supporting transports retain their original request. Envelope
adapters specialize this operation to copy routing fields and delegate on the body."))

(defgeneric provider-request-context-body (provider request)
  (:documentation
   "Return REQUEST's body for measured-input comparison, without cache or output controls.
Unknown transports retain their complete request rather than discarding fields."))

(defgeneric provider-request-cache-breakpoints (provider request)
  (:documentation
   "Return explicit cache marker paths and lifetimes relative to REQUEST's body.
Unknown transports report no assumed markers."))

(defgeneric provider-request-image-p (provider value)
  (:documentation "Return whether JSON object VALUE represents image input for PROVIDER."))

(defun provider-request-fingerprint (value)
  "Return VALUE's JSON digest and character count without retaining prompt text."
  (let ((text (json-encode value)))
    (list (ironclad:byte-array-to-hex-string
           (ironclad:digest-sequence :sha256 (babel:string-to-octets text :encoding :utf-8)))
          (length text))))

(defun provider-cache-wire-plan (provider request &key (volatile-items 0))
  "Fingerprint the final REQUEST, keeping only digests, counts and cache marker metadata.
FIELDS are sorted by name. ITEMS follow the declared wire history; PREFIX-ITEMS
excludes the volatile tail. Unknown transports retain opaque fields without
assuming history or marker semantics."
  (let ((body (provider-request-body provider request)))
    (multiple-value-bind (history sequence) (provider-request-history provider request)
      (let ((items (and history (map 'list #'provider-request-fingerprint history))))
        (list :fields
              (sort (loop for name being the hash-keys of body using (hash-value value)
                          unless (equal name sequence)
                            collect (cons name (provider-request-fingerprint value)))
                    #'string< :key #'first)
              :items        items
              :prefix-items (max 0 (- (length items) volatile-items))
              :breakpoints  (provider-request-cache-breakpoints provider request))))))

(defun provider-cache-wire-change (previous current)
  "Describe fields, reusable-prefix changes and marker movement between wire plans.
Return NIL if a plan is absent. Appends and changes confined to the old volatile
tail do not change its reusable prefix; truncation does. Retain no prompt text."
  (when (and previous current)
    (let* ((old-fields (getf previous :fields))
           (new-fields (getf current :fields))
           (old-items  (getf previous :items))
           (reusable   (subseq old-items 0 (min (getf previous :prefix-items (length old-items))
                                               (length old-items))))
           (new-items  (getf current :items))
           (names      (remove-duplicates (mapcar #'first (append old-fields new-fields))
                                          :test #'string=)))
      (list :fields
            (sort (remove-if (lambda (name)
                               (equal (assoc name old-fields :test #'string=)
                                      (assoc name new-fields :test #'string=)))
                             names)
                  #'string<)
            :first-changed-item
            (or (loop for old in reusable
                      for new in new-items
                      for index from 0
                      unless (equal old new) return index)
                (and (< (length new-items) (length reusable)) (length new-items)))
            :items               (length new-items)
            :breakpoints-moved-p (not (equal (getf previous :breakpoints)
                                             (getf current :breakpoints)))))))

(defmethod provider-request-body ((provider model-provider) (request hash-table))
  "Keep an unknown request intact."
  (declare (ignore provider))
  request)

(defmethod provider-request-history ((provider model-provider) (request hash-table))
  "Do not infer conversation history from an unknown transport's field names."
  (declare (ignore provider request))
  (values nil nil))

(defmethod provider-request-output-paths ((provider model-provider))
  "Do not claim remote output enforcement for an unknown transport."
  (declare (ignore provider))
  nil)

(defmethod provider-request-output-limits ((provider model-provider) (request hash-table))
  "Read declared and common positive limits without choosing host min/max policy."
  (let* ((body  (provider-request-body provider request))
         (paths (remove-duplicates
                 (append (provider-request-output-paths provider)
                         '(("max_output_tokens") ("max_completion_tokens") ("max_tokens")
                           ("generationConfig" "maxOutputTokens")))
                 :test #'equal)))
    (remove-if-not (lambda (value) (and (integerp value) (plusp value)))
                   (mapcar (lambda (path) (request-analysis--path-value body path)) paths))))

(defmethod provider-request-with-output-ceiling
    ((provider model-provider) (request hash-table) (ceiling integer))
  "Copy the supported output path without changing caller-owned nested settings."
  (let ((path (first (provider-request-output-paths provider))))
    (if (and path (provider-output-ceiling-p provider))
        (request-analysis--with-path request path ceiling)
        request)))

(defmethod provider-request-context-body ((provider model-provider) (request hash-table))
  "Keep every unknown transport field in measured-input comparison."
  (declare (ignore provider))
  request)

(defmethod provider-request-cache-breakpoints ((provider model-provider) (request hash-table))
  "Do not infer cache behavior from unknown fields."
  (declare (ignore provider request))
  nil)

(defmethod provider-request-image-p ((provider model-provider) (value hash-table))
  "Recognize common image forms conservatively when the transport is unknown."
  (declare (ignore provider))
  (let ((type (json-get value "type"))
        (mime (or (json-get value "mimeType") (json-get value "mime_type"))))
    (not (null (or (member type '("image" "input_image" "image_url") :test #'equal)
                   (and (stringp mime) (uiop:string-prefix-p "image/" mime)))))))

(defun request-analysis--characters (value image-weight)
  "Return the character weight of VALUE and whether it includes non-text data.
For each object and string, IMAGE-WEIGHT returns an optional replacement weight
and an uncertainty flag. The path runs from the object back to the root."
  (labels ((walk (value path owner)
             (typecase value
               (hash-table
                (multiple-value-bind (weight image-p) (funcall image-weight value path owner)
                  (if weight
                      (values weight t)
                      (let ((characters 2) (non-text-p image-p))
                        (maphash
                         (lambda (key item)
                           (multiple-value-bind (count uncertain-p)
                               (walk item (cons key path) value)
                             (incf characters (+ 4 (length (princ-to-string key)) count))
                             (when (or uncertain-p (equal key "encrypted_content"))
                               (setf non-text-p t))))
                         value)
                        (values characters non-text-p)))))
               (string
                (multiple-value-bind (weight image-p) (funcall image-weight value path owner)
                  (values (or weight (+ 2 (length value))) image-p)))
               (vector
                (let ((characters 2) (non-text-p nil))
                  (loop for item across value for index from 0
                        do (multiple-value-bind (count uncertain-p)
                               (walk item (cons index path) owner)
                             (incf characters (1+ count))
                             (when uncertain-p (setf non-text-p t))))
                  (values characters non-text-p)))
               (t
                (values (length (princ-to-string value)) nil)))))
    (walk value nil nil)))

(defun provider-request-characters (provider value &key image-characters)
  "Return the encoded character weight of VALUE and whether it includes non-text data.
Charge IMAGE-CHARACTERS only at image positions in the wire format of PROVIDER.
If PROVIDER is NIL, count all of VALUE as ordinary JSON."
  (flet ((image-weight (item path owner)
           (cond
             ((null provider)
              (values nil nil))
             ((stringp item)
              (let ((image-p (request-analysis--image-string-p provider path)))
                (values (when image-p image-characters) image-p)))
             (t
              (let ((image-p (provider-request-image-p provider item)))
                (values (when (and image-p image-characters
                                   (request-analysis--image-location-p provider path owner))
                          image-characters)
                        image-p))))))
    (request-analysis--characters value #'image-weight)))

(defun portable-history-characters (items &key image-characters)
  "Return the character weight of portable transcript ITEMS and a non-text flag.
Count the enclosing array once. Charge IMAGE-CHARACTERS only for direct image
parts of messages and function outputs, before any provider projection."
  (flet ((image-weight (object path owner)
           (when (and (json-object-p object)
                      (equal (json-get object "type") "input_image")
                      (integerp (first path)) (integerp (third path)) (null (cdddr path))
                      (or (and (equal (second path) "content")
                               (clinker-transcript:message-item-p owner))
                          (and (equal (second path) "output")
                               (clinker-transcript:function-call-output-item-p owner))))
             (values image-characters t))))
    (request-analysis--characters (coerce items 'vector) #'image-weight)))

(defun request-analysis--path-value (object path)
  "Read a field/index PATH, returning NIL for absent objects or array positions."
  (reduce (lambda (value field)
            (cond
              ((and (integerp field) (vectorp value) (not (stringp value))
                    (<= 0 field) (< field (length value)))
               (aref value field))
              ((and (stringp field) (json-object-p value))
               (json-get value field))
              (t
               nil)))
          path :initial-value object))

(defun request-analysis--with-path (object path value)
  "Copy each object on PATH before installing VALUE."
  (let ((copy (if (json-object-p object) (json-object-copy object) (json-object))))
    (setf (gethash (first path) copy)
          (if (rest path)
              (request-analysis--with-path (json-get copy (first path)) (rest path) value)
              value))
    copy))

(defun request-analysis--history (provider request field)
  "Return the history vector and FIELD when the declared sequence is present."
  (let ((items (json-get (provider-request-body provider request) field)))
    (if (and (vectorp items) (not (stringp items)))
        (values items field)
        (values nil nil))))

(defun request-analysis--context-body (provider request)
  "Copy input while excluding only declared wire cache annotations and output controls."
  (labels ((copy-value (value)
             (typecase value
               (hash-table
                (let ((copy (json-object)))
                  (maphash (lambda (key item) (setf (gethash key copy) (copy-value item))) value)
                  copy))
               (string
                value)
               (vector
                (map 'vector #'copy-value value))
               (t
                value))))
    (let ((body (copy-value (provider-request-body provider request))))
      (dolist (field '("stream" "stream_options" "store" "max_output_tokens"
                       "max_completion_tokens" "max_tokens" "prompt_cache_key"
                       "prompt_cache_retention"))
        (remhash field body))
      (dolist (path (provider-request-output-paths provider))
        (request-analysis--remove-path body path))
      (dolist (marker (provider-request-cache-breakpoints provider request))
        (let ((object (request-analysis--path-value body (first marker))))
          (when (json-object-p object) (remhash "cache_control" object))))
      body)))

(defun request-analysis--cache-breakpoints (body &key history-field system-field request-p tools-p)
  "Read ephemeral controls only at the encoder's declared annotation positions."
  (labels ((marker (object path)
             (when (json-object-p object)
               (let ((control (json-get object "cache_control")))
                 (when (and (json-object-p control) (equal (json-get control "type") "ephemeral"))
                   (list (list path (json-get control "ttl")))))))

           (array-markers (items path)
             (when (and (vectorp items) (not (stringp items)))
               (loop for item across items for index from 0
                     append (marker item (append path (list index)))))))
    (append (when request-p (marker body nil))
            (when tools-p (array-markers (json-get body "tools") '("tools")))
            (when system-field (array-markers (json-get body system-field) (list system-field)))
            (when history-field
              (let ((messages (json-get body history-field)))
                (when (and (vectorp messages) (not (stringp messages)))
                  (loop for message across messages for index from 0
                        when (json-object-p message)
                          append (array-markers (json-get message "content")
                                                (list history-field index "content")))))))))

(defun request-analysis--remove-path (object path)
  "Remove PATH in a private copy, pruning empty parent objects."
  (when (json-object-p object)
    (let ((field (first path)))
      (if (rest path)
          (let ((child (json-get object field)))
            (request-analysis--remove-path child (rest path))
            (when (and (json-object-p child) (zerop (hash-table-count child)))
              (remhash field object)))
          (remhash field object))))
  object)

(defgeneric request-analysis--image-location-p (provider path owner)
  (:documentation "Return whether reverse PATH identifies an encoder-declared image part.
OWNER is the nearest enclosing JSON object, if any."))

(defmethod request-analysis--image-location-p ((provider model-provider) path owner)
  "Count unknown wire objects in full, including root image-shaped JSON."
  (declare (ignore provider path owner))
  nil)

(defgeneric request-analysis--image-string-p (provider path)
  (:documentation "Return whether reverse PATH identifies a string that is itself an encoded image."))

(defmethod request-analysis--image-string-p ((provider model-provider) path)
  "Most encoders wrap images in objects, so count strings in full."
  (declare (ignore provider path))
  nil)

(defun request-analysis--content-image-location-p (path history-field part-field)
  "Recognize direct parts, history vectors and encoded history/content array paths."
  (block nil
    (when (or (null path) (and (integerp (first path)) (null (rest path))))
      (return t))
    (let ((tail      path)
          (content-p nil))
      (loop while (and (integerp (first tail)) (equal (second tail) part-field))
            do (setf tail (nthcdr 2 tail) content-p t))
      (and content-p
           (or (null tail)
               (and (integerp (first tail))
                    (or (null (rest tail))
                        (and (equal (second tail) history-field) (null (nthcdr 2 tail))))))
           t))))
