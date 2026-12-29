(in-package #:cl-llm-provider-api)

;;;; -- JSON Schema Helpers --

(defun provider-object-schema (properties required)
  "Return a closed JSON object schema with PROPERTIES and REQUIRED names."
  (json-object "type" "object" "properties" properties
               "required" (coerce required 'vector)
               "additionalProperties" *json-decoded-false*))

(defun provider-open-object-schema (properties &key required)
  "Return an open JSON object schema with optional REQUIRED names."
  (let ((schema (json-object "type" "object" "properties" properties)))
    (when required
      (setf (gethash "required" schema) (coerce required 'vector)))
    schema))

(defun provider-array-schema (items &optional description)
  "Return an array schema whose elements follow ITEMS.

DESCRIPTION, when non-NIL, is included in the schema."
  (let ((schema (json-object "type" "array" "items" items)))
    (when description
      (setf (gethash "description" schema) description))
    schema))

(defun provider-enum-schema (values &optional description)
  "Return a string enum schema containing VALUES.

VALUES may be a list or vector. DESCRIPTION, when non-NIL, is included."
  (let ((schema (json-object "type" "string" "enum" (coerce values 'vector))))
    (when description
      (setf (gethash "description" schema) description))
    schema))

(defun provider-string-property (description)
  "Return a documented string property schema."
  (json-object "type" "string" "description" description))

(defun provider-integer-property (description)
  "Return a documented integer property schema."
  (json-object "type" "integer" "description" description))

(defun provider-boolean-property (description)
  "Return a documented boolean property schema."
  (json-object "type" "boolean" "description" description))

(defun provider-schema-required-names (schema)
  "Return well-formed top-level required names from SCHEMA.

Strings are rejected even though they are vectors, because a JSON string is
not a required-name array."
  (let ((required (and (hash-table-p schema) (gethash "required" schema))))
    (cond ((and (vectorp required) (not (stringp required))
                (every #'stringp required))
           (coerce required 'list))
          ((and (listp required) (every #'stringp required))
           required)
          (t
           nil))))

(defun provider-schema-required-groups (schema)
  "Return complete alternative required-name groups from SCHEMA."
  (let* ((base         (provider-schema-required-names schema))
         (alternatives (and (hash-table-p schema)
                            (or (gethash "oneOf" schema)
                                (gethash "anyOf" schema))))
         (schemas      (cond ((and (vectorp alternatives)
                                   (not (stringp alternatives)))
                              (coerce alternatives 'list))
                             ((listp alternatives)
                              alternatives)
                             (t
                              nil))))
    (if schemas
        (mapcar (lambda (alternative)
                  (remove-duplicates
                   (append base (provider-schema-required-names alternative))
                   :test #'string=))
                schemas)
        (list base))))

(defun provider-schema--missing-required-groups (schema arguments)
  "Return each required group's absent names, preserving schema order."
  (mapcar (lambda (group)
            (remove-if (lambda (name) (nth-value 1 (gethash name arguments))) group))
          (provider-schema-required-groups schema)))

(defun provider-schema-missing-required-names (schema arguments)
  "Return missing required names, or a :ONE-OF diagnostic, for ARGUMENTS.

Presence is determined by hash-table presence, so false and null values count
as supplied. Malformed schemas contribute no requirements."
  (let ((missing (provider-schema--missing-required-groups schema arguments)))
    (cond ((some #'null missing)
           nil)
          ((and (rest missing)
                (every (lambda (group) (= (length group) 1)) missing))
           (cons :one-of (mapcar #'first missing)))
          (t
           (first (sort missing #'< :key #'length))))))

(defun provider-schema-argument-placeholder (schema)
  "Return a conservative JSON placeholder matching property SCHEMA."
  (let ((enumeration (and (hash-table-p schema) (gethash "enum" schema)))
        (type        (and (hash-table-p schema) (gethash "type" schema))))
    (cond
      ((and (vectorp enumeration)
            (not (stringp enumeration))
            (plusp (length enumeration)))
       (aref enumeration 0))
      ((equal type "string")
       "")
      ((member type '("integer" "number") :test #'equal)
       0)
      ((equal type "boolean")
       *json-decoded-false*)
      ((equal type "array")
       #())
      ((equal type "object")
       (json-object))
      (t
       nil))))

(defun provider-call-canonical-name (call)
  "Return the dotted or bare canonical name carried by JSON CALL."
  (let ((namespace (gethash "namespace" call))
        (name      (or (gethash "name" call) "")))
    (if (and (stringp namespace) (plusp (length namespace)))
        (format nil "~A.~A" namespace name)
        name)))

(defun provider-group-tool-schemas
    (tools &key (canonical-names nil canonical-names-supplied-p) namespace-function
             schema-function name-function description-function)
  "Group TOOL schemas into ordered namespace declarations.

Namespace and tool callback results are used without reordering. NAME-FUNCTION
returns the local name used when CANONICAL-NAMES is supplied. A supplied NIL
CANONICAL-NAMES selects no tools; omitting the keyword selects all tools.
DESCRIPTION-FUNCTION is called once per namespace, after grouping."
  (let ((groups   (make-hash-table :test #'equal))
        (order    '())
        (filter-p canonical-names-supplied-p))
    (dolist (tool tools)
      (let* ((namespace (funcall namespace-function tool))
             (name      (and name-function (funcall name-function tool)))
             (canonical (and name-function
                             (stringp name)
                             (if (and (stringp namespace) (plusp (length namespace)))
                                 (format nil "~A.~A" namespace name)
                                 name))))
        (when (or (not filter-p)
                  (and canonical (member canonical canonical-names :test #'string=)))
          (multiple-value-bind (group present-p) (gethash namespace groups)
            (unless present-p
              (setf group '()
                    (gethash namespace groups) group)
              (push namespace order))
            (setf (gethash namespace groups)
                  (cons (funcall schema-function tool) group))))))
    (coerce
     (mapcar (lambda (namespace)
               (json-object
                "type" "namespace"
                "name" namespace
                "description" (if description-function
                                  (funcall description-function namespace)
                                  "")
                 "tools" (coerce (nreverse (gethash namespace groups)) 'vector)))
             (nreverse order))
     'vector)))
