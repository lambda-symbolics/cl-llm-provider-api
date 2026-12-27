(in-package #:cl-llm-provider-api)

;;;; -- Native Ollama Model Metadata --

(defun ollama--document (body)
  "Return a native object from BODY, accepting an already decoded object."
  (let ((document (if (hash-table-p body) body
                      (handler-case (json-decode body)
                        (provider-api-error ()
                          (error 'provider-model-list-error :message "Invalid Ollama model JSON."))))))
    (unless (hash-table-p document)
      (error 'provider-model-list-error :message "Ollama model metadata must be an object."))
    document))

(defun ollama--thinking-values (thinking)
  "Return portable choice/wire pairs for the explicitly advertised thinking values."
  (let ((values  (and (hash-table-p thinking) (json-get thinking "values")))
        (choices nil))
    (when (and (vectorp values) (not (stringp values)))
      (loop for value across values
            for wire = (cond ((eq value t)
                              ':on)
                             ((eq value *json-decoded-false*)
                              ':off)
                             ((non-empty-string-p value)
                              value))
            when wire
              do (unless (find wire choices :key #'rest :test #'equal)
                   (let* ((base  (case wire (:on
                                             "on")
                                            (:off
                                             "off")
                                            (otherwise
                                             wire)))
                          (label base))
                     (loop for index from 1
                         while (or (and (stringp wire)
                                        (member label '("default" "on" "off") :test #'string=))
                                   (assoc label choices :test #'string=))
                           do (setf label (format nil "~A (string~@[ ~D~])" base
                                                  (when (> index 1) index))))
                     (push (cons label wire) choices)))))
    (nreverse choices)))

(defun ollama-decode-model-detail (body)
  "Decode /show BODY into optional portable metadata fields.

Absent capabilities and thinking values are unknown. Thinking choices preserve
booleans as :ON/:OFF and exact named strings as strings, including unknown names.
The server default is intentionally not converted into a guessed client choice."
  (let* ((document     (ollama--document body))
         (capabilities (json-get document "capabilities"))
         (info         (json-get document "model_info"))
         (architecture (and (hash-table-p info) (json-get info "general.architecture")))
         (window       (and (non-empty-string-p architecture)
                            (json-get info (concatenate 'string architecture ".context_length"))))
         (choices      (ollama--thinking-values (json-get document "thinking"))))
    (append
     (when (typep window '(integer 1)) (list :context-window window))
     (when (and (vectorp capabilities) (not (stringp capabilities))
                (every #'stringp capabilities))
       (list :capabilities (coerce capabilities 'list)))
     (when choices (list :thinking-values choices :reasoning-efforts (mapcar #'first choices))))))

(defun ollama-model-spec (model body)
  "Return a model specification for MODEL and its native /show BODY."
  (unless (non-empty-string-p model)
    (error 'provider-model-list-error :message "Ollama model identifier must not be empty."))
  (append (list :name model) (ollama-decode-model-detail body)))

(defun ollama-decode-models (body)
  "Decode /tags BODY into model specifications without inventing limits or features."
  (let* ((document (ollama--document body))
         (models   (json-get document "models"))
         (seen     (make-hash-table :test #'equal)))
    (unless (and (vectorp models) (not (stringp models)))
      (error 'provider-model-list-error :message "Ollama catalog lacks a models array."))
    (loop for entry across models
          for name = (and (hash-table-p entry) (or (json-get entry "model") (json-get entry "name")))
          when (and (non-empty-string-p name) (not (gethash name seen)))
            collect (progn (setf (gethash name seen) t)
                           (ollama-model-spec name entry)))))
