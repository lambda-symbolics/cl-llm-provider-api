(in-package #:cl-llm-provider-api/tests)

(defvar *assertions* 0
  "The number of assertions the current test run has checked.")

(defun check (value control &rest arguments)
  "Count one assertion and fail with CONTROL unless VALUE is true."
  (incf *assertions*)
  (unless value
    (error (apply #'format nil control arguments))))

(defclass test-responses-provider (responses-api-provider)
  ()
  (:documentation "A Responses provider that answers every turn without a network call."))

(defmethod provider-stream-turn
    ((provider test-responses-provider) conversation
     &key tool-namespaces event-callback goal-context compaction-p)
  "Emit one assistant delta and return a finished result that echoes CONVERSATION."
  (declare (ignore provider tool-namespaces goal-context compaction-p))
  (when event-callback
    (funcall event-callback
             (make-instance 'assistant-delta-event :text "hello")))
  (make-instance 'provider-result
                 :response-id     "response-1"
                 :output-items    (list conversation)
                 :usage           '(:total-tokens 7)
                 :turn-completion :end))

(defun test-provider-values ()
  "Exercise portable provider events and results."
  (let ((delta     (make-instance 'assistant-delta-event :text "part"))
        (reasoning (make-instance 'reasoning-delta-event :text "summary"))
        (item      (make-instance 'provider-item-event :item '(:kind :message)))
        (completed (make-instance 'provider-completed-event
                                  :response-id     "r"
                                  :usage           '(:tokens 4)
                                  :turn-completion :continue))
        (retry     (make-instance 'provider-retry-event
                                  :attempt          2
                                  :maximum-attempts 4
                                  :delay            0.5)))
    (check (typep delta 'provider-event) "delta is not a provider event")
    (check (string= (assistant-delta-event-text delta) "part")
           "assistant delta lost its text")
    (check (string= (reasoning-delta-event-text reasoning) "summary")
           "reasoning delta lost its text")
    (check (equal (provider-item-event-item item) '(:kind :message))
           "item event lost its value")
    (check (and (string= (provider-completed-event-response-id completed) "r")
                (equal (provider-completed-event-usage completed) '(:tokens 4))
                (eq (provider-completed-event-turn-completion completed) :continue))
           "completed event lost terminal metadata")
    (check (and (= (provider-retry-event-attempt retry) 2)
                (= (provider-retry-event-maximum-attempts retry) 4)
                (= (provider-retry-event-delay retry) 0.5))
           "retry event lost reconnect metadata")))

(defun test-provider-protocol ()
  "Exercise generic provider and wire protocol defaults."
  (let* ((provider (make-instance 'test-responses-provider
                                  :registration       '(:name "test")
                                  :configuration      '(:model "test-model")
                                  :credential-manager ':test-credentials
                                  :session-id         "session-1"))
         (events   nil)
         (result   (provider-stream-turn
                    provider '(:role :user)
                    :event-callback (lambda (event) (push event events)))))
     (check (eq (provider-family provider) :custom)
            "provider family default is not custom")
     (check (equal (model-provider-registration provider) '(:name "test"))
            "provider lost its opaque registration")
     (check (equal (provider-configuration provider) '(:model "test-model"))
            "subscription provider lost its configuration")
     (check (eq (provider-credential-manager provider) :test-credentials)
            "subscription provider lost its credential manager")
     (check (string= (provider-session-id provider) "session-1")
            "subscription provider lost its session identity")
    (check (eq (provider-wire-protocol provider) :responses-api)
           "Responses provider has the wrong wire family")
    (check (string= (provider-wire-tool-name provider "resource" "read")
                    "resource.read")
           "Responses tool names are not flattened")
    (check (equal (provider-result-output-items result) '((:role :user)))
           "provider result lost output items")
    (check (equal (provider-result-usage result) '(:total-tokens 7))
           "provider result lost usage")
    (check (eq (provider-result-turn-completion result) :end)
           "provider result lost completion state")
    (check (and (= (length events) 1)
                (string= (assistant-delta-event-text (first events)) "hello"))
           "stream callback did not receive the semantic event")
    (check (null (provider-native-compact-conversation provider nil))
           "native compaction default is not NIL")
    (check (null (provider-output-ceiling-p provider))
           "output ceiling default is not conservative")
    (check (eq (provider-set-reasoning-summaries provider t) provider)
           "reasoning summary default did not preserve provider")
    (check (eq (provider-normalize-output-item provider result) result)
           "normalization default changed the item")
    (check (equalp (provider-responses-request-namespaces provider #(a b)) #(a b))
           "Responses namespace default changed input")
    (check (null (provider-responses-hosted-tools provider nil))
           "hosted tools default is not NIL")
    (check (null (provider-responses-reasoning-summary provider nil))
           "reasoning summary style default is not NIL")
    (check (null (provider-responses-request-fields provider nil))
           "Responses request fields default is not NIL")
    (check (null (provider-responses-request-fields
                  provider nil :compaction-p t))
           "Responses request fields rejected compaction context")
    (check (eq (provider-responses-instructions-placement provider) :input)
           "Responses instructions placement default is not input")))

(defun test-inference-budget ()
  "Exercise shared call, token, and depth accounting."
  (let ((budget (rlm-budget-create :calls 2 :tokens 100 :depth 1)))
    (check (= (rlm-budget-remaining-calls budget) 2)
           "fresh budget lost calls")
    (let ((tranche (rlm-budget-acquire-request budget)))
      (check (= tranche 25) "reservation did not take a bounded share")
      (check (= (rlm-budget-remaining-tokens budget) 75)
             "reservation did not leave the expected token balance")
      (rlm-budget-settle-output budget tranche 40)
      (check (= (rlm-budget-remaining-tokens budget) 60)
             "settlement did not charge actual usage"))
    (let ((tranche (rlm-budget-acquire-request budget)))
      (check (= tranche 16) "small reservation missed the provider floor")
      (rlm-budget-settle-output budget tranche nil)
      (check (= (rlm-budget-remaining-tokens budget) 60)
             "unknown usage did not refund its reservation"))
    (check (handler-case
               (progn
                 (rlm-budget-acquire-request budget :task "again")
                 nil)
             (rlm-budget-exhausted (condition)
               (and (eq (rlm-budget-exhausted-dimension condition) :calls)
                    (string= (rlm-budget-exhausted-task condition) "again"))))
           "drained call budget did not identify its dimension and task"))
  (let* ((root  (rlm-budget-create :calls 2 :tokens 50 :depth 1))
         (child (rlm-budget-descend root :task "child")))
    (check (zerop (rlm-budget-remaining-depth child))
           "descended budget did not spend depth")
    (rlm-budget-acquire-request child)
    (check (= (rlm-budget-remaining-calls root) 1)
           "descended budget did not share the call pool")
    (check (handler-case
               (progn (rlm-budget-descend child) nil)
             (rlm-budget-exhausted (condition)
               (eq (rlm-budget-exhausted-dimension condition) :depth)))
           "zero-depth budget allowed another descent")))

(defun test-billable-tokens ()
  "Test usage settlement discounts prompt-cache reads."
  (check (null (rlm-usage-billable-tokens nil)) "usage without a total refunds the tranche")
  (check (= (rlm-usage-billable-tokens
             (let ((usage (make-hash-table :test #'equal)))
               (setf (gethash "total_tokens" usage) 150
                     (gethash "cached_input_tokens" usage) 80)
               usage))
            70)
         "cached input tokens do not drain the pool")
  (check (= (rlm-usage-billable-tokens '(("total_tokens" 150))) 150)
         "usage without cache counters settles at the reported total")
  (check (zerop (rlm-usage-billable-tokens '(("total_tokens" 100) ("cached_input_tokens" 120))))
         "over-reported cache reads clamp at zero"))

(defun test-inference-budget-contention ()
  "Exercise atomic reservations under concurrent acquisition."
  (let* ((budget   (rlm-budget-create :calls 16 :tokens 100 :depth 1))
         (lock     (bordeaux-threads:make-lock "budget test results"))
         (tranches nil)
         (refusals 0))
    (mapc #'bordeaux-threads:join-thread
          (loop repeat 8
                collect
                (bordeaux-threads:make-thread
                 (lambda ()
                   (handler-case
                       (let ((tranche (rlm-budget-acquire-request budget)))
                         (bordeaux-threads:with-lock-held (lock)
                           (push tranche tranches)))
                     (rlm-budget-exhausted ()
                       (bordeaux-threads:with-lock-held (lock)
                         (incf refusals))))))))
    (check (= (+ (length tranches) refusals) 8)
           "a competing reservation disappeared")
    (check (<= (reduce #'+ tranches :initial-value 0) 100)
           "concurrent reservations oversubscribed the token pool")
    (check (plusp (length tranches))
           "every concurrent reservation was refused")))

(defun test-inference-views ()
  "Exercise view materialization, provenance, and rendering."
  (let ((views (rlm-views-materialize
                (list "first literal"
                      (list :label "notes" :content "second literal")))))
    (check (equal (mapcar #'rlm-view-label views) '("literal" "notes"))
           "view labels changed during materialization")
    (check (string= (rlm-view-digest (first views))
                    (rlm-content-digest "first literal"))
           "view digest does not match its content")
    (let ((rendered (rlm-views-render views)))
      (check (search "label=\"notes\"" rendered)
             "rendered views omitted their label")
      (check (search "second literal" rendered)
             "rendered views omitted exact content")
      (check (search (subseq (rlm-view-digest (second views)) 0 12) rendered)
             "rendered views omitted digest provenance")))
  (check (equal (mapcar #'rlm-view-label
                        (rlm-views-materialize (list "one" "two")))
                '("literal#1" "literal#2"))
         "duplicate view labels were not numbered"))

(defun call-with-temporary-directory (function)
  "Call FUNCTION with a fresh directory and remove it afterwards."
  (let* ((base      (uiop:temporary-directory))
         (directory (merge-pathnames
                     (format nil "cl-llm-provider-api-~36R/" (random (expt 36 8)))
                     base)))
    (ensure-directories-exist directory)
    (unwind-protect
         (funcall function directory)
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(defun test-inference-objects ()
  "Exercise content-addressed context storage and integrity checks."
  (call-with-temporary-directory
   (lambda (directory)
     (let* ((store  (rlm-context-store-create directory))
            (first  (rlm-context-intern store "durable context" :label "notes"))
            (second (rlm-context-intern store "durable context")))
       (check (string= (rlm-context-object-digest first)
                       (rlm-context-object-digest second))
              "identical context did not share an object identity")
       (check (equal (rlm-context-object-pathname first)
                     (rlm-context-object-pathname second))
              "identical context did not share an object pathname")
       (check (string= (rlm-context-object-content first) "durable context")
              "context object did not return its content")
       (multiple-value-bind (found content)
           (rlm-context-object-find store (rlm-context-object-digest first))
         (check (and found (string= content "durable context"))
                "context lookup did not return the verified content"))
       (check (handler-case
                  (progn (rlm-context-object-find store "../outside") nil)
                (rlm-view-error () t))
              "invalid object digest was accepted as a pathname")
       (with-open-file (stream (rlm-context-object-pathname first)
                               :direction :output
                               :if-exists :supersede)
         (write-string "corrupt" stream))
       (check (handler-case
                  (progn (rlm-context-object-content first) nil)
                (rlm-view-error () t))
              "corrupt context content passed integrity verification")
       (let ((repaired (rlm-context-intern store "durable context")))
         (check (string= (rlm-context-object-content repaired) "durable context")
                "reintern did not repair corrupt content"))))))

(defun test-inference-object-paths ()
  "Exercise absolute store identity and cache pathname confinement."
  (call-with-temporary-directory
   (lambda (directory)
     (let* ((*default-pathname-defaults* directory)
            (store                       (rlm-context-store-create #P"objects/"))
            (object                      (rlm-context-intern store "confined context"))
            (outside                     (merge-pathnames "outside.txt" directory)))
       (check (uiop:absolute-pathname-p (rlm-context-store-root store))
              "relative context store root was not made absolute")
       (with-open-file (stream outside
                               :direction         :output
                               :if-exists         :supersede
                               :if-does-not-exist :create)
         (write-string "confined context" stream))
       (let ((forged
               (make-instance 'rlm-context-object
                              :store      store
                              :digest     (rlm-context-object-digest object)
                              :label      "forged"
                              :characters (length "confined context")
                              :pathname   outside)))
         (check (handler-case
                    (progn (rlm-context-object-content forged) nil)
                  (rlm-view-error () t))
                "context object accepted a pathname outside its store"))
       (call-with-temporary-directory
        (lambda (other-directory)
          (let* ((other-store (rlm-context-store-create other-directory))
                 (copied      (rlm-context-designator-object other-store object)))
            (check (string= (rlm-context-object-content copied)
                            "confined context")
                   "foreign context object did not retain its content")
            (check (uiop:subpathp (rlm-context-object-pathname copied)
                                  (rlm-context-store-root other-store))
                   "foreign context object was not copied into the target store"))))))))

(defun test-sse-decoding ()
  "Exercise bounded SSE line and event decoding."
  (check (string= (sse-data-line "data: payload") "payload")
         "a spaced data line did not yield its payload")
  (check (string= (sse-data-line "data:payload") "payload")
         "an unspaced data line did not yield its payload")
  (check (null (sse-data-line "event: completed"))
         "a non-data field line was not ignored")
  (check (string= (sse-data-line "data:") "")
         "an empty data line did not yield an empty payload")
  (with-input-from-string (stream (format nil "data:a~%data~%data:b~%~%data~%~%"))
    (check (string= (read-sse-data stream) (format nil "a~%~%b"))
           "a bare data field must contribute an empty line")
    (check (equal (read-sse-data stream) "")
           "a bare data field must dispatch an empty event")
    (check (eq (read-sse-data stream) *sse-end-of-stream*)
           "the end marker must follow the empty event"))
  (with-input-from-string (stream
                           (format nil "event: delta~%data: one~%data: two~%~%data: rest~%~%"))
    (check (string= (read-sse-data stream)
                    (format nil "one~%two"))
           "joined data lines did not preserve their order")
    (check (string= (read-sse-data stream) "rest")
           "the following event was not decoded")
    (check (eq (read-sse-data stream) *sse-end-of-stream*)
           "a drained stream did not report the end marker"))
  (with-input-from-string (stream
                           (format nil "data: tail~A one~%~%"
                                   (string #\Return)))
    (check (string= (read-sse-data stream)
                    (format nil "tail~A one" (string #\Return)))
           "an interior carriage return was not preserved"))
  (let ((*sse-maximum-line-characters* 7))
    (with-input-from-string (stream
                             (format nil "data: x~%~%"))
      (check (string= (read-sse-data stream) "x")
             "a line exactly at the configured limit was rejected")))
  (let ((*sse-maximum-line-characters* 8))
    (with-input-from-string (stream
                             (format nil "data: 123456789~%~%"))
      (check (handler-case
                 (progn (read-sse-data stream) nil)
               (provider-stream-limit-error () t))
             "an oversized line did not signal the stream limit error")))
  (let ((*sse-maximum-event-characters* 4))
    (with-input-from-string (stream
                             (format nil "data: ab~%data: c~%~%"))
      (check (string= (read-sse-data stream) (format nil "ab~%c"))
             "an event exactly at the configured joined-data limit was rejected")))
  (let ((*sse-maximum-event-characters* 4))
    (with-input-from-string (stream
                             (format nil "data: abc~%data: def~%~%"))
      (check (handler-case
                 (progn (read-sse-data stream) nil)
               (provider-stream-limit-error () t))
             "an oversized event did not signal the stream limit error")))
  (let ((lines (list "data: hooked" "")))
    (let ((*sse-read-line-function*
            (lambda (stream)
              (declare (ignore stream))
              (if lines (pop lines) *sse-end-of-stream*))))
      (with-input-from-string (stream "")
        (check (string= (read-sse-data stream) "hooked")
               "the line reader hook was not consulted")))))

(defclass short-character-input-stream
    (trivial-gray-streams:fundamental-character-input-stream)
  ((input
    :initarg       :input
    :reader        short-character-input-stream-input
    :documentation "The string stream holding the test input.")
   (requests
    :initform      nil
    :accessor      short-character-input-stream-requests
    :documentation "The sizes requested by READ-SEQUENCE."))
  (:documentation "A stream that records read sizes and returns at most two characters at a time."))

(defmethod trivial-gray-streams:stream-read-sequence
    ((stream short-character-input-stream) sequence start end &key)
  "Record the requested window and read a short prefix into SEQUENCE."
  (let ((end (or end (length sequence))))
    (push (- end start) (short-character-input-stream-requests stream))
    (read-sequence sequence (short-character-input-stream-input stream)
                   :start start :end (min end (+ start 2)))))

(defun test-bounded-character-reads ()
  "Exercise windowed READ-SEQUENCE character requests."
  (let ((*character-read-sequence-window* 3))
    (with-input-from-string (stream "abcdefgh")
      (let ((buffer (make-string 5)))
        (check (= (read-character-sequence buffer stream) 5)
               "a satisfiable read did not fill the buffer")
        (check (string= buffer "abcde")
               "windowed requests did not preserve content order")))
    (with-input-from-string (stream "xy")
      (let ((buffer (make-string 5 :initial-element #\.)))
        (check (= (read-character-sequence buffer stream) 2)
               "a short read did not report the filled count")
        (check (string= buffer "xy...")
               "a short read disturbed the unfilled tail")))
    (let* ((content "příliš žluťoučký kůň")
           (stream  (make-instance 'short-character-input-stream
                                  :input (make-string-input-stream content)))
           (buffer  (make-string (length content))))
      (check (= (read-character-sequence buffer stream) (length content))
             "bounded character reads stop before filling a multibyte buffer")
      (check (string= buffer content)
             "bounded character reads change multibyte content")
      (let ((requests (short-character-input-stream-requests stream)))
        (check (and requests
                    (every (lambda (size) (<= size *character-read-sequence-window*))
                           requests))
               "a read request exceeds its configured window")))))

(defun test-bounded-retries ()
  "Exercise the bounded retry ladder and its events."
  (let ((attempts 0)
        (events   nil)
        (slept    nil))
    (flet ((event (event) (push event events))
           (nap (delay) (push delay slept)))
      (check (eq (call-with-bounded-retries
                  (lambda ()
                    (incf attempts)
                    (if (< attempts 3)
                        (error 'provider-retryable-error
                               :message "transient")
                        ':done))
                  #'event
                  :delays         '(1 2 4)
                  :sleep-function #'nap)
                 ':done)
             "a recovering attempt did not return its value")
      (check (= attempts 3) "the ladder did not retry twice before success")
      (check (equal (nreverse slept) '(1 2))
             "the ladder did not follow the delay schedule")
      (check (= (length events) 4)
             "each wait did not produce a start and an end event")
      (check (equal (mapcar #'provider-retry-event-delay events)
                    '(0 2 0 1))
             "retry events did not carry the waited delays"))
    (setf attempts 0)
    (check (handler-case
               (progn
                 (call-with-bounded-retries
                  (lambda ()
                    (incf attempts)
                    (error 'provider-retryable-error :message "persistent"))
                  (lambda (event) (declare (ignore event)))
                  :delays         '(1)
                  :sleep-function (lambda (delay) (declare (ignore delay))))
                 nil)
             (provider-retryable-error () (= attempts 2)))
           "an exhausted ladder did not propagate the final failure")
    (let ((resamples 0)
          (events    nil))
      (check (eq (call-with-bounded-retries
                  (lambda ()
                    (incf resamples)
                    (if (< resamples 2)
                        (error 'provider-resample-requested
                               :message          "degenerate"
                               :attempt          1
                               :maximum-attempts 3)
                        ':sampled))
                  (lambda (event) (push event events))
                  :delays         '(1)
                  :sleep-function (lambda (delay) (declare (ignore delay))))
                 ':sampled)
             "a resample request did not restart the attempt")
      (check (and (= (length events) 1)
                  (zerop (provider-retry-event-delay (first events)))
                  (= (provider-retry-event-maximum-attempts (first events)) 3))
             "the resample event did not reflect the provider budget"))))

(defun test-cost-ledger ()
  "Test prices, reported charges and the ledger keep unknown spending apart."
  (let* ((price  (make-model-price :input 4 :cache-read 0.2 :cache-write 5 :output 20
                                   :source "test rates"))
         (usage  '(("input_tokens" 1000000) ("cached_input_tokens" 500000)
                   ("cache_creation_input_tokens" 100000) ("output_tokens" 10000)))
         (ledger (make-cost-ledger :entry-limit 2)))
    (check (equal (usage-token-categories usage)
                  '(:input 400000 :cache-read 500000 :cache-write 100000 :output 10000))
           "input is split into uncached, cache-read and cache-write tokens")
    (check (= (usage-price-amount usage price) (+ 16/10 1/10 5/10 2/10))
           "each category is priced at its own exact rate")
    (check (= (usage-price-amount '(("input_tokens" 1000000) ("output_tokens" 0))
                                  (make-model-price :input 3 :output 15))
              3)
           "cache rates default to the input rate")
    (check (null (usage-price-amount '(("input_tokens" 10)) price))
           "usage without output counts cannot be priced")
    (check (eql (usage-reported-cost '(("cost" 0.25))) 1/4)
           "a reported charge is read exactly")
    (check (eq (getf (cost-ledger-record ledger (append '(("cost" 0.5)) usage) :price price)
                     :basis)
               ':reported)
           "a reported charge wins over the estimate")
    (check (eq (getf (cost-ledger-record ledger usage :price price :model "m") :basis)
               ':estimated)
           "priced usage is estimated")
    (check (eq (getf (cost-ledger-record ledger usage) :basis) ':unpriced)
           "usage without a price stays unpriced")
    (check (eq (getf (cost-ledger-record ledger '(("total_tokens" 5)) :price price) :basis)
               ':unknown)
           "incomplete usage stays unknown")
    (check (= (cost-ledger-total ledger) (+ 1/2 24/10))
           "the total counts reported and estimated amounts only")
    (check (equal (getf (cost-ledger-summary ledger) :counts)
                  '(:reported 1 :estimated 1 :unpriced 1 :unknown 1))
           "the summary counts every basis")
    (check (= (length (cost-ledger-entries ledger)) 2)
           "the ledger keeps only its newest entries")
    (check (null (cost-ledger-check-limit ledger nil))
           "no limit checks nothing")
    (check (handler-case (progn (cost-ledger-check-limit ledger 2) nil)
             (cost-limit-reached (condition)
               (= (cost-limit-reached-spent condition) 29/10)))
           "a reached limit is signalled with the amount spent")
    (check (handler-case (progn (make-model-price :input -1 :output 1) nil)
             (error ()
               t))
           "negative rates are refused")))

(defun test-usage-snapshots ()
  "Test bounded, detached numeric snapshots and additive observations."
  (dolist (usage (list nil 42 '("bad" . 3)
                      '(("output_tokens" -1) ("input_tokens" 1.5))))
    (check (null (provider-usage-snapshot usage)) "invalid or unknown usage has no counters"))
  (check (equal (provider-usage-snapshot '(("input_tokens" 0)))
                '(("input_tokens" 0))) "reported zero is retained")
  (let* ((source   (json-object "prompt_tokens" 3 "completion_tokens" 2
                               "prompt_tokens_details"
                               (json-object "cached_tokens" 0 "text_tokens" 3
                                            "attribution" (make-hash-table))
                               "completion_tokens_details"
                               (json-object "reasoning_tokens" 1
                                            "accepted_prediction_tokens" 0)
                               "cache_creation"
                               (json-object "ephemeral_5m_input_tokens" 7
                                            "ephemeral_1h_input_tokens" 9)
                               "attribution" (make-hash-table)))
         (expected '(("prompt_tokens" 3) ("completion_tokens" 2)
                     ("prompt_tokens_details" (("cached_tokens" 0) ("text_tokens" 3)))
                     ("completion_tokens_details" (("reasoning_tokens" 1)
                                                   ("accepted_prediction_tokens" 0)))
                     ("cache_creation" (("ephemeral_5m_input_tokens" 7)
                                        ("ephemeral_1h_input_tokens" 9)))))
         (snapshot (provider-usage-snapshot source)))
    (check (equal expected snapshot) "aliases and detailed counters exclude arbitrary metadata")
    (check (equal expected (provider-usage-snapshot snapshot)) "portable snapshots are accepted")
    (check (null (assoc "total_tokens" snapshot :test #'equal)) "snapshots do not infer totals")
    (let ((merged (provider-usage-merge snapshot snapshot)))
      (check (= 6 (second (assoc "prompt_tokens" merged :test #'equal)))
             "each observation is added, including repeated identical observations")
      (check (= 14 (second (assoc "ephemeral_5m_input_tokens"
                                  (second (assoc "cache_creation" merged :test #'equal))
                                  :test #'equal))) "nested observations are added")
      (setf (char (first (first merged)) 0) #\X)
      (setf (second (first (second (assoc "cache_creation" merged :test #'equal)))) 999)
      (check (equal expected snapshot) "merge detaches keys and nested entries from both inputs"))
    (setf (char (first (first snapshot)) 0) #\X)
    (setf (second (first (second (assoc "prompt_tokens_details" snapshot :test #'equal)))) 88)
    (check (= 0 (json-get (json-get source "prompt_tokens_details") "cached_tokens"))
           "snapshot nested mutation does not affect wire usage")
    (check (= 3 (json-get source "prompt_tokens")) "snapshot key mutation does not affect wire usage"))
  (let* ((large (ash 1 256))
         (usage (list (list "total_tokens" large))))
    (check (= (* 2 large) (second (first (provider-usage-merge usage usage))))
           "nonnegative integer counters add exactly beyond machine and JSON integer ranges"))
  (let ((cycle (list '("input_tokens" 0) '("output_tokens" -1))))
    (setf (rest (rest cycle)) cycle)
    (check (equal '(("input_tokens" 0)) (provider-usage-snapshot cycle))
           "cyclic portable usage is inspected within a bounded prefix"))
  (let ((prefix (loop repeat 64 collect '("metadata" 1))))
    (check (null (provider-usage-snapshot (append prefix '(("input_tokens" 1)))))
           "portable field lookup scans at most 64 cells"))
  (let ((usage (json-object "input_tokens" 2)))
    (setf (gethash "attribution" usage) usage)
    (check (equal '(("input_tokens" 2)) (provider-usage-snapshot usage))
           "cyclic arbitrary wire metadata is not traversed")))

(defun run-tests ()
  "Run every cl-llm-provider-api test."
  (setf *assertions* 0)
  (test-provider-values)
  (test-provider-protocol)
  (cl-llm-provider-api::test-request-analysis)
  (test-tool-helpers)
  (test-tool-argument-contracts)
  (test-tool-argument-edge-contracts)
  (test-sse-decoding)
  (test-bounded-character-reads)
  (test-bounded-retries)
  (test-inference-budget)
  (test-inference-budget-contention)
  (test-billable-tokens)
  (test-cost-ledger)
  (test-usage-snapshots)
  (test-inference-views)
  (test-inference-objects)
  (test-inference-object-paths)
  (cl-llm-provider-api::run-wire-tests)
  (cl-llm-provider-api::run-chat-tests)
  (cl-llm-provider-api::run-anthropic-tests)
  (cl-llm-provider-api::run-kimi-code-tests)
  (cl-llm-provider-api::run-ollama-tests)
  (cl-llm-provider-api::run-tool-search-tests)
  (cl-llm-provider-api::run-gemini-tests)
  (cl-llm-provider-api::run-gemini-code-assist-setup-tests)
  (cl-llm-provider-api::run-vertex-tests)
  (test-copilot-wire)
  (test-copilot-auto-wire)
  (test-context-assembly)
  (test-context-inserted-utf8-bytes)
  (test-output-contracts)
  (run-registry-tests)
  (run-retry-tests)
  (run-metadata-tests)
  (run-dexador-tests)
  (format t "~&~D cl-llm-provider-api tests passed.~%" *assertions*)
  t)
