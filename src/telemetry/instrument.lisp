(in-package #:llm-protocol)

;;; Optional GenAI spans and metrics. Load llm-protocol/telemetry; core stays
;;; dep-free. With the no-op backend (the default) a call costs two type tests.
;;;
;;; Names: OpenTelemetry GenAI semantic conventions v0.1.0 (2026-11-21,
;;; open-telemetry/semantic-conventions-genai). llm.* names are our own, for
;;; what the conventions do not have.
;;;
;;; One span per attempt: retries are run by the caller (WITH-RETRY-POLICY, a
;;; RETRY restart) around the call, so each attempt is a call of its own, with
;;; llm.request.attempt from the second on. Retries inside a backend are part
;;; of its one span.
;;;
;;; Error messages are never recorded: a provider error can echo the prompt.
;;; So no WITH-SPAN here, which stores them.

(defparameter +gen-ai-usage-cost+ "gen_ai.usage.cost"
  "Our own span attribute: USD, only when every price it needs is known.")

(defparameter +llm-client-cost+ "llm.client.cost"
  "Our own counter: USD spent, by provider and model.")

(defparameter +llm-client-errors+ "llm.client.errors"
  "Our own counter: failed calls by error.type. Canceled calls are not errors.")

(defparameter +llm-request-attempt+ "llm.request.attempt"
  "Our own span attribute: attempt number, on retries only (2, 3, ...).")

(defparameter +llm-request-tool-count+ "llm.request.tool.count"
  "Our own span attribute: tools offered to the model.")

(defparameter +seconds-boundaries+
  '(0.01 0.02 0.04 0.08 0.16 0.32 0.64 1.28 2.56 5.12 10.24 20.48 40.96 81.92))

(defparameter +token-boundaries+
  '(1 4 16 64 256 1024 4096 16384 65536 262144 1048576 4194304 16777216 67108864))

(defparameter +llm-router-candidate+ "llm.router.candidate"
  "Router span attribute: class name of the candidate that answered.")

(defclass %llm-call ()
  ((parent :initarg :parent :reader %call-parent)
   (backend :initarg :backend :reader %call-backend)
   (operation :initarg :operation :reader %call-operation)
   (identity :initarg :identity :reader %call-identity
             :documentation "Attributes shared by the span and its metrics.")
   (model :initarg :model :reader %call-model)
   (input :initarg :input :reader %call-input
          :documentation "(:TURNS . turns), (:ITEMS . items) or NIL.")
   (span :initarg :span :reader %call-span)
   (start :initarg :start :reader %call-start)
   (first-chunk :initform nil :accessor %call-first-chunk :documentation "Seconds.")
   (first-chunk-counted :initform nil :accessor %call-first-chunk-counted)
   (condition :initform nil :accessor %call-condition
              :documentation "Last error signalled; it may have been handled.")
   (child-backend :initform nil :accessor %call-child-backend)
   (counted :initform nil :accessor %call-counted
            :documentation "T: an inner call recorded duration or error.")
   (usage-counted :initform nil :accessor %call-usage-counted))
  (:documentation "One running LLM span. A call can go through several (default
STREAM-RESPOND, the router): the innermost records the metrics, once
(llm-protocol#25)."))

(defvar *%llm-call* nil
  "Innermost running %LLM-CALL.")

(defun %telemetry-request-model (backend model)
  (or (%model-id model)
      (ignore-errors (backend-model backend))))

(defun %telemetry-price-info (backend model)
  "The LLM-MODEL-INFO whose prices cost MODEL's usage, or NIL.
   LIST-MODELS wins when it has prices; otherwise the provider-catalog
   price table (*LLM-CATALOG* / REGISTER-PROVIDER :models)."
  (let ((info (%lookup-model-info backend model)))
    (if (and (llm-model-info-p info)
             (or (llm-model-info-input-price info)
                 (llm-model-info-output-price info)))
        info
        (let* ((id (or (and (llm-model-info-p info) (llm-model-info-id info))
                       (%telemetry-request-model backend model)))
               (prov (and *llm-catalog*
                          (%provider-for-backend *llm-catalog* backend))))
          (and prov id
               (find-if (lambda (m)
                          (and (llm-model-info-p m)
                               (equal (llm-model-info-id m) id)))
                        (llm-provider-models prov)))))))

(defun %telemetry-usage-cost (usage backend model)
  "USD from USAGE (LLM-USAGE-COST: input, output and cached prompt tokens).
NIL when no token count was reported or a price it needs is unknown."
  (flet ((used-p (&rest counts)
           (some (lambda (n) (and n (plusp n))) counts)))
    (let ((in (llm-usage-input-tokens usage))
          (out (llm-usage-output-tokens usage))
          (cache-read (llm-usage-cache-read-tokens usage))
          (cache-write (llm-usage-cache-write-tokens usage)))
      (when (or in out cache-read cache-write)
        (let ((info (%telemetry-price-info backend model)))
          (when (and info
                     (or (llm-model-info-input-price info)
                         (not (used-p in cache-read cache-write)))
                     (or (llm-model-info-output-price info)
                         (not (used-p out))))
            (llm-usage-cost usage info)))))))

(defun %telemetry-usage (result)
  (cond
    ((llm-response-p result) (llm-response-usage result))
    ((llm-embed-result-p result) (llm-embed-result-usage result))
    (t nil)))

(defun %telemetry-response-model (result)
  (cond
    ((llm-response-p result) (llm-response-model result))
    ((llm-embed-result-p result) (llm-embed-result-model result))
    (t nil)))

(defun %attributes (&rest plist)
  "PLIST without the pairs whose value is NIL."
  (loop for (key value) on plist by #'cddr
        when value
          collect key and collect value))

(defun %telemetry-provider-name (backend)
  "gen_ai.provider.name: what BACKEND says, else its name in *LLM-CATALOG*, else
its class name."
  (or (backend-provider-name backend)
      (let ((provider (%provider-for-backend *llm-catalog* backend)))
        (and provider (string-downcase (llm-provider-name provider))))
      (string-downcase (class-name (class-of backend)))))

(defun %telemetry-finish-reason (reason)
  "REASON as the conventions spell it, or NIL for a value we do not know."
  (case reason
    (:tool-use "tool_call")
    (:incomplete "error")
    ((:stop :length :content-filter :compaction :refusal :pause-turn)
     (substitute #\_ #\- (string-downcase reason)))))

(defun %request-attributes (streaming args)
  "Settings of the call. Stop sequences are user text and left out."
  (let ((settings (getf args :settings))
        (tools (as-list (getf args :tools)))
        (attempt (current-llm-attempt)))
    (append
     (%attributes "gen_ai.request.stream" streaming
                  +llm-request-tool-count+ (and tools (length tools))
                  +llm-request-attempt+ (and (> attempt 1) attempt))
     (and (llm-settings-p settings)
          (%attributes "gen_ai.request.max_tokens" (llm-settings-max-tokens settings)
                       "gen_ai.request.temperature" (llm-settings-temperature settings)
                       "gen_ai.request.top_p" (llm-settings-top-p settings))))))

(defun %reported-prompt-tokens (usage)
  "All prompt tokens, cached ones included, or NIL when not reported."
  (and (llm-usage-input-tokens usage) (llm-usage-prompt-tokens usage)))

(defun %positive (n)
  (and n (plusp n) n))

(defun %usage-attributes (usage cost)
  (and usage
       (%attributes
        telemetry-protocol:+gen-ai-usage-input-tokens+ (%reported-prompt-tokens usage)
        telemetry-protocol:+gen-ai-usage-output-tokens+ (llm-usage-output-tokens usage)
        telemetry-protocol:+gen-ai-usage-cache-read-input-tokens+
        (%positive (llm-usage-cache-read-tokens usage))
        telemetry-protocol:+gen-ai-usage-cache-write-input-tokens+
        (%positive (llm-usage-cache-write-tokens usage))
        telemetry-protocol:+gen-ai-usage-reasoning-output-tokens+
        (%positive (llm-usage-reasoning-tokens usage))
        +gen-ai-usage-cost+ cost)))

(defun %record-point (kind name value attributes &key unit description boundaries)
  (telemetry-protocol:record
   (telemetry-protocol:get-instrument (telemetry-protocol:current-tracer-provider)
                                      name kind :unit unit :description description
                                      :boundaries boundaries)
   value :attributes attributes))

(defun %record-seconds (name seconds attributes description)
  (%record-point :histogram name seconds attributes
                 :unit "s" :description description :boundaries +seconds-boundaries+))

(defun %record-usage-metrics (operation usage cost attributes)
  "Counters say what was spent; histograms how it spreads over calls. Cached and
reasoning tokens are parts of the input and output counts."
  (flet ((tokens-per-call (name count)
           (when (%positive count)
             (%record-point :histogram name count attributes
                            :unit "{token}" :boundaries +token-boundaries+
                            :description "Tokens used per operation.")))
         (tokens (name count &optional (modality '("gen_ai.token.modality" "unknown")))
           (when (%positive count)
             (%record-point :counter name count (append attributes modality)
                            :unit "{token}" :description "Tokens used."))))
    (let ((in (%reported-prompt-tokens usage))
          (out (llm-usage-output-tokens usage)))
      (cond
        ((equal operation "embeddings")
         (tokens-per-call "gen_ai.client.embeddings.operation.input_tokens" in))
        (t
         (tokens "gen_ai.client.inference.usage.input_tokens" in)
         (tokens "gen_ai.client.inference.usage.output_tokens" out)
         (tokens "gen_ai.client.inference.usage.cache_read.input_tokens"
                 (llm-usage-cache-read-tokens usage))
         (tokens "gen_ai.client.inference.usage.cache_write.input_tokens"
                 (llm-usage-cache-write-tokens usage))
         (tokens "gen_ai.client.inference.usage.reasoning.output_tokens"
                 (llm-usage-reasoning-tokens usage) nil)
         (tokens-per-call "gen_ai.client.inference.operation.input_tokens" in)
         (tokens-per-call "gen_ai.client.inference.operation.output_tokens" out))))
    (when cost
      (%record-point :counter +llm-client-cost+ cost attributes
                     :unit "USD" :description "Cost of model calls."))))

(defun %seconds-since (start)
  ;; Monotonic on SBCL.
  (/ (- (get-internal-real-time) start)
     (float internal-time-units-per-second 1d0)))

(defun %output-part-p (part)
  "PART carries new output: an empty text part is a start event, not a chunk."
  (cond ((llm-text-part-p part) (plusp (length (llm-text-part-text part))))
        ((llm-thinking-part-p part) (plusp (length (llm-thinking-part-text part))))
        (t t)))

(defun %note-first-chunk (call)
  "Time to the first chunk on every span the part passes, innermost first; the
metric once, from the innermost."
  (unless (%call-first-chunk call)
    (let ((seconds (%seconds-since (%call-start call))))
      (setf (%call-first-chunk call) seconds)
      (unless (or (equal (%call-operation call) "route")
                  (%call-first-chunk-counted call))
        (%record-seconds "gen_ai.client.inference.time_to_first_chunk" seconds
                         (%call-identity call)
                         "Time to the first chunk of a streaming response.")
        (loop for outer = (%call-parent call) then (%call-parent outer)
              while outer
              do (setf (%call-first-chunk-counted outer) t))))))

(defun %timed-on-part (call on-part)
  (lambda (part)
    ;; Output after an error: the backend handled it.
    (setf (%call-condition call) nil)
    (when (%output-part-p part)
      (%note-first-chunk call))
    (funcall on-part part)))

(defun %record-llm-content (call response finish-reason)
  (let* ((backend telemetry-protocol:*telemetry-backend*)
         (span (%call-span call))
         (input (%call-input call))
         (content (%content-attributes (car input) (cdr input) response finish-reason)))
    (when (member *capture-llm-content* '(:span :both))
      (loop for (key value) on content by #'cddr
            do (telemetry-protocol:set-span-attribute backend span key value)))
    (unless (eq *capture-llm-content* :span)
      (telemetry-protocol:add-span-event
       backend span "gen_ai.client.inference.operation.details"
       :attributes (append (%call-identity call) content)))))

(defun %finish-llm-call (call result returned-p)
  "End CALL's span and record its metrics. RETURNED-P NIL: an error left it, or,
without one, the caller did."
  (let* ((seconds (%seconds-since (%call-start call)))
         (backend telemetry-protocol:*telemetry-backend*)
         (span (%call-span call))
         (condition (and (not returned-p) (%call-condition call)))
         (operation (%call-operation call))
         (routed (equal operation "route"))
         (innermost (not (or routed (%call-counted call))))
         (result (if (typep condition 'llm-incomplete-response)
                     (llm-incomplete-response-partial condition)
                     result))
         (response (and (llm-response-p result) result))
         (error-type (cond (returned-p nil)
                           (condition (llm-error-type condition))
                           (t "canceled")))
         (finish-reason (cond ((not returned-p)
                               (and (or response (%call-first-chunk call)) "error"))
                              (response (%telemetry-finish-reason
                                         (llm-response-finish-reason response)))))
         (usage (%telemetry-usage result))
         (cost (and usage
                    (%telemetry-usage-cost usage (%call-backend call) (%call-model call))))
         (response-model (%telemetry-response-model result))
         (metric-attributes
           (append (%call-identity call)
                   (%attributes telemetry-protocol:+gen-ai-response-model+ response-model)))
         (outcome (append metric-attributes
                          (%attributes telemetry-protocol:+error-type+ error-type))))
    (when condition
      (telemetry-protocol:add-span-event
       backend span "exception"
       :attributes (list "exception.type"
                         (string (class-name (class-of condition))))))
    (when (and *capture-llm-content* (%call-input call) innermost)
      (%record-llm-content call response finish-reason))
    (telemetry-protocol:end-span
     backend span
     :status (if returned-p :ok :error)
     :attributes
     (append
      (%attributes telemetry-protocol:+gen-ai-response-model+ response-model
                   telemetry-protocol:+gen-ai-response-id+
                   (and response (llm-response-id response))
                   telemetry-protocol:+gen-ai-response-finish-reasons+
                   (and finish-reason (list finish-reason))
                   "gen_ai.response.time_to_first_chunk" (%call-first-chunk call)
                   telemetry-protocol:+error-type+ error-type
                   "http.response.status_code"
                   (and (typep condition 'llm-http-error)
                        (llm-http-error-status condition))
                   +llm-router-candidate+
                   (and routed (%call-child-backend call)
                        (string-downcase
                         (class-name (class-of (%call-child-backend call))))))
      (%usage-attributes usage cost)))
    (when innermost
      (%record-seconds (if (equal operation "embeddings")
                           "gen_ai.client.embeddings.duration"
                           "gen_ai.client.inference.duration")
                       seconds outcome "GenAI client operation duration."))
    ;; A router that refuses (budget, no backend) made no call: an error
    ;; without a duration.
    (when (and error-type
               (string/= error-type "canceled")
               (not (%call-counted call)))
      (%record-point :counter +llm-client-errors+ 1 outcome
                     :unit "{error}" :description "Failed model calls.")
      (setf (%call-counted call) t))
    (when (and usage (not routed) (not (%call-usage-counted call)))
      (%record-usage-metrics operation usage cost metric-attributes)
      (setf (%call-usage-counted call) t))
    (let ((parent (%call-parent call)))
      (when parent
        (when (or innermost (%call-counted call))
          (setf (%call-counted parent) t))
        (when (%call-usage-counted call)
          (setf (%call-usage-counted parent) t))))))

(defun %call-with-llm-span (span-name operation-name backend args input streaming next)
  "Run NEXT, a function of the keyword arguments ARGS, in a span."
  (let* ((start (get-internal-real-time))
         (operation (%telemetry-operation-name backend operation-name))
         (model (%telemetry-request-model backend (getf args :model)))
         (identity (%attributes
                    telemetry-protocol:+gen-ai-operation-name+ operation
                    telemetry-protocol:+gen-ai-provider-name+
                    (and (not (equal operation "route"))
                         (%telemetry-provider-name backend))
                    telemetry-protocol:+gen-ai-request-model+ model))
         (span (telemetry-protocol:start-span
                telemetry-protocol:*telemetry-backend* span-name
                :kind :client
                :attributes (append identity (%request-attributes streaming args))))
         (call (make-instance '%llm-call
                              :parent *%llm-call* :backend backend
                              :operation operation :identity identity :model model
                              :input input :span span :start start))
         (on-part (getf args :on-part))
         (result nil)
         (returned-p nil))
    (when *%llm-call*
      (setf (%call-child-backend *%llm-call*) backend))
    (unwind-protect
         (let ((*%llm-call* call)
               (telemetry-protocol:*current-span* span)
               (telemetry-protocol:*current-trace-id*
                 (telemetry-protocol:telemetry-span-trace-id span)))
           (handler-bind ((error (lambda (c) (setf (%call-condition call) c))))
             (setf result (funcall next
                                   (if on-part
                                       (list* :on-part (%timed-on-part call on-part) args)
                                       args))
                   returned-p t))
           result)
      (%finish-llm-call call result returned-p))))

(defun %telemetry-on-p ()
  (flet ((live-p (provider)
           (and provider
                (not (typep provider 'telemetry-protocol:noop-telemetry-backend)))))
    (or (live-p telemetry-protocol:*telemetry-backend*)
        (live-p telemetry-protocol:*tracer-provider*))))

;;; Specializer T (not LLM-BACKEND): an :around with the same
;;; specializers would replace the core %CALL-WITH-OUTPUT / WITH-LLM-RESTARTS
;;; arounds. T is less specific, so those stay outermost.

(defmacro %define-llm-span (name span-name operation input-kind &key streaming)
  "The :AROUND method of generic function NAME."
  `(defmethod ,name :around ((backend t) input &rest args &key &allow-other-keys)
     (if (and (llm-backend-p backend) (%telemetry-on-p))
         (%call-with-llm-span ,span-name ,operation backend args
                              ,(and input-kind `(cons ,input-kind input))
                              ,streaming
                              (lambda (args)
                                (apply #'call-next-method backend input args)))
         (call-next-method))))

(%define-llm-span generate "generate" "chat" :turns)
(%define-llm-span stream-generate "stream-generate" "chat" :turns :streaming t)
(%define-llm-span respond "respond" "chat" :items)
(%define-llm-span stream-respond "stream-respond" "chat" :items :streaming t)
(%define-llm-span embed "embeddings" "embeddings" nil)
