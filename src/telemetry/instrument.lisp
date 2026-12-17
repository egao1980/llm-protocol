(in-package #:llm-protocol)

;;; Optional GenAI spans. Load llm-protocol/telemetry — core stays dep-free.
;;; Soft-bind: *TELEMETRY-BACKEND* defaults to no-op, so these :around
;;; methods are safe to leave installed.

(defparameter +gen-ai-usage-cost+ "gen_ai.usage.cost"
  "USD cost attribute (not yet a fixed OTel GenAI key). Set when prices exist.")

(defparameter +gen-ai-token-type+ "gen_ai.token.type")

(defparameter +gen-ai-client-token-usage+ "gen_ai.client.token.usage")

(defparameter +llm-router-candidate+ "llm.router.candidate"
  "Router span attribute: class name of the candidate that answered.")

(defvar *%llm-span-frame* nil
  "Enclosing LLM span's frame, (USAGE-RECORDED-P CHILD-BACKEND). A span whose
call went through an inner LLM span (stream-generate default, router) records
no usage metric: the innermost span does, once (llm-protocol#25).")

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
NIL when no price."
  (llm-usage-cost usage (%telemetry-price-info backend model)))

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

(defun %annotate-llm-span (span backend request-model result &key (metrics t))
  (let* ((usage (%telemetry-usage result))
         (response-model (%telemetry-response-model result))
         (response-id (and (llm-response-p result) (llm-response-id result)))
         (in (and usage (llm-usage-input-tokens usage)))
         (out (and usage (llm-usage-output-tokens usage)))
         (model (or response-model request-model))
         (cost (%telemetry-usage-cost usage backend model)))
    (telemetry-protocol:instrument-gen-ai-span
     span
     :response-model response-model
     :response-id response-id
     :input-tokens in
     :output-tokens out)
    (when cost
      (telemetry-protocol:set-span-attribute
       telemetry-protocol:*telemetry-backend* span +gen-ai-usage-cost+ cost))
    (when (and metrics in)
      (telemetry-protocol:record-metric
       telemetry-protocol:*telemetry-backend* +gen-ai-client-token-usage+ in
       :unit "token"
       :attributes (list telemetry-protocol:+gen-ai-request-model+ (or model "")
                         +gen-ai-token-type+ "input")))
    (when (and metrics out)
      (telemetry-protocol:record-metric
       telemetry-protocol:*telemetry-backend* +gen-ai-client-token-usage+ out
       :unit "token"
       :attributes (list telemetry-protocol:+gen-ai-request-model+ (or model "")
                         +gen-ai-token-type+ "output")))
    span))

(defun %call-with-llm-span (span-name operation-name backend model thunk)
  (let ((request-model (%telemetry-request-model backend model))
        (operation-name (%telemetry-operation-name backend operation-name))
        (parent *%llm-span-frame*)
        (frame (list nil nil)))
    (telemetry-protocol:with-span (span-name :kind :client)
      (telemetry-protocol:instrument-gen-ai-span
       telemetry-protocol:*current-span*
       :operation-name operation-name
       :request-model request-model)
      (let* ((result (let ((*%llm-span-frame* frame))
                       (funcall thunk)))
             (routed (equal operation-name "route"))
             (record (not (or routed (first frame))))
             (usage (%telemetry-usage result)))
        (%annotate-llm-span telemetry-protocol:*current-span*
                            backend request-model result :metrics record)
        (when (and routed (second frame))
          (telemetry-protocol:set-span-attribute
           telemetry-protocol:*telemetry-backend* telemetry-protocol:*current-span*
           +llm-router-candidate+
           (string-downcase (class-name (class-of (second frame))))))
        (when parent
          (setf (second parent) backend)
          (when (or (first frame) (and record usage))
            (setf (first parent) t)))
        result))))

;;; Specializer T (not LLM-BACKEND): an :around with the same
;;; specializers would replace the core %CALL-WITH-OUTPUT / WITH-LLM-RESTARTS
;;; arounds. T is less specific, so those stay outermost.

(defun %wrap-llm-span (backend model span-name operation-name next)
  (if (llm-backend-p backend)
      (%call-with-llm-span span-name operation-name backend model next)
      (funcall next)))

(defmethod generate :around ((backend t) turns &rest args
                             &key model &allow-other-keys)
  (declare (ignore turns args))
  (%wrap-llm-span backend model "generate" "chat"
                  (lambda () (call-next-method))))

(defmethod stream-generate :around ((backend t) turns &rest args
                                    &key model &allow-other-keys)
  (declare (ignore turns args))
  (%wrap-llm-span backend model "stream-generate" "chat"
                  (lambda () (call-next-method))))

(defmethod respond :around ((backend t) turns &rest args
                            &key model &allow-other-keys)
  (declare (ignore turns args))
  (%wrap-llm-span backend model "respond" "chat"
                  (lambda () (call-next-method))))

(defmethod stream-respond :around ((backend t) turns &rest args
                                   &key model &allow-other-keys)
  (declare (ignore turns args))
  (%wrap-llm-span backend model "stream-respond" "chat"
                  (lambda () (call-next-method))))

(defmethod embed :around ((backend t) inputs &rest args
                          &key model &allow-other-keys)
  (declare (ignore inputs args))
  (%wrap-llm-span backend model "embeddings" "embeddings"
                  (lambda () (call-next-method))))
