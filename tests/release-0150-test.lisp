(in-package #:llm-protocol/tests)

;;; 0.15.0: llm-protocol#26 (duration, errors, finish reasons, cache and
;;; reasoning tokens, cost metric, opt-in content).

(defclass %wire-backend (llm-protocol:llm-backend)
  ((script :initarg :script :reader %wire-script)
   (models :initarg :models :initform nil :reader %wire-models)
   (listings :initform 0 :accessor %wire-listings))
  (:documentation "Answers GENERATE and STREAM-GENERATE itself: SCRIPT is called
with ON-PART (or NIL) and returns the response."))

(defun %wire (script &rest args)
  (apply #'make-instance '%wire-backend :script script args))

(defmethod llm-protocol:backend-model ((backend %wire-backend)) "wire-1")

(defmethod llm-protocol:list-models ((backend %wire-backend) &key)
  (incf (%wire-listings backend))
  (%wire-models backend))

(defmethod llm-protocol:generate ((backend %wire-backend) turns
                                  &key model settings tools tool-choice output)
  (declare (ignore turns model settings tools tool-choice output))
  (funcall (%wire-script backend) nil))

(defmethod llm-protocol:stream-generate ((backend %wire-backend) turns
                                         &key model settings tools tool-choice
                                           on-part output)
  (declare (ignore turns model settings tools tool-choice output))
  (funcall (%wire-script backend) on-part))

(defun %answer (&key (text "ok") (finish-reason :stop) usage parts)
  (llm-protocol:make-llm-response
   :id "resp-1" :model "wire-1-2026" :finish-reason finish-reason :usage usage
   :parts (or parts (list (llm-protocol:make-llm-text-part :text text)))))

(defun %prices (&rest prices)
  (list (apply #'llm-protocol:make-llm-model-info :id "wire-1" prices)))

(defun %spans ()
  (telemetry-protocol:recorded-spans telemetry-protocol:*telemetry-backend*))

(defun %span-attributes (&optional (span (first (%spans))))
  (telemetry-protocol:telemetry-span-attributes span))

(defun %points (name)
  (remove name (telemetry-protocol:recorded-metrics
                telemetry-protocol:*telemetry-backend*)
          :key #'telemetry-protocol:telemetry-metric-name :test-not #'equal))

(defun %point-values (name)
  (mapcar #'telemetry-protocol:telemetry-metric-value (%points name)))

(defun %point-attributes (name)
  (mapcar #'telemetry-protocol:telemetry-metric-attributes (%points name)))

(defun %everything-recorded ()
  "All names, attributes, events and metric points as one string."
  (with-standard-io-syntax
    (let ((*print-readably* nil))
      (prin1-to-string
       (list (loop for span in (%spans)
                   collect (telemetry-protocol:telemetry-span-name span)
                   collect (%span-attributes span)
                   collect (loop for event in (telemetry-protocol:telemetry-span-events span)
                                 collect (telemetry-protocol:telemetry-event-name event)
                                 collect (telemetry-protocol:telemetry-event-attributes event)))
             (loop for metric in (telemetry-protocol:recorded-metrics
                                  telemetry-protocol:*telemetry-backend*)
                   collect (telemetry-protocol:telemetry-metric-name metric)
                   collect (telemetry-protocol:telemetry-metric-value metric)
                   collect (telemetry-protocol:telemetry-metric-attributes metric)))))))

;;; --- a call that works ----------------------------------------------------

(deftest telemetry-successful-call
  (with-recording-llm-telemetry
    (llm-protocol:generate
     (%wire (lambda (on-part)
              (declare (ignore on-part))
              (sleep 0.03)
              (%answer :usage (llm-protocol:make-llm-usage
                               :input-tokens 10 :output-tokens 20
                               :cache-read-tokens 30 :cache-write-tokens 5
                               :reasoning-tokens 8))))
     "hi"
     :settings (llm-protocol:make-llm-settings :max-tokens 99 :temperature 0.5 :top-p 0.25)
     :tools (list (llm-protocol:make-llm-tool :name "a") (llm-protocol:make-llm-tool :name "b")))
    (let ((attributes (%span-attributes)))
      (loop for (key value)
              in '(("gen_ai.operation.name" "chat")
                   ("gen_ai.provider.name" "%wire-backend")
                   ("gen_ai.request.model" "wire-1")
                   ("gen_ai.response.model" "wire-1-2026")
                   ("gen_ai.response.id" "resp-1")
                   ("gen_ai.response.finish_reasons" ("stop"))
                   ("gen_ai.request.max_tokens" 99)
                   ("gen_ai.request.temperature" 0.5)
                   ("gen_ai.request.top_p" 0.25)
                   ("llm.request.tool.count" 2)
                   ;; Input tokens include the cached ones.
                   ("gen_ai.usage.input_tokens" 45)
                   ("gen_ai.usage.cache_read.input_tokens" 30)
                   ("gen_ai.usage.cache_write.input_tokens" 5)
                   ("gen_ai.usage.output_tokens" 20)
                   ("gen_ai.usage.reasoning.output_tokens" 8)
                   ("error.type" nil)
                   ("gen_ai.request.stream" nil)
                   ("llm.request.attempt" nil)
                   ("gen_ai.usage.cost" nil))
            do (ok (equal value (%tel-attr attributes key)) key)))
    (loop for (name values)
            in '(("gen_ai.client.inference.usage.input_tokens" (45))
                 ("gen_ai.client.inference.usage.output_tokens" (20))
                 ("gen_ai.client.inference.usage.cache_read.input_tokens" (30))
                 ("gen_ai.client.inference.usage.cache_write.input_tokens" (5))
                 ("gen_ai.client.inference.usage.reasoning.output_tokens" (8))
                 ("gen_ai.client.inference.operation.input_tokens" (45))
                 ("gen_ai.client.inference.operation.output_tokens" (20))
                 ("gen_ai.client.token.usage" ())
                 ("llm.client.cost" ())
                 ("llm.client.errors" ()))
          do (ok (equal values (%point-values name)) name))
    (let ((duration (first (%points "gen_ai.client.inference.duration"))))
      (ok (<= 0.02 (telemetry-protocol:telemetry-metric-value duration) 5))
      (ok (equal "s" (telemetry-protocol:telemetry-metric-unit duration)))
      (ok (eq :histogram (telemetry-protocol:telemetry-metric-kind duration)))
      (ok (= 0.01 (first (telemetry-protocol:telemetry-metric-boundaries duration)))))))

(deftest telemetry-unreported-tokens-are-absent
  (with-recording-llm-telemetry
    (llm-protocol:generate
     (%wire (lambda (on-part)
              (declare (ignore on-part))
              (%answer :usage (llm-protocol:make-llm-usage :input-tokens 1 :output-tokens 0))))
     "hi")
    (dolist (key '("gen_ai.usage.cache_read.input_tokens"
                   "gen_ai.usage.cache_write.input_tokens"
                   "gen_ai.usage.reasoning.output_tokens"))
      (ok (null (%tel-attr (%span-attributes) key)) key))
    (ok (null (%points "gen_ai.client.inference.usage.cache_read.input_tokens")))
    (ok (null (%points "gen_ai.client.inference.usage.output_tokens"))
        "a counter gets positive amounts only")))

(deftest-parametrize telemetry-finish-reasons
    ((reason expected)
     (:stop "stop") (:length "length") (:tool-use "tool_call")
     (:content-filter "content_filter") (:refusal "refusal")
     (:pause-turn "pause_turn") (:compaction "compaction") (:incomplete "error"))
  (with-recording-llm-telemetry
    (llm-protocol:generate (%wire (lambda (on-part)
                                    (declare (ignore on-part))
                                    (%answer :finish-reason reason)))
                           "hi")
    (ok (equal (list expected)
               (%tel-attr (%span-attributes) "gen_ai.response.finish_reasons")))))

(deftest telemetry-embeddings
  (with-recording-llm-telemetry
    (llm-protocol:embed (llm-protocol:make-mock-llm-backend) "four")
    (ok (equal "mock" (%tel-attr (%span-attributes) "gen_ai.provider.name")))
    (ok (= 1 (length (%points "gen_ai.client.embeddings.duration"))))
    (ok (= 1 (length (%points "gen_ai.client.embeddings.operation.input_tokens"))))
    (ok (null (%points "gen_ai.client.inference.duration")))
    (ok (null (%points "gen_ai.client.inference.usage.input_tokens")))))

;;; --- cost ------------------------------------------------------------------

(deftest-parametrize telemetry-cost
    ((prices usage expected)
     ('(:input-price 2 :output-price 10) '(:input-tokens 1000 :output-tokens 100) 0.003d0)
     ('(:input-price 2 :output-price 10 :cache-read-price 1)
      '(:input-tokens 1000 :output-tokens 100 :cache-read-tokens 1000) 0.004d0)
     ('(:input-price 2) '(:input-tokens 1000) 0.002d0)
     ('(:input-price 0 :output-price 0) '(:input-tokens 1000 :output-tokens 1) 0d0)
     ;; Unknown is absent, not zero.
     ('() '(:input-tokens 1000 :output-tokens 100) nil)
     ('(:input-price 2) '(:input-tokens 1000 :output-tokens 100) nil)
     ('(:output-price 2) '(:input-tokens 1000 :output-tokens 100) nil)
     ('(:input-price 2 :output-price 10) nil nil)
     ('(:input-price 2 :output-price 10) '(:total-tokens 5) nil))
  (with-recording-llm-telemetry
    (llm-protocol:generate
     (%wire (lambda (on-part)
              (declare (ignore on-part))
              (%answer :usage (and usage (apply #'llm-protocol:make-llm-usage usage))))
            :models (apply #'%prices prices))
     "hi")
    (let ((cost (%tel-attr (%span-attributes) "gen_ai.usage.cost"))
          (points (%point-values "llm.client.cost")))
      (cond
        (expected
         (ok (< (abs (- cost expected)) 1d-12))
         (ok (equal (list cost) points)))
        (t
         (ok (null cost))
         (ok (null points)))))))

;;; --- errors ----------------------------------------------------------------

(defparameter *prompt-marker* "XYZZY-PROMPT")

(defun %failure (class &rest args)
  (apply #'make-condition class :message (format nil "bad prompt: ~a" *prompt-marker*) args))

(deftest-parametrize telemetry-error-types
    ((condition expected)
     ((llm-protocol:make-llm-http-error 429 :body *prompt-marker* :message *prompt-marker*)
      "llm-rate-limited")
     ((llm-protocol:make-llm-http-error 503 :body *prompt-marker*) "llm-overloaded")
     ((llm-protocol:make-llm-http-error 401 :body *prompt-marker*) "llm-auth-error")
     ((llm-protocol:make-llm-http-error 404 :body *prompt-marker*) "llm-not-found")
     ((llm-protocol:make-llm-http-error 418 :body *prompt-marker*) "llm-http-error")
     ((%failure 'llm-protocol:llm-context-overflow) "llm-context-overflow")
     ((%failure 'llm-protocol:llm-budget-exceeded) "llm-budget-exceeded")
     ((%failure 'llm-protocol:llm-unsupported) "llm-unsupported")
     ((%failure 'llm-protocol:llm-transport-error :kind :timeout
                :url (format nil "https://u:~a@host/" *prompt-marker*))
      "timeout")
     ((%failure 'llm-protocol:llm-transport-error :kind :reset) "reset")
     ((%failure 'llm-protocol:llm-error) "llm-error")
     ((make-condition 'simple-error :format-control *prompt-marker*) "_OTHER"))
  (with-recording-llm-telemetry
    (handler-case (llm-protocol:generate
                   (%wire (lambda (on-part) (declare (ignore on-part)) (error condition)))
                   "hi")
      (error () nil))
    (ok (equal expected (llm-protocol:llm-error-type condition)))
    (ok (eq :error (telemetry-protocol:telemetry-span-status (first (%spans)))))
    (ok (telemetry-protocol:telemetry-span-ended-p (first (%spans))))
    (ok (equal expected (%tel-attr (%span-attributes) "error.type")))
    (dolist (name '("llm.client.errors" "gen_ai.client.inference.duration"))
      (ok (= 1 (length (%points name))) name)
      (ok (equal expected (%tel-attr (first (%point-attributes name)) "error.type")) name))
    (ok (not (search *prompt-marker* (%everything-recorded)))
        "no error message is recorded")))

(deftest telemetry-error-has-http-status
  (with-recording-llm-telemetry
    (handler-case (llm-protocol:generate
                   (%wire (lambda (on-part) (declare (ignore on-part))
                            (error (llm-protocol:make-llm-http-error 429))))
                   "hi")
      (llm-protocol:llm-rate-limited () nil))
    (ok (eql 429 (%tel-attr (%span-attributes) "http.response.status_code")))
    (ok (null (%tel-attr (first (%point-attributes "llm.client.errors"))
                         "http.response.status_code")))))

(deftest telemetry-budget-exceeded-is-an-error-without-a-duration
  (with-recording-llm-telemetry
    (let ((router (llm-protocol:make-llm-router-backend
                   :candidates (list (llm-protocol:make-mock-llm-backend))
                   :policy (llm-protocol:make-budget-policy
                            :inner (llm-protocol:make-fallback-chain-policy)
                            :budget (llm-protocol:make-llm-budget :max-tokens 1)))))
      (llm-protocol:generate router "use the budget up")
      (ok (signals (llm-protocol:generate router "hi") 'llm-protocol:llm-budget-exceeded))
      (ok (= 1 (length (%points "gen_ai.client.inference.duration"))))
      (ok (equal '("llm-budget-exceeded")
                 (mapcar (lambda (a) (%tel-attr a "error.type"))
                         (%point-attributes "llm.client.errors")))))))

;;; --- streams ----------------------------------------------------------------

(defun %text (text) (llm-protocol:make-llm-text-part :text text))

(deftest telemetry-stream-time-to-first-chunk
  (with-recording-llm-telemetry
    (llm-protocol:stream-generate
     (%wire (lambda (on-part)
              (funcall on-part (%text ""))
              (sleep 0.05)
              (funcall on-part (%text "a"))
              (sleep 0.05)
              (funcall on-part (%text "b"))
              (%answer)))
     "hi" :on-part (lambda (part) (declare (ignore part)) nil))
    (let ((first-chunk (%tel-attr (%span-attributes) "gen_ai.response.time_to_first_chunk"))
          (duration (first (%point-values "gen_ai.client.inference.duration"))))
      (ok (eq t (%tel-attr (%span-attributes) "gen_ai.request.stream")))
      (ok (<= 0.04 first-chunk) "the empty part is not a chunk")
      (ok (<= (+ first-chunk 0.04) duration))
      (ok (equal (list first-chunk)
                 (%point-values "gen_ai.client.inference.time_to_first_chunk"))))))

(deftest telemetry-abandoned-stream
  (with-recording-llm-telemetry
    (ok (eq :enough
            (block reading
              (llm-protocol:stream-generate
               (%wire (lambda (on-part) (funcall on-part (%text "a")) (%answer)))
               "hi" :on-part (lambda (part)
                               (declare (ignore part))
                               (return-from reading :enough))))))
    (ok (= 1 (length (%spans))))
    (ok (telemetry-protocol:telemetry-span-ended-p (first (%spans))))
    (ok (equal "canceled" (%tel-attr (%span-attributes) "error.type")))
    (ok (equal '("error") (%tel-attr (%span-attributes) "gen_ai.response.finish_reasons")))
    (ok (= 1 (length (%points "gen_ai.client.inference.duration"))))
    (ok (null (%points "llm.client.errors")) "giving up is not an error")))

(deftest telemetry-error-handled-by-the-backend-is-not-the-outcome
  (with-recording-llm-telemetry
    (block reading
      (llm-protocol:stream-generate
       (%wire (lambda (on-part)
                (ignore-errors (error "tried again inside"))
                (funcall on-part (%text "a"))
                (%answer)))
       "hi" :on-part (lambda (part)
                       (declare (ignore part))
                       (return-from reading))))
    (ok (equal "canceled" (%tel-attr (%span-attributes) "error.type")))
    (telemetry-protocol:clear-telemetry)
    (llm-protocol:generate (%wire (lambda (on-part)
                                    (declare (ignore on-part))
                                    (ignore-errors (error "tried again inside"))
                                    (%answer)))
                           "hi")
    (ok (null (%tel-attr (%span-attributes) "error.type")))
    (ok (null (telemetry-protocol:telemetry-span-events (first (%spans)))))))

(deftest telemetry-broken-stream-keeps-the-partial-usage
  (with-recording-llm-telemetry
    (ok (signals
         (llm-protocol:stream-generate
          (%wire (lambda (on-part)
                   (funcall on-part (%text "half"))
                   (llm-protocol:signal-incomplete-response
                    (%answer :text "half" :finish-reason :incomplete
                             :usage (llm-protocol:make-llm-usage :input-tokens 7
                                                                 :output-tokens 3)))))
          "hi" :on-part #'identity)
         'llm-protocol:llm-incomplete-response))
    (ok (= 1 (length (%spans))))
    (ok (equal "llm-incomplete-response" (%tel-attr (%span-attributes) "error.type")))
    (ok (equal '("error") (%tel-attr (%span-attributes) "gen_ai.response.finish_reasons")))
    (ok (equal '(7) (%point-values "gen_ai.client.inference.usage.input_tokens")))
    (ok (= 1 (length (%points "gen_ai.client.inference.duration"))))
    (ok (= 1 (length (%points "llm.client.errors"))))))

;;; --- once per model call -----------------------------------------------------

(deftest-parametrize telemetry-counts-a-call-once
    ((call first-chunks)
     ((lambda (b) (llm-protocol:generate b "hi")) 0)
     ((lambda (b) (llm-protocol:respond b "hi")) 0)
     ((lambda (b) (llm-protocol:stream-generate b "hi")) 0)
     ((lambda (b) (llm-protocol:stream-generate b "hi" :on-part #'identity)) 1)
     ((lambda (b) (llm-protocol:stream-respond b "hi" :on-part #'identity)) 1)
     ((lambda (b)
        (llm-protocol:stream-respond
         (llm-protocol:make-llm-router-backend :candidates (list b)) "hi"
         :on-part #'identity))
      1))
  (with-recording-llm-telemetry
    (funcall call (llm-protocol:make-mock-llm-backend
                   :models (list (llm-protocol:make-llm-model-info
                                  :id "mock" :input-price 1 :output-price 1))))
    (dolist (name '("gen_ai.client.inference.duration"
                    "gen_ai.client.inference.usage.input_tokens"
                    "gen_ai.client.inference.operation.output_tokens"
                    "llm.client.cost"))
      (ok (= 1 (length (%points name))) name))
    (ok (= first-chunks
           (length (%points "gen_ai.client.inference.time_to_first_chunk"))))))

(deftest telemetry-router-fallback-counts-both-candidates
  (with-recording-llm-telemetry
    (llm-protocol:generate
     (let ((candidates (list (%wire (lambda (on-part) (declare (ignore on-part))
                                      (error (llm-protocol:make-llm-http-error 503))))
                             (llm-protocol:make-mock-llm-backend))))
       (llm-protocol:make-llm-router-backend
        :candidates candidates
        :policy (llm-protocol:make-fallback-chain-policy :candidates candidates)))
     "hi")
    (ok (= 2 (length (%points "gen_ai.client.inference.duration"))))
    (ok (= 1 (length (%points "llm.client.errors"))))
    (ok (equal '("mock" "%wire-backend")
               (sort (mapcar (lambda (a) (%tel-attr a "gen_ai.provider.name"))
                             (%point-attributes "gen_ai.client.inference.duration"))
                     #'string>)))))

(deftest-parametrize telemetry-one-span-per-attempt
    ((with-retry)
     ((lambda (thunk)
        (llm-protocol:with-retry-policy (:sleep #'identity) (funcall thunk))))
     ((lambda (thunk)
        (handler-bind ((llm-protocol:llm-rate-limited #'llm-protocol:invoke-retry))
          (funcall thunk)))))
  (with-recording-llm-telemetry
    (let ((left 2))
      (funcall with-retry
               (lambda ()
                 (llm-protocol:generate
                  (%wire (lambda (on-part)
                           (declare (ignore on-part))
                           (if (minusp (decf left))
                               (%answer)
                               (error (llm-protocol:make-llm-http-error 429)))))
                  "hi"))))
    (ok (equal '(1 1 2 3)
               (sort (cons (llm-protocol:current-llm-attempt)
                           (mapcar (lambda (span)
                                     (or (%tel-attr (%span-attributes span)
                                                    llm-protocol:+llm-request-attempt+)
                                         1))
                                   (%spans)))
                     #'<)))
    (ok (= 3 (length (%points "gen_ai.client.inference.duration"))))
    (ok (= 2 (length (%points llm-protocol:+llm-client-errors+))))))

;;; --- metric attributes ---------------------------------------------------------

(deftest telemetry-metric-attributes-stay-few
  (with-recording-llm-telemetry
    (telemetry-protocol:with-telemetry-attributes ("user.id" "alice" "session.id" "s1"
                                                   "tenant.id" "sales")
      (llm-protocol:stream-generate
       (%wire (lambda (on-part)
                (funcall on-part (%text "a"))
                (%answer :usage (llm-protocol:make-llm-usage :input-tokens 1 :output-tokens 1)))
              :models (%prices :input-price 1 :output-price 1))
       "hi" :on-part #'identity)
      (ignore-errors
       (llm-protocol:generate (%wire (lambda (on-part) (declare (ignore on-part))
                                       (error (llm-protocol:make-llm-http-error 500))))
                              "hi")))
    (ok (equal "alice" (%tel-attr (%span-attributes) "user.id")))
    (ok (equal "sales" (%tel-attr (%span-attributes) "tenant.id")))
    (let ((keys (remove-duplicates
                 (loop for metric in (telemetry-protocol:recorded-metrics
                                      telemetry-protocol:*telemetry-backend*)
                       append (loop for (key nil) on (telemetry-protocol:telemetry-metric-attributes metric)
                                      by #'cddr
                                    collect key))
                 :test #'equal)))
      (ok (equal '("error.type" "gen_ai.operation.name" "gen_ai.provider.name"
                   "gen_ai.request.model" "gen_ai.response.model" "gen_ai.token.modality"
                   "tenant.id")
                 (sort keys #'string<))))))

;;; --- content --------------------------------------------------------------------

(defun %conversation (marker)
  "System text, prompt, tool call and tool result, each with MARKER."
  (list (llm-protocol:system-turn (format nil "system ~a" marker))
        (llm-protocol:user-turn (format nil "prompt ~a" marker))
        (llm-protocol:assistant-turn
         "" :thinking (format nil "thinking ~a" marker)
            :tool-calls (list (llm-protocol:make-llm-tool-call-part
                               :id "c1" :name "lookup"
                               :arguments (format nil "{\"q\":\"~a\",\"api_key\":\"sk-77\"}"
                                                  marker))))
        (llm-protocol:tool-turn "c1" (format nil "result ~a" marker))))

(defun %details ()
  "Attributes of the content event, on whichever span has it, or NIL."
  (let ((event (find "gen_ai.client.inference.operation.details"
                     (mapcan (lambda (span)
                               (copy-list (telemetry-protocol:telemetry-span-events span)))
                             (%spans))
                     :key #'telemetry-protocol:telemetry-event-name :test #'equal)))
    (and event (telemetry-protocol:telemetry-event-attributes event))))

(defun %messages (attributes key)
  "Decoded messages as ((role part...) ...), a part as an alist of strings."
  (map 'list (lambda (message)
               (cons (gethash "role" message)
                     (map 'list (lambda (part)
                                  (sort (loop for k being the hash-keys of part
                                                using (hash-value v)
                                              collect (cons k v))
                                        #'string< :key #'car))
                          (gethash "parts" message))))
       (json-protocol:decode (%tel-attr attributes key))))

(deftest content-is-off-by-default
  (ok (null llm-protocol:*capture-llm-content*))
  (with-recording-llm-telemetry
    (let ((telemetry-protocol:*record-exception-messages* nil)
          (settings (llm-protocol:make-llm-settings :stop (list *prompt-marker*)))
          (tools (list (llm-protocol:make-llm-tool :name *prompt-marker*
                                                   :description *prompt-marker*))))
      (flet ((run (script)
               (ignore-errors
                (telemetry-protocol:with-span ("caller")
                  (llm-protocol:stream-generate
                   (%wire script) (%conversation *prompt-marker*)
                   :settings settings :tools tools :on-part #'identity)))))
        (run (lambda (on-part)
               (funcall on-part (%text *prompt-marker*))
               (%answer :text *prompt-marker*)))
        (run (lambda (on-part)
               (funcall on-part (%text *prompt-marker*))
               (llm-protocol:signal-incomplete-response
                (%answer :text *prompt-marker*) :message *prompt-marker*)))
        (run (lambda (on-part)
               (declare (ignore on-part))
               (error (llm-protocol:make-llm-http-error
                       400 :body *prompt-marker* :message *prompt-marker*
                           :url (format nil "https://h/?key=~a" *prompt-marker*)))))))
    (ok (= 6 (length (%spans))))
    (ok (not (search *prompt-marker* (%everything-recorded))))
    (ok (null (%details)))))

(deftest content-goes-on-an-event
  (with-recording-llm-telemetry
    (let ((llm-protocol:*capture-llm-content* :event))
      (llm-protocol:generate
       (%wire (lambda (on-part) (declare (ignore on-part)) (%answer :text "the answer")))
       (%conversation "m")))
    (let ((details (%details)))
      (ok (equal "chat" (%tel-attr details "gen_ai.operation.name")))
      (ok (equal '(("system" (("content" . "system m") ("type" . "text")))
                   ("user" (("content" . "prompt m") ("type" . "text"))))
                 (subseq (%messages details "gen_ai.input.messages") 0 2)))
      (let ((text (%tel-attr details "gen_ai.input.messages")))
        (ok (search "thinking m" text))
        (ok (search "result m" text))
        (ok (search "lookup" text))
        (ok (not (search "sk-77" text)) "the default policy redacts tool arguments"))
      (ok (equal '(("assistant" (("content" . "the answer") ("type" . "text"))))
                 (%messages details "gen_ai.output.messages")))
      (ok (search "\"finish_reason\":\"stop\"" (%tel-attr details "gen_ai.output.messages"))))
    (ok (null (%tel-attr (%span-attributes) "gen_ai.input.messages")))
    (ok (null (search "the answer" (prin1-to-string
                                    (mapcar #'telemetry-protocol:telemetry-metric-attributes
                                            (telemetry-protocol:recorded-metrics
                                             telemetry-protocol:*telemetry-backend*))))))))

(deftest-parametrize content-destinations
    ((where event-p span-p) (t t nil) (:event t nil) (:span nil t) (:both t t) (nil nil nil))
  (with-recording-llm-telemetry
    (let ((llm-protocol:*capture-llm-content* where))
      (llm-protocol:generate (llm-protocol:make-mock-llm-backend) "hi"))
    (ok (eq event-p (and (%details) t)))
    (ok (eq span-p (and (%tel-attr (%span-attributes) "gen_ai.input.messages") t)))
    (ok (eq span-p (and (%tel-attr (%span-attributes) "gen_ai.output.messages") t)))))

(deftest content-of-items-and-failures
  (with-recording-llm-telemetry
    (let ((llm-protocol:*capture-llm-content* t))
      (llm-protocol:respond (llm-protocol:make-mock-llm-backend) "an item")
      (ok (search "an item" (%tel-attr (%details) "gen_ai.input.messages")))
      (telemetry-protocol:clear-telemetry)
      (ignore-errors
       (llm-protocol:stream-generate
        (%wire (lambda (on-part)
                 (funcall on-part (%text "half"))
                 (llm-protocol:signal-incomplete-response (%answer :text "half"))))
        "hi" :on-part #'identity))
      (ok (search "half" (%tel-attr (%details) "gen_ai.output.messages")))
      (telemetry-protocol:clear-telemetry)
      (ignore-errors
       (llm-protocol:generate
        (%wire (lambda (on-part) (declare (ignore on-part)) (error "secret message")))
        "hi"))
      (ok (%tel-attr (%details) "gen_ai.input.messages"))
      (ok (null (%tel-attr (%details) "gen_ai.output.messages")))
      (ok (not (search "secret message" (%everything-recorded)))
          "error messages stay out with capture on, too"))))

(deftest-parametrize content-size-limit
    ((text limit expected)
     ("0123456789" 10 "0123456789")
     ("0123456789abcdef" 14 "01 [truncated]")
     ("0123456789" 4 "0123")
     ("0123456789" 0 nil)
     ;; Two and four octets per character: never half of one.
     ((make-string 10 :initial-element (code-char #xE9)) 5
      (make-string 2 :initial-element (code-char #xE9)))
     ((make-string 10 :initial-element (code-char #x1F600)) 7
      (string (code-char #x1F600)))
     ((make-string 10 :initial-element (code-char #x1F600)) 18
      (format nil "~a [truncated]" (code-char #x1F600))))
  (with-recording-llm-telemetry
    (let ((llm-protocol:*capture-llm-content* t)
          (llm-protocol:*llm-content-size-limit* limit))
      (llm-protocol:generate (%wire (lambda (on-part) (declare (ignore on-part)) (%answer)))
                             text))
    (let ((messages (%messages (%details) "gen_ai.input.messages")))
      (ok (equal expected
                 (cdr (assoc "content" (second (first messages)) :test #'equal)))))))

(deftest content-limit-keeps-the-newest-input
  (with-recording-llm-telemetry
    (let ((llm-protocol:*capture-llm-content* t)
          (llm-protocol:*llm-content-size-limit* 8))
      (llm-protocol:generate
       (%wire (lambda (on-part) (declare (ignore on-part)) (%answer)))
       (list (llm-protocol:user-turn "oldest") (llm-protocol:user-turn "newer")
             (llm-protocol:user-turn "newest"))))
    (ok (equal '("ne" "newest")
               (mapcar (lambda (message)
                         (cdr (assoc "content" (second message) :test #'equal)))
                       (%messages (%details) "gen_ai.input.messages"))))))

(defclass %shouting-policy (telemetry-protocol:redaction-policy) ())

(defmethod telemetry-protocol:redact-text ((policy %shouting-policy) text)
  (string-upcase text))

(deftest content-goes-through-the-policy-in-force
  (with-recording-llm-telemetry
    (let ((llm-protocol:*capture-llm-content* t)
          (telemetry-protocol:*redaction-policy* (make-instance '%shouting-policy)))
      (llm-protocol:generate (llm-protocol:make-mock-llm-backend) "quiet"))
    (ok (search "QUIET" (%tel-attr (%details) "gen_ai.input.messages")))
    (ok (search "ECHO: QUIET" (%tel-attr (%details) "gen_ai.output.messages"))))
  (testing "cutting comes after redaction"
    (with-recording-llm-telemetry
      (let ((llm-protocol:*capture-llm-content* t)
            (llm-protocol:*llm-content-size-limit* 24))
        (llm-protocol:generate (llm-protocol:make-mock-llm-backend)
                               "password=hunter2hunter2hunter2"))
      (ok (not (search "hunter" (%everything-recorded)))))))

(deftest content-leaves-media-out
  (with-recording-llm-telemetry
    (let ((llm-protocol:*capture-llm-content* t))
      (llm-protocol:generate
       (%wire (lambda (on-part) (declare (ignore on-part)) (%answer)))
       (llm-protocol:make-llm-turn
        :parts (list (llm-protocol:make-llm-image-part :url "https://u:pw@h/x.png"
                                                       :media-type "image/png" :data "QUJD")))))
    (ok (equal '(("user" (("mime_type" . "image/png") ("type" . "image"))))
               (%messages (%details) "gen_ai.input.messages")))))

;;; --- telemetry off ----------------------------------------------------------------

(deftest telemetry-off-does-nothing
  (let ((telemetry-protocol:*telemetry-backend* (telemetry-protocol:make-noop-telemetry-backend))
        (telemetry-protocol:*tracer-provider* nil)
        (llm-protocol:*capture-llm-content* t)
        (backend (%wire (lambda (on-part)
                          (declare (ignore on-part))
                          (ok (null telemetry-protocol:*current-span*))
                          (%answer :usage (llm-protocol:make-llm-usage :input-tokens 1))))))
    (llm-protocol:generate backend "hi")
    (ok (zerop (%wire-listings backend)) "no price lookup")))

(deftest telemetry-metrics-without-a-span-backend
  (let* ((telemetry-protocol:*telemetry-backend* (telemetry-protocol:make-noop-telemetry-backend))
         (sink (telemetry-protocol:make-recording-telemetry-backend))
         (telemetry-protocol:*tracer-provider* sink))
    (llm-protocol:generate (llm-protocol:make-mock-llm-backend) "hi")
    (ok (find "gen_ai.client.inference.duration"
              (telemetry-protocol:recorded-metrics sink)
              :key #'telemetry-protocol:telemetry-metric-name :test #'equal))))
