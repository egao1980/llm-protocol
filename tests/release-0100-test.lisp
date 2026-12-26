(in-package #:llm-protocol/tests)

;;; 0.10.0: llm-protocol#28 (streaming fallback after parts reached the caller)
;;; and #25 (token usage recorded once per model call).

(defclass %script-stream-backend (llm-protocol:llm-backend)
  ((texts :initarg :texts :reader %script-texts)
   (fail-at :initarg :fail-at :initform nil :reader %script-fail-at
            :documentation "Index of the part before which the stream fails, or NIL.")
   (fail-times :initarg :fail-times :initform 1 :accessor %script-fail-times)
   (calls :initform 0 :accessor %script-calls))
  (:documentation "Streams TEXTS as text parts; signals a retryable 503 before
part FAIL-AT on the first FAIL-TIMES calls."))

(defmethod llm-protocol:stream-generate ((backend %script-stream-backend) turns
                                         &key model settings tools tool-choice
                                           on-part output)
  (declare (ignore turns model settings tools tool-choice output))
  (let ((fail (and (%script-fail-at backend)
                   (< (%script-calls backend) (%script-fail-times backend))))
        (parts (mapcar (lambda (s) (llm-protocol:make-llm-text-part :text s))
                       (%script-texts backend))))
    (incf (%script-calls backend))
    (loop for part in parts
          for i from 0
          do (when (and fail (= i (%script-fail-at backend)))
               (error 'llm-protocol:llm-http-error :status 503 :message "overloaded"))
             (when on-part (funcall on-part part)))
    (llm-protocol:make-llm-response :parts parts :model "script")))

(defun %script (texts &rest args)
  (apply #'make-instance '%script-stream-backend :texts texts args))

(defun %router-of (&rest candidates)
  (llm-protocol:make-llm-router-backend
   :policy (llm-protocol:make-fallback-chain-policy :candidates candidates)
   :candidates candidates))

(defun %part-texts (parts)
  (mapcar #'llm-protocol:llm-text-part-text parts))

(defun %stream-call (op backend received)
  "OP is :generate or :respond. → response; RECEIVED is a cons collecting parts."
  (let ((on-part (lambda (p) (push p (car received)))))
    (ecase op
      (:generate (llm-protocol:stream-generate backend "hi" :on-part on-part))
      (:respond (llm-protocol:stream-respond backend "hi" :on-part on-part)))))

(deftest-parametrize router-stream-falls-back-before-first-part
    ((op) (:generate) (:respond))
  (let* ((bad (%script '("partial" "more") :fail-at 0))
         (good (%script '("replacement answer")))
         (received (list nil))
         (r (%stream-call op (%router-of bad good) received)))
    (ok (equal '("replacement answer") (%part-texts (reverse (car received))))
        "caller saw only the fallback's parts")
    (ok (equal "replacement answer" (llm-protocol:llm-response-text r)))
    (ok (= 1 (%script-calls good)))))

(deftest-parametrize router-stream-signals-after-first-part
    ((op) (:generate) (:respond))
  (let* ((bad (%script '("partial" "more") :fail-at 1))
         (good (%script '("replacement answer")))
         (received (list nil)))
    (ok (signals (%stream-call op (%router-of bad good) received)
                 'llm-protocol:llm-http-error))
    (ok (equal '("partial") (%part-texts (reverse (car received)))))
    (ok (= 0 (%script-calls good)) "no silent switch to the next backend")))

(deftest-parametrize router-stream-use-next-backend-restart
    ((op) (:generate) (:respond))
  (let* ((bad (%script '("partial" "more") :fail-at 1))
         (good (%script '("replacement answer")))
         (received (list nil))
         (seen nil)
         (r (handler-bind ((llm-protocol:llm-http-error
                             (lambda (c)
                               (setf seen (car received))
                               (llm-protocol:invoke-use-next-backend c))))
              (%stream-call op (%router-of bad good) received))))
    (ok (equal '("partial") (%part-texts seen)) "handler knows what was delivered")
    (ok (equal '("partial" "replacement answer")
               (%part-texts (reverse (car received)))))
    (ok (equal "replacement answer" (llm-protocol:llm-response-text r)))))

(deftest router-stream-no-restart-without-next-candidate
  (let* ((bad (%script '("partial" "more") :fail-at 1))
         (received (list nil)))
    (ok (signals (handler-bind ((llm-protocol:llm-http-error
                                  (lambda (c)
                                    (when (find-restart 'llm-protocol:use-next-backend c)
                                      (error "unexpected restart")))))
                   (%stream-call :generate (%router-of bad) received))
                 'llm-protocol:llm-http-error))))

(deftest-parametrize auto-retry-stream-only-before-first-part
    ((fail-at retried) (0 t) (1 nil))
  (let* ((b (%script '("partial" "more") :fail-at fail-at))
         (received (list nil))
         (r (ignore-errors
              (let ((llm-protocol:*retry-sleep-function* (lambda (s) (declare (ignore s)))))
                (llm-protocol:with-auto-retry
                  (%stream-call :generate b received))))))
    (if retried
        (progn
          (ok (= 2 (%script-calls b)))
          (ok (equal '("partial" "more") (%part-texts (reverse (car received)))))
          (ok (llm-protocol:llm-response-p r)))
        (progn
          (ok (= 1 (%script-calls b)) "no automatic retry after a part")
          (ok (null r))
          (ok (equal '("partial") (%part-texts (reverse (car received)))))))))

(deftest-parametrize retry-policy-stream-only-before-first-part
    ((fail-at retried) (0 t) (1 nil))
  (let* ((b (%script '("partial" "more") :fail-at fail-at))
         (received (list nil))
         (r (ignore-errors
              (llm-protocol:with-retry-policy (:sleep (lambda (s) (declare (ignore s))))
                (%stream-call :generate b received)))))
    (ok (= (if retried 2 1) (%script-calls b)))
    (ok (eq retried (and (llm-protocol:llm-response-p r) t)))))

;;; #25: usage metrics once per model call.

(defun %token-usage-sum ()
  (loop for metric in (telemetry-protocol:recorded-metrics
                       telemetry-protocol:*telemetry-backend*)
        when (member (telemetry-protocol:telemetry-metric-name metric)
                     '("gen_ai.client.inference.usage.input_tokens"
                       "gen_ai.client.inference.usage.output_tokens")
                     :test #'equal)
          sum (telemetry-protocol:telemetry-metric-value metric)))

(defun %usage-total (r)
  (let ((u (llm-protocol:llm-response-usage r)))
    (+ (llm-protocol:llm-usage-input-tokens u)
       (llm-protocol:llm-usage-output-tokens u))))

(deftest token-usage-once-through-stream-generate
  (with-recording-llm-telemetry
    (let ((r (llm-protocol:stream-generate (llm-protocol:make-mock-llm-backend) "hi"
                                           :on-part (lambda (p) (declare (ignore p))))))
      (ok (plusp (%usage-total r)))
      (ok (= (%usage-total r) (%token-usage-sum))))))

(deftest token-usage-once-through-stream-respond
  (with-recording-llm-telemetry
    (let ((r (llm-protocol:stream-respond (llm-protocol:make-mock-llm-backend) "hi")))
      (ok (= (%usage-total r) (%token-usage-sum))))))

(deftest-parametrize token-usage-once-through-router
    ((op) (:generate) (:stream-generate))
  (with-recording-llm-telemetry
    (let* ((b (llm-protocol:make-mock-llm-backend))
           (router (llm-protocol:make-llm-router-backend :candidates (list b)))
           (r (ecase op
                (:generate (llm-protocol:generate router "hi"))
                (:stream-generate (llm-protocol:stream-generate router "hi"))))
           (spans (telemetry-protocol:recorded-spans
                   telemetry-protocol:*telemetry-backend*))
           (route (find "route" spans
                        :key (lambda (s)
                               (%tel-attr (telemetry-protocol:telemetry-span-attributes s)
                                          telemetry-protocol:+gen-ai-operation-name+))
                        :test #'equal)))
      (ok (= (%usage-total r) (%token-usage-sum)))
      (ok route "router span has its own operation name")
      (ok (equal "mock-llm-backend"
                 (%tel-attr (telemetry-protocol:telemetry-span-attributes route)
                            llm-protocol:+llm-router-candidate+))
          "router span names the chosen candidate"))))
