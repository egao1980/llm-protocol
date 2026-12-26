(in-package #:llm-protocol)

;;; Opt-in capture of prompts and answers (#26). Off unless the program sets
;;; *CAPTURE-LLM-CONTENT*; no environment variable turns it on.

(defvar *capture-llm-content* nil
  "0.15.0: where prompts and answers are recorded. NIL (default): nowhere.
:EVENT or T: on a gen_ai.client.inference.operation.details span event. :SPAN:
on span attributes. :BOTH. The text goes through the redaction policy in force
(TELEMETRY-PROTOCOL:REDACT-TEXT; the default policy when there is none) and is
then cut to *LLM-CONTENT-SIZE-LIMIT*.")

(defvar *llm-content-size-limit* 8192
  "0.15.0: most UTF-8 octets of text kept in one input or output messages
attribute, never cut inside a character. The newest input is kept. NIL: no limit.")

(defparameter +content-cut-marker+ " [truncated]")

(defun %content-redaction-policy ()
  (let ((provider telemetry-protocol:*telemetry-backend*))
    (or telemetry-protocol:*redaction-policy*
        (and (telemetry-protocol:tracer-provider-p provider)
             (telemetry-protocol:tracer-provider-redaction-policy provider))
        (telemetry-protocol:make-default-redaction-policy))))

(defun %utf-8-size (char)
  (let ((code (char-code char)))
    (cond ((< code #x80) 1) ((< code #x800) 2) ((< code #x10000) 3) (t 4))))

(defun %prefix-end (text octets)
  "(values END SIZE) of the longest prefix of TEXT within OCTETS of UTF-8."
  (loop with size = 0
        for char across text
        for end from 0
        for next = (+ size (%utf-8-size char))
        when (> next octets)
          return (values end size)
        do (setf size next)
        finally (return (values (length text) size))))

(defclass %content-budget ()
  ((octets :initarg :octets :accessor %budget-octets :documentation "NIL: no limit.")
   (policy :initarg :policy :reader %budget-policy)))

(defun %budget-spent-p (budget)
  (eql 0 (%budget-octets budget)))

(defun %captured-text (text budget)
  "TEXT redacted, then cut to what is left of BUDGET, which it uses up."
  (let* ((text (telemetry-protocol:redact-text (%budget-policy budget) text))
         (left (%budget-octets budget)))
    (if (null left)
        text
        (multiple-value-bind (end size) (%prefix-end text left)
          (cond
            ((= end (length text))
             (decf (%budget-octets budget) size)
             text)
            (t
             (setf (%budget-octets budget) 0)
             (let ((marker (length +content-cut-marker+)))
               (if (< marker left)
                   (concatenate 'string
                                (subseq text 0 (%prefix-end text (- left marker)))
                                +content-cut-marker+)
                   (subseq text 0 end)))))))))

(defun %captured-part (part budget)
  "PART as an alist in the shape of the GenAI message schemas. Media keep their
type only: no data and no URL, which may carry credentials."
  (flet ((text (x) (%captured-text (if (stringp x) x (content-text x)) budget))
         (part (type &rest pairs)
           (acons "type" type (remove nil pairs :key #'cdr))))
    (cond
      ((llm-tool-call-part-p part)
       (let ((arguments (llm-tool-call-part-arguments part)))
         (part "tool_call"
               (cons "id" (llm-tool-call-part-id part))
               (cons "name" (text (or (llm-tool-call-part-name part) "")))
               (cons "arguments" (text (if (stringp arguments)
                                           arguments
                                           (json-protocol:encode arguments)))))))
      ((llm-tool-result-part-p part)
       (part "tool_call_response"
             (cons "id" (llm-tool-result-part-id part))
             (cons "response" (text (llm-tool-result-part-content part)))))
      ((llm-image-part-p part)
       (part "image" (cons "mime_type" (llm-image-part-media-type part))))
      ((llm-audio-part-p part)
       (part "audio" (cons "mime_type" (llm-audio-part-media-type part))))
      ((compaction-part-p part)
       (part "compaction" (cons "content" (text (or (compaction-part-text part) "")))))
      ((llm-thinking-part-p part)
       (part "reasoning" (cons "content" (text (or (llm-thinking-part-text part) "")))))
      ((llm-text-part-p part)
       (part "text" (cons "content" (text (or (llm-text-part-text part) "")))))
      (t (part "other")))))

(defun %captured-parts (parts budget &key from-end)
  "PARTS until BUDGET is spent, in order; FROM-END keeps the last ones."
  (let ((kept (loop for part in (if from-end (reverse parts) parts)
                    until (%budget-spent-p budget)
                    collect (%captured-part part budget))))
    (coerce (if from-end (nreverse kept) kept) 'vector)))

(defun %new-content-budget ()
  (make-instance '%content-budget :octets *llm-content-size-limit*
                                  :policy (%content-redaction-policy)))

(defun %input-messages (turns)
  "TURNS as gen_ai.input.messages JSON."
  (let ((budget (%new-content-budget))
        (messages nil))
    (dolist (turn (reverse turns))
      (when (%budget-spent-p budget)
        (return))
      (push (list (cons "role" (string-downcase (llm-turn-role turn)))
                  (cons "parts" (%captured-parts (as-list (llm-turn-parts turn)) budget
                                                 :from-end t)))
            messages))
    (json-protocol:encode (coerce messages 'vector))))

(defun %output-messages (response finish-reason)
  "RESPONSE as gen_ai.output.messages JSON."
  (json-protocol:encode
   (vector (list* (cons "role" "assistant")
                  (cons "parts" (%captured-parts (as-list (llm-response-parts response))
                                                 (%new-content-budget)))
                  (and finish-reason
                       (list (cons "finish_reason" finish-reason)))))))

(defun %content-attributes (kind input response finish-reason)
  "Message attributes of one call. INPUT is turns or items by KIND (:TURNS,
:ITEMS). RESPONSE is NIL when the call gave none."
  (append
   (handler-case
       (list "gen_ai.input.messages"
             (%input-messages (as-list (ecase kind
                                         (:turns (coerce-turns input))
                                         (:items (items->turns (coerce-items input)))))))
     ;; Input the call itself refused.
     (llm-error () nil))
   (and response
        (list "gen_ai.output.messages" (%output-messages response finish-reason)))))
