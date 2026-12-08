(in-package #:llm-protocol)

;;; llm-protocol/http 0.1.0 (llm-protocol 0.11.0, #15) — shared transport
;;; errors for HTTP backends. Moved from llm-protocol-openai 0.8.0 so every
;;; backend types its transport failures the same way.
;;;
;;; Dual-typed classes. One LLM-TRANSPORT-ERROR subclass per http-protocol
;;;   transport type; each also inherits that http-protocol type, so a
;;;   translated condition is still every http-protocol type its cause was
;;;   (a timeout is both LLM-TRANSPORT-ERROR, kind :TIMEOUT, and
;;;   HTTP-TIMEOUT-ERROR). TRANSPORT-ERROR-CLASS picks the class by CLOS
;;;   dispatch on the cause: the most specific type wins. A cause that is no
;;;   HTTP-ERROR (a kind from its text alone) gets a plain LLM-TRANSPORT-ERROR.
;;;
;;; MAKE-TRANSPORT-ERROR cause kind &key provider url redact → the condition
;;;   (made, not signalled). Message "<kind text> talking to <url>: <cause>"
;;;   (kind text: "connection failed", "connection reset", "TLS failed",
;;;   "timed out", "canceled"), passed through REDACT (a function string →
;;;   string, e.g. one that scrubs an API key) when given. An
;;;   HTTP-INCOMPLETE-RESPONSE's octet count is kept.
;;;
;;; CALL-WITH-TRANSPORT-ERRORS thunk &key provider url redact → THUNK's
;;;   values. Inside, an ERROR that is not an LLM-ERROR and has a
;;;   TRANSPORT-ERROR-KIND-FOR kind unwinds (HANDLER-CASE) and its
;;;   MAKE-TRANSPORT-ERROR is signalled with ERROR. Anything else passes
;;;   through untouched, restarts intact. An LLM-ERROR is never wrapped again.
;;;
;;; The shield. CALL-WITHOUT-TRANSPORT-ERRORS thunk (macro
;;;   WITHOUT-TRANSPORT-ERRORS) runs THUNK outside the transport scope: a
;;;   condition it signals is never translated, even inside an enclosing
;;;   CALL-WITH-TRANSPORT-ERRORS. Backends wrap the caller's ON-PART with it,
;;;   so the caller's own failures stay the caller's.

(defvar *transport-error-scope* nil
  "True inside CALL-WITH-TRANSPORT-ERRORS, NIL inside
CALL-WITHOUT-TRANSPORT-ERRORS (the shield).")

(define-condition llm-transport-http-error
    (llm-transport-error http-protocol:http-error) ()
  (:documentation "An LLM-TRANSPORT-ERROR whose cause is an HTTP-ERROR of no more
specific transport type, and still one."))

(define-condition llm-transport-protocol-error
    (llm-transport-error http-protocol:http-protocol-error) ()
  (:documentation "An LLM-TRANSPORT-ERROR whose cause is an HTTP-PROTOCOL-ERROR
with a transport kind (\"incomplete HTTP response\" before
HTTP-INCOMPLETE-RESPONSE had a type), and still one."))

(define-condition llm-transport-connection-error
    (llm-transport-error http-protocol:http-connection-error) ()
  (:documentation "An LLM-TRANSPORT-ERROR whose cause is an HTTP-CONNECTION-ERROR
(refused, unreachable, reset or closed), and still one."))

(define-condition llm-transport-incomplete-response
    (llm-transport-error http-protocol:http-incomplete-response) ()
  (:documentation "An LLM-TRANSPORT-ERROR whose cause is an
HTTP-INCOMPLETE-RESPONSE, and still one (so also an HTTP-PROTOCOL-ERROR and an
HTTP-CONNECTION-ERROR)."))

(define-condition llm-transport-timeout-error
    (llm-transport-error http-protocol:http-timeout-error) ()
  (:documentation "An LLM-TRANSPORT-ERROR whose cause is an HTTP-TIMEOUT-ERROR
(a request timeout, or a stream's idle timeout), and still one."))

(define-condition llm-transport-tls-error
    (llm-transport-error http-protocol:http-tls-error) ()
  (:documentation "An LLM-TRANSPORT-ERROR whose cause is an HTTP-TLS-ERROR, and
still one."))

(define-condition llm-transport-canceled
    (llm-transport-error http-protocol:http-canceled) ()
  (:documentation "An LLM-TRANSPORT-ERROR whose cause is an HTTP-CANCELED, and
still one."))

(defgeneric transport-error-class (cause)
  (:documentation "The class name of the LLM-TRANSPORT-ERROR that wraps CAUSE:
the one that mixes in CAUSE's most specific http-protocol transport type.")
  (:method ((cause condition)) 'llm-transport-error)
  (:method ((cause http-protocol:http-error)) 'llm-transport-http-error)
  (:method ((cause http-protocol:http-protocol-error)) 'llm-transport-protocol-error)
  (:method ((cause http-protocol:http-connection-error)) 'llm-transport-connection-error)
  (:method ((cause http-protocol:http-incomplete-response)) 'llm-transport-incomplete-response)
  (:method ((cause http-protocol:http-timeout-error)) 'llm-transport-timeout-error)
  (:method ((cause http-protocol:http-tls-error)) 'llm-transport-tls-error)
  (:method ((cause http-protocol:http-canceled)) 'llm-transport-canceled))

(defparameter +transport-kind-texts+
  '((:connect . "connection failed") (:reset . "connection reset")
    (:tls . "TLS failed") (:timeout . "timed out") (:canceled . "canceled"))
  "Transport kind → the opening words of a translated message.")

(defun make-transport-error (cause kind &key provider url redact)
  "The LLM-TRANSPORT-ERROR (made, not signalled) for CAUSE, a transport
condition of KIND (rules: this file's header)."
  (let* ((text (%condition-text cause))
         (message (format nil "~a talking to ~a~@[: ~a~]"
                          (or (cdr (assoc kind +transport-kind-texts+))
                              (string-downcase kind))
                          (or url "the server")
                          (and (plusp (length text)) text))))
    (apply #'make-condition (transport-error-class cause)
           :cause cause :kind kind :provider provider :url url
           :message (if redact (funcall redact message) message)
           (and (typep cause 'http-protocol:http-incomplete-response)
                (list :octets (http-protocol:http-incomplete-response-octets cause))))))

(defun %untranslated-transport-kind (condition)
  "CONDITION's transport kind when CALL-WITH-TRANSPORT-ERRORS translates it,
else NIL. The cheap tests run first, so the report of anything else is never
rendered."
  (and *transport-error-scope*
       (typep condition 'error)
       (not (typep condition 'llm-error))
       (transport-error-kind-for condition)))

(deftype %untranslated-transport-condition ()
  '(satisfies %untranslated-transport-kind))

(defun call-with-transport-errors (thunk &key provider url redact)
  "THUNK's values, with its transport failures signalled as dual-typed
LLM-TRANSPORT-ERRORs (rules: this file's header)."
  (handler-case (let ((*transport-error-scope* t))
                  (funcall thunk))
    (%untranslated-transport-condition (cause)
      (error (make-transport-error cause (transport-error-kind-for cause)
                                   :provider provider :url url :redact redact)))))

(defmacro with-transport-errors ((&key provider url redact) &body body)
  "BODY through CALL-WITH-TRANSPORT-ERRORS."
  `(call-with-transport-errors (lambda () ,@body)
                               :provider ,provider :url ,url :redact ,redact))

(defun call-without-transport-errors (thunk)
  "THUNK's values; nothing it signals is translated by an enclosing
CALL-WITH-TRANSPORT-ERRORS (the shield for a caller's ON-PART)."
  (let ((*transport-error-scope* nil))
    (funcall thunk)))

(defmacro without-transport-errors (&body body)
  "BODY through CALL-WITHOUT-TRANSPORT-ERRORS."
  `(call-without-transport-errors (lambda () ,@body)))
