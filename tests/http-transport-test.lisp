(in-package #:llm-protocol/tests)

;;; 0.11.0: llm-protocol/http (#15), shared dual-typed transport errors.

(defun %http-caught (thunk)
  (handler-case (progn (funcall thunk) nil)
    (error (c) c)))

(defun %through-transport (signal &key redact)
  (%http-caught
   (lambda ()
     (llm-protocol:call-with-transport-errors
      signal :provider "p" :url "http://h/v1" :redact redact))))

(deftest http-transport-dual-types
  (dolist (row `((http-protocol:http-connection-error (:message "Connection refused")
                  :connect llm-protocol:llm-transport-connection-error)
                 (http-protocol:http-connection-error (:message "connection reset by peer")
                  :reset llm-protocol:llm-transport-connection-error)
                 (http-protocol:http-timeout-error (:message "timed out")
                  :timeout llm-protocol:llm-transport-timeout-error)
                 (http-protocol:http-tls-error (:message "bad cert")
                  :tls llm-protocol:llm-transport-tls-error)
                 (http-protocol:http-canceled (:message "stop")
                  :canceled llm-protocol:llm-transport-canceled)
                 (http-protocol:http-protocol-error (:message "incomplete HTTP response")
                  :reset llm-protocol:llm-transport-protocol-error)
                 (http-protocol:http-incomplete-response (:octets 12)
                  :reset llm-protocol:llm-transport-incomplete-response)))
    (destructuring-bind (type initargs kind class) row
      (let ((c (%through-transport (lambda () (apply #'error type initargs)))))
        (ok (typep c class) (format nil "~a → ~a" type class))
        (ok (typep c type) (format nil "still a ~a" type))
        (ok (typep c 'llm-protocol:llm-transport-error))
        (when (typep c 'llm-protocol:llm-transport-error)
          (ok (eq kind (llm-protocol:llm-transport-error-kind c)))
          (ok (typep (llm-protocol:llm-transport-error-cause c) type))
          (ok (equal "p" (llm-protocol:llm-transport-error-provider c)))
          (ok (equal "http://h/v1" (llm-protocol:llm-transport-error-url c)))
          (ok (search "talking to http://h/v1" (princ-to-string c))))))))

(deftest http-transport-keeps-octets
  (let ((c (%through-transport
            (lambda () (error 'http-protocol:http-incomplete-response :octets 42)))))
    (ok (eql 42 (http-protocol:http-incomplete-response-octets c)))))

(deftest http-transport-redact
  (let ((c (%through-transport
            (lambda () (error 'http-protocol:http-connection-error :message "key sk-secret-123"))
            :redact (lambda (s)
                      (let ((at (search "sk-secret-123" s)))
                        (if at
                            (concatenate 'string (subseq s 0 at) "[redacted]"
                                         (subseq s (+ at (length "sk-secret-123"))))
                            s))))))
    (ok (null (search "sk-secret-123" (llm-protocol:llm-error-message c))))
    (ok (search "[redacted]" (llm-protocol:llm-error-message c)))))

(deftest http-transport-pass-through
  (testing "non-transport errors keep their identity"
    (ok (typep (%through-transport (lambda () (error "programming bug"))) 'simple-error)))
  (testing "an llm-error is never wrapped again"
    (let* ((inner (make-condition 'llm-protocol:llm-transport-error :kind :timeout))
           (c (%through-transport (lambda () (error inner)))))
      (ok (eq c inner))))
  (testing "values come back"
    (ok (equal '(1 2) (multiple-value-list
                       (llm-protocol:with-transport-errors (:url "u") (values 1 2)))))))

(deftest http-transport-shield
  (let ((c (%through-transport
            (lambda ()
              (llm-protocol:without-transport-errors
                (error 'http-protocol:http-timeout-error :message "caller's own"))))))
    (ok (typep c 'http-protocol:http-timeout-error))
    (ok (not (typep c 'llm-protocol:llm-error)))))
