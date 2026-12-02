(in-package #:llm-protocol/tests)

;;; 0.9.0: llm-protocol#23 (LLM-ERROR :CAUSE / LLM-ERROR-CAUSE).

(defun %simple-cause (text)
  (make-condition 'simple-error :format-control "~a" :format-arguments (list text)))

(deftest llm-error-cause-defaults-to-nil
  (let ((c (make-condition 'llm-protocol:llm-error :message "boom")))
    (ok (null (llm-protocol:llm-error-cause c)))
    (ok (equal "llm error: boom" (princ-to-string c))
        "no cause → report unchanged")))

(deftest llm-error-cause-on-every-protocol-class
  (let ((cause (%simple-cause "decode failed in backend")))
    (dolist (class '(llm-protocol:llm-error
                     llm-protocol:llm-http-error
                     llm-protocol:llm-context-overflow
                     llm-protocol:llm-rate-limited
                     llm-protocol:llm-overloaded
                     llm-protocol:llm-auth-error
                     llm-protocol:llm-not-found
                     llm-protocol:llm-unsupported
                     llm-protocol:llm-output-error
                     llm-protocol:llm-transport-error))
      (let ((c (make-condition class :message "outer" :cause cause)))
        (ok (eq cause (llm-protocol:llm-error-cause c)) (format nil "~a reader" class))
        (ok (search "decode failed in backend" (princ-to-string c))
            (format nil "~a report names the cause" class))))))

(deftest llm-error-cause-shares-old-readers
  (let* ((cause (%simple-cause "x"))
         (out (make-condition 'llm-protocol:llm-output-error :cause cause))
         (tr (make-condition 'llm-protocol:llm-transport-error :cause cause)))
    (ok (eq cause (llm-protocol:llm-output-error-cause out)))
    (ok (eq cause (llm-protocol:llm-error-cause out)))
    (ok (eq cause (llm-protocol:llm-transport-error-cause tr)))
    (ok (eq cause (llm-protocol:llm-error-cause tr)))))

(deftest llm-error-cause-not-repeated
  (let* ((cause (%simple-cause "connection refused"))
         (c (make-condition 'llm-protocol:llm-transport-error :cause cause :kind :connect))
         (text (princ-to-string c)))
    (ok (= 1 (loop for start = 0 then (1+ pos)
                   for pos = (search "connection refused" text :start2 start)
                   while pos count t))
        "transport report already shows the cause: printed once")))

(deftest llm-error-cause-from-make-llm-http-error-args
  (let* ((cause (%simple-cause "upstream 503"))
         (c (llm-protocol:make-llm-http-error 503 :message "busy" :cause cause)))
    (ok (typep c 'llm-protocol:llm-overloaded))
    (ok (eq cause (llm-protocol:llm-error-cause c)))
    (ok (search "(cause: upstream 503)" (princ-to-string c)))))

(deftest llm-error-unreadable-print-unchanged
  (let ((c (make-condition 'llm-protocol:llm-error :cause (%simple-cause "x"))))
    (ok (null (search "cause:" (prin1-to-string c))))))
