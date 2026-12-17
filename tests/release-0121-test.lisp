(in-package #:llm-protocol/tests)

;;; 0.12.1 (#14): transport errors in WITH-AUTO-RETRY, no router fallback on
;;; :CANCELED, jitter state seeded at first use.

(defun %failing-then-ok (n-box kind)
  (llm-protocol:make-mock-llm-backend
   :handler (lambda (backend turns &key &allow-other-keys)
              (declare (ignore backend turns))
              (incf (car n-box))
              (if (= 1 (car n-box))
                  (error 'llm-protocol:llm-transport-error :kind kind)
                  (llm-protocol:make-llm-response
                   :parts (list (llm-protocol:make-llm-text-part :text "ok"))
                   :model "mock")))))

(deftest-parametrize auto-retry-transport-kinds
  ((kind retried) (:connect t) (:reset t) (:tls t) (:timeout t) (:canceled nil))
  (let* ((n (list 0))
         (b (%failing-then-ok n kind)))
    (if retried
        (progn
          (ok (equal "ok" (llm-protocol:llm-response-text
                           (let ((llm-protocol:*retry-sleep-function* (lambda (s) (declare (ignore s)))))
                             (llm-protocol:with-auto-retry
                               (llm-protocol:generate b "hi"))))))
          (ok (= 2 (car n))))
        (progn
          (ok (signals (llm-protocol:with-auto-retry (llm-protocol:generate b "hi"))
                       'llm-protocol:llm-transport-error))
          (ok (= 1 (car n)))))))

(deftest auto-retry-declines-other-llm-errors
  (let ((n 0)
        (b nil))
    (setf b (llm-protocol:make-mock-llm-backend
             :handler (lambda (backend turns &key &allow-other-keys)
                        (declare (ignore backend turns))
                        (incf n)
                        (error 'llm-protocol:llm-error :message "plain"))))
    (ok (signals (llm-protocol:with-auto-retry (llm-protocol:generate b "hi"))
                 'llm-protocol:llm-error))
    (ok (= 1 n))))

(deftest-parametrize router-fallback-transport-kinds
  ((kind advances) (:connect t) (:timeout t) (:canceled nil))
  (let* ((n 0)
         (fail (llm-protocol:make-mock-llm-backend
                :handler (lambda (backend turns &key &allow-other-keys)
                           (declare (ignore backend turns))
                           (incf n)
                           (error 'llm-protocol:llm-transport-error :kind kind))))
         (ok-b (llm-protocol:make-mock-llm-backend :prefix "ok: "))
         (cands (list fail ok-b))
         (router (llm-protocol:make-llm-router-backend
                  :policy (llm-protocol:make-fallback-chain-policy :candidates cands)
                  :candidates cands)))
    (if advances
        (ok (equal "ok: hi" (llm-protocol:llm-response-text
                             (llm-protocol:generate router "hi"))))
        (ok (signals (llm-protocol:generate router "hi")
                     'llm-protocol:llm-transport-error)))
    (ok (= 1 n))))

(deftest retry-random-state-seeded-at-first-use
  (let ((llm-protocol:*retry-random-state* nil))
    (let ((d (llm-protocol:jittered-delay 4 0.5)))
      (ok (and (<= 2 d) (<= d 4))))
    (ok (random-state-p llm-protocol:*retry-random-state*)
        "first jittered draw seeds a fresh state")))
