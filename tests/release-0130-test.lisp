(in-package #:llm-protocol/tests)

;;; 0.13.0: fixes from the 2026-12-17 review (llm-protocol#35 to #39).

(defun %text-turn (role text)
  (llm-protocol:make-llm-turn
   :role role :parts (list (llm-protocol:make-llm-text-part :text text))))

(defun %tool-exchange-history ()
  "sys, u1, assistant(tool call c1), tool(c1), assistant, u2, a2."
  (list (%text-turn :system "sys")
        (%text-turn :user "u1")
        (llm-protocol:make-llm-turn
         :role :assistant
         :parts (list (llm-protocol:make-llm-tool-call-part :id "c1" :name "f")))
        (llm-protocol:make-llm-turn
         :role :tool
         :parts (list (llm-protocol:make-llm-tool-result-part :id "c1" :content "r")))
        (%text-turn :assistant "a")
        (%text-turn :user "u2")
        (%text-turn :assistant "a2")))

(defun %roles (turns)
  (mapcar #'llm-protocol:llm-turn-role turns))

;;; #35: :output with tools.

(defun %tool-call-then-json-backend (n-box)
  (llm-protocol:make-mock-llm-backend
   :handler (lambda (backend turns &key &allow-other-keys)
              (declare (ignore backend turns))
              (incf (car n-box))
              (if (= 1 (car n-box))
                  (llm-protocol:make-llm-response
                   :parts (list (llm-protocol:make-llm-tool-call-part
                                 :id "c1" :name "lookup"))
                   :finish-reason :tool-use
                   :usage (llm-protocol:make-llm-usage :input-tokens 1000
                                                       :output-tokens 10))
                  (llm-protocol:make-llm-response
                   :parts (list (llm-protocol:make-llm-text-part
                                 :text "{\"name\":\"Oslo\",\"country\":\"NO\"}"))
                   :usage (llm-protocol:make-llm-usage :input-tokens 100
                                                       :output-tokens 5))))))

(deftest-parametrize output-with-tool-call-returns-the-call
    ((schema) ('%llm-city) ((make-hash-table :test #'equal)))
  (let* ((n (list 0))
         (b (%tool-call-then-json-backend n))
         (r (llm-protocol:generate b "q" :output schema
                                   :tools (list (llm-protocol:make-llm-tool
                                                 :name "lookup")))))
    (ok (= 1 (car n)) "one request")
    (ok (eq :tool-use (llm-protocol:llm-response-finish-reason r)))
    (ok (= 1 (length (llm-protocol:llm-response-tool-calls r))))
    (ok (null (llm-protocol:llm-response-output r)))
    (ok (= 1000 (llm-protocol:llm-usage-input-tokens
                 (llm-protocol:llm-response-usage r))))))

(deftest output-repair-keeps-first-usage
  (let* ((n 0)
         (b (llm-protocol:make-mock-llm-backend
             :handler (lambda (backend turns &key &allow-other-keys)
                        (declare (ignore backend turns))
                        (incf n)
                        (llm-protocol:make-llm-response
                         :parts (list (llm-protocol:make-llm-text-part
                                       :text (if (= n 1)
                                                 "not-json"
                                                 "{\"name\":\"Oslo\",\"country\":\"NO\"}")))
                         :usage (if (= n 1)
                                    (llm-protocol:make-llm-usage :input-tokens 1000
                                                                 :output-tokens 10)
                                    (llm-protocol:make-llm-usage :input-tokens 100
                                                                 :output-tokens 5))))))
         (r (llm-protocol:generate b "city" :output '%llm-city))
         (usage (llm-protocol:llm-response-usage r)))
    (ok (= 2 n))
    (ok (llm-protocol:llm-response-output r))
    (ok (= 1100 (llm-protocol:llm-usage-input-tokens usage)))
    (ok (= 15 (llm-protocol:llm-usage-output-tokens usage)))))

;;; #36: FIT-TURNS keeps tool exchanges whole and the newest user turn.

(deftest-parametrize fit-turns-never-opens-on-a-tool-turn
    ((budget) (6) (5) (4) (3))
  (let* ((b (llm-protocol:make-mock-llm-backend))
         (kept (llm-protocol:fit-turns (%tool-exchange-history) b :policy budget))
         (non-sys (remove :system kept :key #'llm-protocol:llm-turn-role)))
    (ok (eq :system (llm-protocol:llm-turn-role (first kept))))
    (ok (not (eq :tool (llm-protocol:llm-turn-role (first non-sys)))))
    (ok (find "u2" kept :key #'llm-protocol:turn-text :test #'equal)
        "newest user turn kept")))

(deftest fit-turns-over-budget-system-keeps-last-user-turn
  (let* ((b (llm-protocol:make-mock-llm-backend))
         (kept (llm-protocol:fit-turns
                (list (%text-turn :system (make-string 400 :initial-element #\x))
                      (%text-turn :user "the question"))
                b :policy 50)))
    (ok (equal '(:system :user) (%roles kept)))))

(deftest fit-turns-drops-call-with-its-results
  (let* ((b (llm-protocol:make-mock-llm-backend))
         (history (%tool-exchange-history))
         (all (llm-protocol:count-tokens b history))
         ;; Dropping u1 is not enough; the next unit is the call + its result.
         (kept (llm-protocol:fit-turns history b :policy (- all 2))))
    (ok (equal '(:system :assistant :user :assistant) (%roles kept)))))

(deftest count-tokens-image-and-audio-parts
  (let ((b (llm-protocol:make-mock-llm-backend)))
    (ok (= llm-protocol:*image-part-tokens*
           (llm-protocol:count-tokens
            b (llm-protocol:make-llm-turn
               :parts (list (llm-protocol:make-llm-image-part
                             :media-type "image/png"
                             :data (make-string 4000 :initial-element #\A)))))))
    (ok (plusp (llm-protocol:count-tokens
                b (llm-protocol:make-llm-audio-part :media-type "audio/wav"
                                                    :data "AAAA"))))))

;;; #37: WITH-AUTO-RETRY is bounded and waits.

(defun %always-rate-limited (n-box)
  (llm-protocol:make-mock-llm-backend
   :handler (lambda (backend turns &key &allow-other-keys)
              (declare (ignore backend turns))
              (incf (car n-box))
              (error 'llm-protocol:llm-rate-limited :status 429 :retry-after 30))))

(deftest with-auto-retry-bounded-and-waits-retry-after
  (let* ((n (list 0))
         (slept '())
         (llm-protocol:*retry-policy*
           (llm-protocol:make-retry-policy :max-attempts 3 :max-delay 60))
         (llm-protocol:*retry-sleep-function* (lambda (s) (push s slept))))
    (ok (signals (llm-protocol:with-auto-retry
                   (llm-protocol:generate (%always-rate-limited n) "q"))
                 'llm-protocol:llm-rate-limited))
    (ok (= 3 (car n)))
    (ok (equal '(30 30) slept))))

(deftest auto-retry-handler-bounded-and-waits-retry-after
  (let* ((n (list 0))
         (slept '())
         (llm-protocol:*retry-policy*
           (llm-protocol:make-retry-policy :max-attempts 4 :max-delay 60))
         (llm-protocol:*retry-sleep-function* (lambda (s) (push s slept))))
    (ok (signals (handler-bind ((llm-protocol:llm-error #'llm-protocol:auto-retry))
                   (llm-protocol:generate (%always-rate-limited n) "q"))
                 'llm-protocol:llm-rate-limited))
    (ok (= 4 (car n)))
    (ok (equal '(30 30 30) slept))))

;;; #38: the router keeps the candidate's restarts.

(defun %incomplete-backend ()
  (llm-protocol:make-mock-llm-backend
   :handler (lambda (backend turns &key &allow-other-keys)
              (declare (ignore backend turns))
              (llm-protocol:signal-incomplete-response
               (llm-protocol:make-llm-response
                :parts (list (llm-protocol:make-llm-text-part :text "half"))
                :finish-reason :incomplete)
               :message "cut"))))

(deftest-parametrize router-keeps-use-partial-response
    ((routed) (nil) (t))
  (let* ((b (%incomplete-backend))
         (target (if routed
                     (llm-protocol:make-llm-router-backend :candidates (list b))
                     b))
         (r (handler-bind ((llm-protocol:llm-incomplete-response
                             #'llm-protocol:invoke-use-partial-response))
              (llm-protocol:stream-generate target "q" :on-part #'identity))))
    (ok (equal "half" (llm-protocol:llm-response-text r)))))

(deftest router-error-keeps-candidate-use-value
  (let* ((b (llm-protocol:make-mock-llm-backend
             :handler (lambda (backend turns &key &allow-other-keys)
                        (declare (ignore backend turns))
                        (error 'llm-protocol:llm-http-error :status 400
                                                            :message "bad"))))
         (router (llm-protocol:make-llm-router-backend :candidates (list b)))
         (supplied (llm-protocol:make-llm-response
                    :parts (list (llm-protocol:make-llm-text-part :text "supplied"))))
         (r (handler-bind ((llm-protocol:llm-http-error
                             (lambda (c)
                               (llm-protocol:invoke-use-value supplied c))))
              (llm-protocol:generate router "q"))))
    (ok (equal "supplied" (llm-protocol:llm-response-text r)))))

;;; #39: cached prompt tokens are priced.

(deftest usage-cost-prices-cache-tokens
  (let ((info (llm-protocol:make-llm-model-info :id "m" :input-price 5
                                                :output-price 25))
        (priced (llm-protocol:make-llm-model-info :id "m" :input-price 5
                                                  :output-price 25
                                                  :cache-read-price 1/2
                                                  :cache-write-price 25/4))
        (cached (llm-protocol:make-llm-usage :cache-read-tokens 1000000
                                             :cache-write-tokens 1000000)))
    (ok (< 9.99d0 (llm-protocol:llm-usage-cost cached info) 10.01d0)
        "unknown cache prices count as input")
    (ok (< 6.74d0 (llm-protocol:llm-usage-cost cached priced) 6.76d0))
    (ok (null (llm-protocol:llm-usage-cost cached
                                           (llm-protocol:make-llm-model-info :id "m"))))))

(deftest budget-counts-cached-prompt-tokens
  (llm-protocol:clear-model-info-cache)
  (let* ((n 0)
         (b (llm-protocol:make-mock-llm-backend
             :models (list (llm-protocol:make-llm-model-info
                            :id "mock" :input-price 5 :output-price 25))
             :handler (lambda (backend turns &key &allow-other-keys)
                        (declare (ignore backend turns))
                        (incf n)
                        (llm-protocol:make-llm-response
                         :model "mock"
                         :parts (list (llm-protocol:make-llm-text-part :text "x"))
                         :usage (llm-protocol:make-llm-usage
                                 :input-tokens 12 :output-tokens 30
                                 :cache-read-tokens 180000
                                 :cache-write-tokens 20000)))))
         (router (llm-protocol:make-llm-router-backend
                  :policy (llm-protocol:make-budget-policy
                           :inner (llm-protocol:make-fallback-chain-policy
                                   :candidates (list b))
                           :budget (llm-protocol:make-llm-budget :max-cost 0.05))
                  :candidates (list b))))
    (ok (signals (loop repeat 50 do (llm-protocol:generate router "q"))
                 'llm-protocol:llm-budget-exceeded))
    (ok (= 1 n) "stopped after the first call")))
