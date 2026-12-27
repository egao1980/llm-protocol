(in-package #:llm-protocol/tests)

;;; 0.16.0: token log probabilities (#47)

(deftest logprobs-settings-and-response
  (let ((settings (llm-protocol:make-llm-settings :top-logprobs 5 :max-tokens 1)))
    (ok (= 5 (llm-protocol:llm-settings-top-logprobs settings)))
    (testing "a copy keeps it"
      (ok (= 5 (llm-protocol:llm-settings-top-logprobs
                (llm-protocol::copy-llm-settings settings :output nil))))))
  (ok (null (llm-protocol:llm-settings-top-logprobs (llm-protocol:make-llm-settings))))
  (let ((logprobs '((("A" . -0.1) ("B" . -2.4)))))
    (ok (equal logprobs (llm-protocol:llm-response-logprobs
                         (llm-protocol:make-llm-response :logprobs logprobs)))))
  (ok (null (llm-protocol:llm-response-logprobs (llm-protocol:make-llm-response)))))

(deftest mock-handler-reports-logprobs
  (let* ((backend (llm-protocol:make-mock-llm-backend
                   :handler (lambda (&rest args)
                              (declare (ignore args))
                              (llm-protocol:make-llm-response
                               :logprobs '((("A" . -0.1)))))))
         (response (llm-protocol:generate backend "q" :settings '(:top-logprobs 1))))
    (ok (llm-protocol:backend-supports-p backend :logprobs))
    (ok (equal '((("A" . -0.1))) (llm-protocol:llm-response-logprobs response)))))
