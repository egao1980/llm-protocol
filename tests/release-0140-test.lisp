(in-package #:llm-protocol/tests)

;;; 0.14.0: exports the backends and ai-agent-protocol used as internals
;;; (llm-protocol#41); outside names are not interned (llm-protocol#42).

(deftest as-list-exported
  (testing "JSON array, list, NIL, string, scalar"
    (ok (equal '(1 2) (llm-protocol:as-list #(1 2))))
    (ok (equal '(1 2) (llm-protocol:as-list '(1 2))))
    (ok (null (llm-protocol:as-list nil)))
    (ok (equal '("a") (llm-protocol:as-list "a")))
    (ok (equal '(3) (llm-protocol:as-list 3)))))

(deftest coerce-tool-call-part-exported
  (let* ((fn (let ((h (make-hash-table :test 'equal)))
               (setf (gethash "name" h) "read"
                     (gethash "arguments" h) "{\"p\":1}")
               h))
         (tc (let ((h (make-hash-table :test 'equal)))
               (setf (gethash "id" h) "call_a"
                     (gethash "type" h) "function"
                     (gethash "function" h) fn)
               h))
         (part (llm-protocol:coerce-tool-call-part tc)))
    (ok (llm-protocol:llm-tool-call-part-p part))
    (ok (equal "call_a" (llm-protocol:llm-tool-call-part-id part)))
    (ok (equal "read" (llm-protocol:llm-tool-call-part-name part)))
    (ok (equal "{\"p\":1}" (llm-protocol:llm-tool-call-part-arguments part)))
    (ok (eq part (llm-protocol:coerce-tool-call-part part)))
    (ok (signals (llm-protocol:coerce-tool-call-part 42) 'llm-protocol:llm-error))))

(deftest invoke-outer-retry-exported
  (testing "a backend's RETRY body re-runs through the outer RETRY"
    (let ((calls 0))
      (ok (eq :done
              (handler-bind ((llm-protocol:llm-error
                               (lambda (c) (llm-protocol:invoke-retry c))))
                (llm-protocol:with-llm-restarts
                  (incf calls)
                  (if (< calls 2)
                      (restart-case (error 'llm-protocol:llm-error :message "boom")
                        (retry () (llm-protocol:invoke-outer-retry)))
                      :done)))))
      (ok (= 2 calls))))
  (testing "no outer RETRY: signals instead of returning NIL"
    (ok (signals (llm-protocol:invoke-outer-retry) 'llm-protocol:llm-error))))

(deftest coerce-role-exported
  (ok (eq :assistant (llm-protocol:coerce-role "assistant")))
  (ok (eq :system (llm-protocol:coerce-role :system)))
  (ok (eq :tool (llm-protocol:coerce-role "function")))
  (ok (eq :user (llm-protocol:coerce-role "user")))
  (ok (eq :user (llm-protocol:coerce-role "not-a-role")))
  (ok (eq :user (llm-protocol:coerce-role nil))))

(deftest content-text-exported
  (let ((item (let ((h (make-hash-table :test 'equal)))
                (setf (gethash "type" h) "text" (gethash "text" h) "a")
                h)))
    (ok (equal "" (llm-protocol:content-text nil)))
    (ok (equal "x" (llm-protocol:content-text "x")))
    (ok (equal "a" (llm-protocol:content-text item)))
    (ok (equal "ab" (llm-protocol:content-text (vector item "b"))))
    (ok (equal "ab" (llm-protocol:content-text (list item "b"))))
    (ok (equal "t" (llm-protocol:content-text
                    (llm-protocol:make-llm-text-part :text "t"))))))

;;; #42

(defvar *%fresh-name-counter* 0)

(defun %fresh-outside-name ()
  "A name no keyword in this image has yet."
  (loop for name = (format nil "review_unique_type_~36r_~d"
                           (get-universal-time) (incf *%fresh-name-counter*))
        unless (find-symbol (string-upcase (substitute #\- #\_ name)) :keyword)
          return name))

(deftest outside-names-not-interned
  (let* ((type-name (%fresh-outside-name))
         (role-name (%fresh-outside-name))
         (part (let ((h (make-hash-table :test 'equal)))
                 (setf (gethash "type" h) type-name (gethash "text" h) "hi")
                 h))
         (msg (let ((h (make-hash-table :test 'equal)))
                (setf (gethash "role" h) role-name
                      (gethash "content" h) (vector part))
                h))
         (turn (llm-protocol:coerce-turn msg)))
    (testing "unknown part type and role still coerce"
      (ok (eq :user (llm-protocol:llm-turn-role turn)))
      (ok (equal "hi" (llm-protocol:turn-text turn))))
    (testing "and leave no keyword behind"
      (ok (null (find-symbol (string-upcase (substitute #\- #\_ type-name)) :keyword)))
      (ok (null (find-symbol (string-upcase (substitute #\- #\_ role-name)) :keyword))))
    (testing "known names still map"
      (ok (eq :assistant (llm-protocol:coerce-role "assistant")))
      (ok (eq :tool (llm-protocol:llm-turn-role
                     (llm-protocol:coerce-turn
                      (let ((h (make-hash-table :test 'equal)))
                        (setf (gethash "role" h) "tool" (gethash "content" h) "r")
                        h))))))))
