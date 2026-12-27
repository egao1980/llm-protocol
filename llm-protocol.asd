(defsystem "llm-protocol"
  :version "0.16.0"
  :description "CLOS LLM protocol (turns + typed parts) for cl-stack; not blackboard core"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ()
  :properties (:cl-repo
               (:ci (:with ("llm-protocol/capability"
                            "llm-protocol/schema"
                            "llm-protocol/router"
                            "llm-protocol/telemetry"
                            "llm-protocol/http"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "errors")
               (:file "types")
               (:file "protocol")
               (:file "parts")
               (:file "catalog")
               (:file "mock"))
  :in-order-to ((test-op (test-op "llm-protocol/tests"))))

(defsystem "llm-protocol/capability"
  :version "0.3.0"
  :description "capability-protocol :llm-generation / :llm-embeddings adapters over llm-protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "llm-protocol" "0.5.0") (:version "capability-protocol" "0.3.0"))
  :serial t
  :pathname "src/capability"
  :components ((:file "adapter"))
  :in-order-to ((test-op (test-op "llm-protocol/tests"))))

(defsystem "llm-protocol/schema"
  :version "0.1.1"
  :description "schema-protocol + schema-protocol-json structured output for llm-protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("llm-protocol" "schema-protocol" (:version "schema-protocol-json" "0.7.1")
               (:version "json-protocol" "0.22.0"))
  :serial t
  :pathname "src/schema"
  :components ((:file "adapter"))
  :in-order-to ((test-op (test-op "llm-protocol/tests"))))

(defsystem "llm-protocol/router"
  :version "0.5.2"
  :description "CLOS routing policies (fallback / budget / latency) over llm-protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "llm-protocol" "0.13.0"))
  :pathname "src/router"
  :serial t
  :components ((:file "router"))
  :in-order-to ((test-op (test-op "llm-protocol/tests"))))

(defsystem "llm-protocol/telemetry"
  :version "0.5.0"
  :description "GenAI semconv spans and metrics for llm-protocol generate/respond/embed"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "llm-protocol" "0.15.0")
               (:version "telemetry-protocol" "0.6.0")
               (:version "json-protocol" "0.22.0"))
  :pathname "src/telemetry"
  :serial t
  :components ((:file "content")
               (:file "instrument"))
  :in-order-to ((test-op (test-op "llm-protocol/tests"))))

(defsystem "llm-protocol/http"
  :version "0.1.0"
  :description "Dual-typed transport errors (llm-transport-error + http-protocol type) for HTTP backends"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "llm-protocol" "0.11.0") (:version "http-protocol" "0.4.3"))
  :pathname "src/http"
  :serial t
  :components ((:file "transport"))
  :in-order-to ((test-op (test-op "llm-protocol/tests"))))

(defsystem "llm-protocol/tests"
  :depends-on ("llm-protocol"
               "llm-protocol/capability"
               "llm-protocol/schema"
               "llm-protocol/router"
               "llm-protocol/telemetry"
               "llm-protocol/http"
               (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "protocol-test")
               (:file "catalog-test")
               (:file "capability-test")
               (:file "schema-test")
               (:file "restarts-test")
               (:file "errors-test")
               (:file "tokens-test")
               (:file "router-test")
               (:file "telemetry-test")
               (:file "parts-test")
               (:file "release-080-test")
               (:file "release-090-test")
               (:file "release-0100-test")
               (:file "http-transport-test")
               (:file "release-0121-test")
               (:file "release-0130-test")
               (:file "release-0140-test")
               (:file "logprobs-test")
               (:file "release-0150-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
