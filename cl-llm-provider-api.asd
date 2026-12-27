
(asdf/parse-defsystem:defsystem #:cl-llm-provider-api
  :description
  "Portable protocols and value types for language-model providers."
  :author
  "Lambda Symbolics OÜ"
  :license
  "COLL-Attribution"
  :version
  "0.2.0"
  :serial
  t
  :depends-on
  (#:babel #:bordeaux-threads #:ironclad)
  :components
  ((:module "src" :serial t :components
    ((:file "package") (:file "provider") (:file "engine")
     (:file "inference-budget") (:file "cost") (:file "inference-view")
      (:file "inference-object") (:file "context-byte-accounting"))))
  :in-order-to
  ((asdf/lisp-action:test-op
    (asdf/lisp-action:test-op #:cl-llm-provider-api/tests))))

(asdf/parse-defsystem:defsystem #:cl-llm-provider-api/tests
  :description
  "Tests for cl-llm-provider-api."
  :depends-on
  (#:cl-llm-provider-api/dexador #:cl-llm-provider-api/context
   #:cl-llm-provider-api/contracts #:cl-llm-provider-api/registry
   #:trivial-gray-streams)
  :serial
  t
  :components
  ((:module "tests" :serial t :components
     ((:file "package") (:file "tests") (:file "request") (:file "request-analysis") (:file "wire") (:file "context-tests")
      (:file "context-byte-accounting-tests")
      (:file "contract-tests") (:file "tool-helpers") (:file "chat") (:file "anthropic")
      (:file "kimi-code-tests")
      (:file "ollama-tests")
      (:file "registry-tests") (:file "retry-tests")
      (:file "tool-search-tests") (:file "copilot-tests") (:file "gemini-tests")
      (:file "gemini-code-assist-setup-tests")
      (:file "metadata-tests") (:file "dexador-tests") (:file "vertex-tests"))))
  :perform
  (asdf/lisp-action:test-op (operation component)
   (declare (ignore operation component))
   (uiop/package:symbol-call '#:cl-llm-provider-api/tests '#:run-tests)))

(asdf/parse-defsystem:defsystem #:cl-llm-provider-api/wire
  :description
  "Concrete Responses, Chat Completions, and Messages protocols."
  :depends-on
  (#:cl-llm-provider-api #:argo #:yason #:clinker-transcript #:cl-rfc8628)
  :serial
  t
  :components
  ((:module "src" :serial t :components
    ((:file "wire-json") (:file "request-analysis") (:file "model-lists") (:file "wire-conditions") (:file "wire-transport")
     (:file "wire-items") (:file "usage") (:file "response-metadata")
     (:file "wire-client") (:file "responses") (:file "tool-search")
     (:file "tool-helpers") (:file "tool-arguments") (:file "chat-policy") (:file "chat-completions")
     (:file "openai-compatible-responses") (:file "request") (:file "anthropic") (:file "kimi-code") (:file "gemini") (:file "copilot")
     (:file "gemini-code-assist-setup")
     (:file "google-cloud-auth") (:file "vertex")
      (:file "ollama") (:file "ollama-models") (:file "ollama-chat")))))

(asdf/parse-defsystem:defsystem #:cl-llm-provider-api/registry
  :description
  "Layered provider registrations with discovered and cached model metadata."
  :depends-on
  (#:cl-llm-provider-api)
  :components
  ((:file "src/registry")))

(asdf/parse-defsystem:defsystem #:cl-llm-provider-api/dexador
  :description
  "Optional Dexador condition normalization for provider transports."
  :depends-on
  (#:cl-llm-provider-api/wire #:dexador #:cl+ssl #:usocket)
  :components
  ((:file "src/dexador")))

(asdf/parse-defsystem:defsystem #:cl-llm-provider-api/context
  :description
  "Request-local context assembly."
  :depends-on
  (#:cl-llm-provider-api)
  :components
  ((:file "src/context")))

(asdf/parse-defsystem:defsystem #:cl-llm-provider-api/contracts
  :description
  "Structured output contracts and exact JSON values."
  :depends-on
  (#:cl-llm-provider-api #:argo #:yason)
  :components
  ((:file "src/contracts")))
