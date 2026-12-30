(defsystem "cl-oembed"
  :description "oEmbed client: turns a link to a video, photo, post or page into its title, author, thumbnail and embed code."
  :version "1.0.0"
  :author "Nodecode <https://nodecode.ai>"
  :license "MIT"
  :homepage "https://nodecode.ai/docs/cl-oembed"
  :source-control (:git "https://github.com/nodecode-ai/cl-oembed.git")
  :bug-tracker "https://github.com/nodecode-ai/cl-oembed/issues"
  :depends-on ("dexador" "com.inuoe.jzon" "plump" "quri" "usocket" "babel")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "http")
               (:file "response")
               (:file "registry")
               (:static-file "providers.json")
               (:file "bundled" :depends-on ("providers.json"))
               (:file "fetch"))
  :in-order-to ((test-op (test-op "cl-oembed/test"))))

(defsystem "cl-oembed/test"
  :depends-on ("cl-oembed" "fiveam" "bordeaux-threads")
  :pathname "test/"
  :components ((:file "test"))
  :perform (test-op (o c) (unless (symbol-call :oembed/test '#:run-tests) (error "Tests failed"))))
