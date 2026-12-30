#|
  This file is a part of openbookstore project.
|#

(asdf:defsystem "openbookstore-test"
  :author "vindarel"
  :license "GPL3"
  :depends-on ("openbookstore"
               "prove"
               "parachute")
  :components ((:module "tests"
                :components
                ((:file "test-utils")
                 (:file "test-bookshops")
                 (:file "test-contacts")
                 (:file "test-authentication"))))
  :description "Test system for OpenBookstore"

  ;; :perform (test-op (op c) (symbol-call :prove-asdf :run-test-system c))
  )
