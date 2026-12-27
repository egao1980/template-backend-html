(defsystem "template-backend-html"
  :version "0.7.2"
  :description "HTML for template-protocol (T2): markup emitter (HTML / XML, escaping by position), html-protocol nodes emitter, and the HTML-aware Jinja mode :jinja-html"
  :author "Nikolai Matiushev"
  :license "MIT"
  ;; html-protocol: escape-text / escape-attribute, safe-html, nodes.
  ;; template-protocol: the IR, emitter protocol, registries, conditions.
  ;; template-backend-jinja: the Jinja parser under :jinja-html.
  :depends-on ((:version "html-protocol" "0.6.0")
               (:version "template-protocol" "0.13.0")
               (:version "template-backend-jinja" "0.12.0")
               (:version "policy-protocol" "0.5.0")
               (:version "logic-protocol" "0.8.0")
               (:version "logic-backend-datalog" "0.8.0"))
  :pathname "src"
  :serial t
  :components ((:file "package")
               (:file "url")
               (:file "markup")
               (:file "nodes")
               (:file "lowering")
               (:file "syntax")
               (:file "environment"))
  :in-order-to ((test-op (test-op "template-backend-html/tests"))))

(defsystem "template-backend-html/tests"
  :description "Sealed T2 contract: markup and nodes emitters, :jinja-html lowering and its syntax errors, the brief's example through text, markup and nodes emitters"
  :depends-on ("template-backend-html" (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2")
               (:version "i18n-protocol" "0.2.0"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "registration-test")
               (:file "markup-test")
               (:file "nodes-test")
               (:file "lowering-test")
               (:file "error-test")
               (:file "render-test")
               (:file "example-test")
               (:file "url-test")
               (:file "i18n-test")
               (:file "context-test")
               (:file "safe-url-test")
               (:file "review-test")
               (:file "quoted-translation-test")
               (:module "fixtures" :components ((:static-file "jinja-markup.sexp")
                                                (:static-file "gen-jinja-markup.py")
                                                (:static-file "jinja-i18n.sexp")
                                                (:static-file "gen-jinja-i18n.py")
                                                (:static-file "jinja-attr.sexp")
                                                (:static-file "gen-jinja-attr.py")
                                                (:static-file "jinja-safe-filters.sexp")
                                                (:static-file "gen-jinja-safe-filters.py"))))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
