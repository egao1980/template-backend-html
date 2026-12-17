(in-package #:template-backend-html/tests)

;;; Loading the system registers one syntax and three emitters.

(deftest syntax-registered
  (let ((s (tp:find-syntax :jinja-html)))
    (ok (typep s 'h:jinja-html-syntax))
    (ok (typep s 'j:jinja-syntax) "a Jinja syntax: the Jinja parser does the Jinja part")
    (ok (eq :jinja-html (j:jinja-syntax-keyword s))))
  ;; 0.6.0 (#21): no file extension: .html stays the environment's syntax.
  (ok (null (tp:find-syntax-by-extension "html")))
  (ok (null (tp:find-syntax-by-extension ".htm")))
  (ok (eq :jinja-html (getf (header "<p></p>") :syntax))))

(deftest emitters-registered
  (ok (eq (find-class 'h:markup-emitter) (tp:find-emitter :html-markup)))
  (ok (eq (find-class 'h:xml-markup-emitter) (tp:find-emitter :xml-markup)))
  (ok (eq (find-class 'h:html-node-emitter) (tp:find-emitter :html-nodes)))
  (ok (subtypep 'h:markup-emitter 'tp:emitter))
  (ok (subtypep 'h:xml-markup-emitter 'h:markup-emitter))
  (ok (subtypep 'h:html-node-emitter 'tp:builder-emitter)))

(deftest environment
  (let ((e (env)))
    (ok (typep e 'tp:template-environment))
    (ok (eq :untrusted (tp:environment-profile e)))
    (ok (eq :shallow (tp:environment-undefined e)) "Jinja's default Undefined")
    (ok (eq :jinja-html (tp:environment-syntax e)))
    (ok (eq :html-markup (tp:environment-emitter e)))))
