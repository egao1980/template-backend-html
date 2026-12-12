(defpackage #:template-backend-html
  (:use #:cl)
  (:nicknames #:stack-template-html)
  (:export
   ;; emitters
   #:markup-emitter #:xml-markup-emitter #:html-node-emitter
   ;; the HTML-aware Jinja mode
   #:jinja-html-syntax #:make-jinja-html-environment))

(in-package #:template-backend-html)
