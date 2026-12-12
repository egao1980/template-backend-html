(defpackage #:template-backend-html
  (:use #:cl)
  (:nicknames #:stack-template-html)
  (:local-nicknames (#:tp #:template-protocol)
                    (#:j #:template-backend-jinja)
                    (#:html #:html-protocol))
  (:export
   ;; emitters
   #:markup-emitter #:xml-markup-emitter #:html-node-emitter
   ;; the HTML-aware Jinja mode
   #:jinja-html-syntax #:make-jinja-html-environment))

(in-package #:template-backend-html)
