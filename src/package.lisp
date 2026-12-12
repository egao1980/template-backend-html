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
   #:jinja-html-syntax #:make-jinja-html-environment
   ;; 0.2.0: Jinja ~ with Markup semantics (the html_concat filter)
   #:html-concat
   ;; 0.2.0: URL attributes (url.lisp)
   #:*url-policy* #:make-url-policy #:+unsafe-url+
   #:unsafe-url #:unsafe-url-url #:unsafe-url-scheme #:unsafe-url-attribute
   #:unsafe-url-element #:unsafe-url-decision
   #:url-scheme #:url-decision #:check-url #:url-attribute-kind
   #:check-url-attribute #:url-filter))

(in-package #:template-backend-html)
