(defpackage #:template-backend-html/tests
  (:use #:cl #:rove)
  (:local-nicknames (#:h #:template-backend-html)
                    (#:tp #:template-protocol)
                    (#:j #:template-backend-jinja)
                    (#:html #:html-protocol)))

(in-package #:template-backend-html/tests)
