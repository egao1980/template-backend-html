(in-package #:template-backend-html/tests)

;;; #14: a value safe for :attribute that passes the URL check is written as it is, not
;;; escaped again. The check reads what the browser will read.

(defun check-href (value expected)
  (check-all-emitters '(:template ()
                        (:element "a" ((:attr "href" (:var "u"))) (:text "x")))
                      (dict "u" value)
                      (format nil "<a href=\"~a\">x</a>" expected))
  (check-both "<a href=\"{{ u }}\">x</a>" (dict "u" value)
              (format nil "<a href=\"~a\">x</a>" expected)))

(deftest safe-url-values-are-escaped-once
  (check-href (html:safe-markup "a?x=1&amp;y=2") "a?x=1&amp;y=2")
  (check-href (html:safe-attribute "https://e.com/?x=&#34;1&#34;&amp;y")
              "https://e.com/?x=&#34;1&#34;&amp;y")
  (check-both "<a href=\"{{ u|e }}\">x</a>" (dict "u" "a?x=1&y=\"2\"")
              "<a href=\"a?x=1&amp;y=&#34;2&#34;\">x</a>")
  ;; literal text, a safe value and a plain one
  (check-both "<a href=\"{{ b }}?x=1&amp;y={{ u|e }}&amp;z={{ v }}\">x</a>"
              (dict "b" "/p" "u" "<&" "v" "\"&")
              "<a href=\"/p?x=1&amp;y=&lt;&amp;&amp;z=&quot;&amp;\">x</a>")
  (check-both "<img srcset=\"{{ u|e }}\">" (dict "u" "a?x=1&y 1x, b 2x")
              "<img srcset=\"a?x=1&amp;y 1x, b 2x\">"))

(deftest unsafe-url-values-stay-escaped
  ;; plain strings and text-only markup
  (check-href "a?x=1&amp;y=\"><script>" "a?x=1&amp;amp;y=&quot;>&lt;script>")
  (check-href (html:safe-html "a?\"&amp;<b>") "a?&quot;&amp;amp;&lt;b>")
  ;; a trusted URL is a URL, not markup
  (check-href (html:safe-url "data:x?a&b=\"") "data:x?a&amp;b=&quot;"))

(deftest unsafe-url-values-stay-refused
  (dolist (text '("javascript:alert(1)" "&#106;avascript:alert(1)" "javascript&#58;alert(1)"
                  "javascript&colon;alert(1)" "java&#10;script:alert(1)" " &#1;JaVaScRiPt:alert(1)"
                  "data:text/html,x"))
    (dolist (make (list #'identity #'html:safe-markup #'html:safe-attribute #'html:safe-html))
      (check-href (funcall make text) "#unsafe-url")))
  ;; a scheme put together from parts
  (check-both "<a href=\"{{ a }}{{ b }}\">x</a>"
              (dict "a" (html:safe-attribute "java") "b" "script:alert(1)")
              "<a href=\"#unsafe-url\">x</a>")
  (check-both "<a href=\"{{ a }}{{ b }}\">x</a>"
              (dict "a" (html:safe-attribute "&#10") "b" "6;avascript:alert(1)")
              "<a href=\"#unsafe-url\">x</a>")
  ;; a safe-url beside a value that is only escaped does not make it trusted
  (check-both "<a href=\"{{ a }}{{ b }}\">x</a>"
              (dict "a" (html:safe-attribute "javascript:") "b" (html:safe-url "alert(1)"))
              "<a href=\"#unsafe-url\">x</a>"))

(deftest references-do-not-hide-a-url
  ;; the separators of a list of URLs and of a refresh, written as references
  (check-both "<a ping=\"{{ u }}\">x</a>"
              (dict "u" (html:safe-attribute "/a&#32;javascript:alert(1)"))
              "<a ping=\"/a #unsafe-url\">x</a>")
  (check-both "<img srcset=\"{{ u }}\">"
              (dict "u" (html:safe-attribute "/a 1x&#44; javascript:alert(1) 2x"))
              "<img srcset=\"/a 1x, #unsafe-url 2x\">")
  (check-both "<meta http-equiv=\"refresh\" content=\"{{ u }}\">"
              (dict "u" (html:safe-attribute "0&#59;url&#61;javascript:alert(1)"))
              "<meta http-equiv=\"refresh\" content=\"0;url=#unsafe-url\">"))
