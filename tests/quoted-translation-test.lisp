(in-package #:template-backend-html/tests)

;;; #17: a translation with a raw double quote in an attribute. Its variables
;;; are escaped once, and nothing in it ends the attribute or opens a tag.

(defun quoted-env ()
  (h:make-jinja-html-environment
   :cache nil
   :catalog (stack-i18n:make-memory-catalog
             :locale "de"
             :messages '(("Say %(w)s" "Sag \"%(w)s\"")
                         ("Bold %(w)s" "<b class=\"x\">%(w)s</b> &amp; 'Co'")
                         ("Link %(w)s" "%(w)s?q=\"a\"")
                         ("Script" "javascript:alert(\"x\")")
                         ("Hidden" "java&#115;cript:alert(\"x\")")))))

(defun check-quoted (source value expected)
  "SOURCE with w = VALUE gives EXPECTED through every emitter and mode."
  (dolist (emitter '(:html-markup :xml-markup :html-nodes))
    (check-renders source (dict "w" value) expected :emitter emitter :environment (quoted-env))))

(defun attribute-as-read (value)
  "The title a parser reads from the rendered translation of VALUE."
  (let* ((markup (render "<p title=\"{{ _('Say %(w)s', w=w) }}\">x</p>" (dict "w" value)
                         :environment (quoted-env)))
         (start (length "<p title=\""))
         (end (position #\" markup :start start)))
    (ok (equal (subseq markup end) "\">x</p>") "the attribute ends where the template ends it")
    (html:decode-character-references (subseq markup start end) :attribute t)))

(deftest quoted-translation-escapes-a-variable-once
  (loop for (value escaped) in '(("\"" "&#34;") ("'" "&#39;") ("<" "&lt;") (">" "&gt;") ("&" "&amp;")
                                 ("&amp;" "&amp;amp;")
                                 ("\"><script>" "&#34;&gt;&lt;script&gt;"))
        do (check-quoted "<p title=\"{{ _('Say %(w)s', w=w) }}\">x</p>" value
                         (format nil "<p title=\"Sag &quot;~A&quot;\">x</p>" escaped))
           (check-quoted "<p title=\"a {{ _('Say %(w)s', w=w) }} b\">x</p>" value
                         (format nil "<p title=\"a Sag &quot;~A&quot; b\">x</p>" escaped))
           (ok (equal (attribute-as-read value) (format nil "Sag \"~A\"" value))
               "the reader sees the value as typed")))

(deftest quoted-translation-with-markup
  (testing "the translation's own quotes cannot end the attribute"
    (check-quoted "<p title=\"{{ _('Bold %(w)s', w=w) }}\">x</p>" "<i>"
                  "<p title=\"<b class=&quot;x&quot;>&lt;i&gt;</b> &amp; 'Co'\">x</p>"))
  (testing "a variable marked safe: the whole result is escaped, as before"
    (check-quoted "<p title=\"{{ _('Say %(w)s', w=w) }}\">x</p>" (html:safe-html "<b a=\"1\">")
                  "<p title=\"Sag &quot;&lt;b a=&quot;1&quot;>&quot;\">x</p>")
    (check-quoted "<p title=\"{{ _('Say %(w)s', w=w|safe) }}\">x</p>" "\"><script>"
                  "<p title=\"Sag &quot;&quot;>&lt;script>&quot;\">x</p>")))

(deftest quoted-translation-in-a-url-attribute
  (check-quoted "<a href=\"{{ _('Link %(w)s', w=w) }}\">x</a>" "https://a.b/"
                "<a href=\"https://a.b/?q=&quot;a&quot;\">x</a>")
  (dolist (source '("<a href=\"{{ _('Script') }}\">x</a>"
                    "<a href=\"{{ _('Hidden') }}\">x</a>"
                    "<a href=\"{{ _('Link %(w)s', w=w) }}\">x</a>"))
    (check-quoted source "javascript:alert(1)//" "<a href=\"#unsafe-url\">x</a>")))
