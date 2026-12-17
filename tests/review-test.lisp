(in-package #:template-backend-html/tests)

;;; 0.6.0: the 2026-12-17 review (cl-stack#892) and its follow-up.
;;; #18 a value right after "<" or "</"; #19 values in event handler,
;;; style and srcdoc attributes, and the URL of a meta refresh; #20 Jinja
;;; filters on safe values (fixtures/jinja-safe-filters.sexp, Jinja 3.1.6);
;;; #21 loading this system leaves a Jinja environment's .html templates
;;; alone.

;;; ---- #18 ----

(deftest value-in-tag-name-position
  (dolist (row '(("<{{ x }}>k" 1 1)
                 ("</{{ x }}>" 1 1)
                 ("<p>a</p><{{ x }}" 1 9)
                 ("a <{% if x %}b{% endif %}>" 1 3)
                 ("<p>
</{{ x }}</p>" 2 1)))
    (destructuring-bind (source line column) row
      (let ((c (syntax-error-of source)))
        (ok c source)
        (ok (and c (eql line (tp:template-error-line c))
                 (eql column (tp:template-error-column c)))
            (format nil "~S: the position of <" source)))))
  (check-renders "a < {{ x }}" (dict "x" "b") "a < b"))

;;; ---- #19 ----

(deftest value-in-script-attribute
  (dolist (source '("<a onclick=\"f({{ x }})\">t</a>"
                    "<a ONMOUSEOVER='{{ x }}'>t</a>"
                    "<div style=\"color:{{ x }}\">t</div>"
                    "<iframe srcdoc=\"{{ x }}\"></iframe>"
                    "{% macro m() %}x{% endmacro %}<a onclick=\"{{ m() }}\">t</a>"))
    (let ((c (syntax-error-of source)))
      (ok c source)
      (ok (and c (search "data- attribute" (princ-to-string c))) "says where data goes")))
  (check-renders "<a onclick=\"f()\" style=\"color:red\">{{ x }}</a>" (dict "x" "t")
                 "<a onclick=\"f()\" style=\"color:red\">t</a>"))

(deftest script-attribute-refused-by-emitters
  (dolist (attr '((:attr "onclick" (:var "x"))
                  (:attr "style" ((:text "color:") (:value (:var "x") :as :attr)))
                  (:attr "srcdoc" (:var "x"))
                  (:attr :onload (:var "x"))))
    (dolist (emitter '(:html-markup :html-nodes :xml-markup))
      (dolist (mode *modes*)
        (ok (handler-case (progn (render `(:template () (:element "a" (,attr) (:text "t")))
                                         (dict "x" "1);alert(1") :emitter emitter :mode mode)
                                 nil)
              (tp:template-render-error () t))
            (format nil "~S ~S ~S" attr emitter mode))))))

(deftest meta-refresh-url-checked
  (check-both-emitters "<meta http-equiv=\"refresh\" content=\"0;url={{ x }}\">"
                       (dict "x" "javascript:alert(1)")
                       "<meta http-equiv=\"refresh\" content=\"0;url=#unsafe-url\">")
  (check-both-emitters "<meta http-equiv=\"refresh\" content=\"{{ x }}\">"
                       (dict "x" "0; URL='javascript:alert(1)'")
                       "<meta http-equiv=\"refresh\" content=\"0; URL='#unsafe-url'\">")
  (check-both-emitters "<meta http-equiv=\"refresh\" content=\"5;url={{ x }}\">"
                       (dict "x" "/next?a=1")
                       "<meta http-equiv=\"refresh\" content=\"5;url=/next?a=1\">")
  (check-both-emitters "<meta name=\"description\" content=\"{{ x }}\">"
                       (dict "x" "Notes: javascript: tips")
                       "<meta name=\"description\" content=\"Notes: javascript: tips\">"))

;;; ---- #20 ----

(defun jinja-safe-filter-rows ()
  (with-open-file (in (asdf:system-relative-pathname "template-backend-html/tests"
                                                     "tests/fixtures/jinja-safe-filters.sexp"))
    (with-standard-io-syntax
      (let ((*read-eval* nil))
        (read in)))))

(deftest safe-value-filters-match-jinja
  (let ((rows (jinja-safe-filter-rows))
        (agree 0)
        (total 0))
    (ok (= 46 (length rows)) "the frozen corpus")
    (dolist (row rows)
      (destructuring-bind (source expected) row
        (dolist (emitter '(:html-markup :html-nodes))
          (dolist (mode *modes*)
            (let ((got (handler-case (render source (dict "x" "<b>hi</b> " "y" "<i>" "n" 3)
                                             :mode mode :emitter emitter)
                         (tp:template-render-error () :error)
                         (error (c) (list :other-error (type-of c) (princ-to-string c))))))
              (incf total)
              (when (equal got expected) (incf agree))
              (ok (equal got expected)
                  (format nil "~S ~S ~S~%  expected ~S~%  got      ~S"
                          emitter mode source expected got)))))))
    (ok (= agree total) (format nil "~D of ~D agree with Jinja" agree total))))

(deftest safe-value-string-in-jinja
  (ok (equal "<b>" (j:jinja-string (html:safe-html "<b>"))))
  (ok (equal "a&amp;b" (j:jinja-string (html:safe-attribute "a&amp;b"))))
  (ok (equal "/u" (j:jinja-string (html:safe-url "/u")))))

;;; ---- #21 ----

(deftest jinja-environment-keeps-its-html-templates
  (ok (null (tp:find-syntax-by-extension "html")) "no extension claimed")
  (let* ((loader (tp:make-string-loader '(("base.html" . "<p>{{ x }}</p>{% if x %}<b>{% endif %}"))))
         (plain (j:make-jinja-environment :loader loader))
         (markup (h:make-jinja-html-environment :loader (tp:make-string-loader
                                                         '(("page.html" . "<p>{{ x }}</p>"))))))
    (ok (equal "<p><i></p><b>"
               (tp:render-template (tp:get-template "base.html" :env plain) (dict "x" "<i>")))
        "Jinja text: no HTML structure, no escaping")
    (ok (equal "<p>&lt;i&gt;</p>"
               (tp:render-template (tp:get-template "page.html" :env markup) (dict "x" "<i>")))
        "the HTML environment's own syntax")))
