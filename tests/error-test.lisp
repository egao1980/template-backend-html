(in-package #:template-backend-html/tests)

;;; :jinja-html syntax errors: TEMPLATE-SYNTAX-ERROR at parse (compile) time.
;;; One rule from the brief: an element opened inside a control block closes
;;; inside the same block; the error names the open tag and its line.

(defparameter *unbalanced-in-if*
  (format nil "<div>~%{% if x %}~%  <p>~%{% endif %}~%</p>~%</div>"))

(deftest unbalanced-element-in-control-block
  (let ((c (syntax-error-of *unbalanced-in-if*)))
    (ok c "template-syntax-error")
    (ok (and c (eql 3 (tp:template-error-line c))) "the line of the open <p>")
    (ok (and c (eql 3 (tp:template-error-column c))) "the column of its <")
    (ok (and c (search "<p>" (princ-to-string c))) "the message names the tag")))

(deftest unbalanced-element-in-loop
  (let ((c (syntax-error-of (format nil "<ul>~%{% for x in xs %}~%<li>{{ x }}~%{% endfor %}</ul>"))))
    (ok c)
    (ok (and c (eql 3 (tp:template-error-line c))))
    (ok (and c (search "<li>" (princ-to-string c))))))

(deftest unclosed-and-mismatched
  (let ((c (syntax-error-of (format nil "<div>~%<p>~%</div>"))))
    (ok c "</div> while <p> is open")
    (ok (and c (eql 2 (tp:template-error-line c))))
    (ok (and c (search "<p>" (princ-to-string c)))))
  (let ((c (syntax-error-of (format nil "~%~%<section>text"))))
    (ok c "unclosed at the end")
    (ok (and c (eql 3 (tp:template-error-line c))))
    (ok (and c (search "<section>" (princ-to-string c))))))

(deftest syntax-errors
  (dolist (source '("<p>{% if x %}</p>{% endif %}"           ; closes an element opened outside
                    "</p>"                                  ; no open element
                    "<br></br>"                             ; end tag of a void element
                    "<ul><li>a<li>b</ul>"                   ; optional end tags are not inferred
                    "<p {{ x }}>t</p>"                      ; a value outside an attribute value
                    "<a href={{ x }}></a>"                  ; a value in an unquoted attribute
                    "<a class=\"{% if x %}on{% endif %}\"></a>" ; a block tag inside an attribute value
                    "<a {% for k in ks %}data-k{% endfor %}></a>" ; only if blocks hold attributes
                    "<script>var x = {{ x }};</script>"      ; values in script content
                    "<style>p { color: {{ c }} }</style>"   ; values in style content
                    "<!-- {{ x }} -->"                      ; values in a comment
                    "<a title=\"&bogus;\"></a>"              ; an unknown named reference
                    "<a title=\"&#0;\"></a>"                 ; a null character reference
                    "<a title=\"&amp x\"></a>"               ; a legacy name without its semicolon
                    "<p"                                    ; unterminated tag
                    "<p class=\"x></p>"                     ; unterminated attribute value
                    "{% macro m() %}<li>{% endmacro %}"     ; unbalanced macro body
                    "{% set c %}<b>{% endset %}</b>"))      ; unbalanced capture     ; unbalanced capture
    (ok (syntax-error-of source) source)))

(deftest syntax-error-details
  (let ((c (handler-case (progn (tp:parse-template (tp:find-syntax :jinja-html) "<p>" :name "page.html") nil)
             (tp:template-syntax-error (c) c))))
    (ok c)
    (ok (and c (equal "page.html" (tp:template-error-name c))))
    (ok (and c (eql 1 (tp:template-error-line c))))
    (ok (and c (eql 1 (tp:template-error-column c)))))
  ;; Jinja's own errors stay Jinja's
  (ok (syntax-error-of "<p>{% if x %}</p>")))

(deftest syntax-error-at-compile-time
  (ok (signals (tp:compile-template *unbalanced-in-if* :env (env)) 'tp:template-syntax-error))
  (ok (signals (tp:compile-template *unbalanced-in-if* :env (env) :emitter :html-nodes)
               'tp:template-syntax-error)))

;;; #2 (0.3.0): Jinja merges literal text across comments, raw blocks and
;;; whitespace control into one :text op; positions come from the source
;;; segments (template-backend-jinja TEXT-SEGMENTS), not from the op's start.

(defun error-position (source)
  (let ((c (syntax-error-of source)))
    (and c (list (tp:template-error-line c) (tp:template-error-column c)))))

(deftest positions-after-merged-text
  ;; a comment: "<div>" and "\n<p>…" become one :text
  (ok (equal '(3 1) (error-position (format nil "<div>{# one~%two #}~%<p>~%</div>")))
      "after a comment")
  ;; whitespace control trims the text around the comment
  (ok (equal '(5 3) (error-position (format nil "<div>~%~%   {#- c -#}~%~%  <p>~%</div>")))
      "after whitespace control")
  ;; a raw block: its content joins the text around it
  (ok (equal '(1 28) (error-position "<div>{% raw %}x{% endraw %}<p></div>"))
      "after a raw block")
  (ok (equal '(1 15) (error-position "<div>{% raw %}<p>{% endraw %}</div>"))
      "inside a raw block")
  ;; element positions too
  (let* ((div (third (ir (format nil "<div>{# c #}~%  <p></p></div>"))))
         (p (find :element (cdddr div) :key (lambda (x) (and (consp x) (car x))))))
    (ok (equal '(:at 2 3) (and p (car (last p)))) "the <p> after a comment")))
