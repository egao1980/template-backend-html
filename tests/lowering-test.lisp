(in-package #:template-backend-html/tests)

;;; :jinja-html lowering (brief: "Front ends decide structure", section
;;; "template-backend-html (T2)"): Jinja source to structural IR. Tables
;;; compare the body with every (:at …) removed.

(deftest lowering-elements-and-values
  (check-table
   `(("<ul>{% for x in xs %}<li>{{x}}</li>{% endfor %}</ul>"
      ((:element "ul" ()
         (:for ("x" (:var "xs"))
               ((:element "li" () (:value (:var "x") :as :text)))))))
     ("Hello" ((:text "Hello")))
     ("" ())
     ("a &amp; b" ((:text "a &amp; b")))
     ("<p>a < b</p>" ((:element "p" () (:text "a < b"))))
     ("<p>{{ 'lit' }}</p>" ((:element "p" () (:value "lit" :as :text))))
     ("<p>{{ x|upper }}</p>"
      ((:element "p" () (:value (:filter "upper" (:var "x")) :as :text))))
     ("{% if a %}<p>x</p>{% else %}<div></div>{% endif %}"
      ((:if (:var "a") ((:element "p" () (:text "x"))) ((:element "div" ())))))
     ("{% set c %}<b>{{ x }}</b>{% endset %}{{ c }}"
      ((:set "c" (:capture (:element "b" () (:value (:var "x") :as :text))))
       (:value (:var "c") :as :text))))))

(deftest lowering-whitespace-text
  (check-table
   `((,(format nil "<ul>~%{% for x in xs %}  <li>{{ x }}</li>~%{% endfor %}</ul>")
      ((:element "ul" ()
         (:text ,(format nil "~%"))
         (:for ("x" (:var "xs"))
               ((:text "  ")
                (:element "li" () (:value (:var "x") :as :text))
                (:text ,(format nil "~%"))))))))))

(deftest lowering-attributes
  (check-table
   `(("<p class=\"a b\" id='x' hidden data-n=3>t</p>"
      ((:element "p" ((:attr "class" "a b") (:attr "id" "x") (:attr "hidden" "")
                       (:attr "data-n" "3"))
         (:text "t"))))
     ("<a href=\"/u/{{ id }}?x=1\" title=\"{{ t }}\">{{ t }}</a>"
      ((:element "a" ((:attr "href" ((:text "/u/") (:value (:var "id") :as :attr)
                                     (:text "?x=1")))
                       (:attr "title" ((:value (:var "t") :as :attr))))
         (:value (:var "t") :as :text))))
     ("<a title='{{ t }}'></a>"
      ((:element "a" ((:attr "title" ((:value (:var "t") :as :attr)))))))
     ;; literal attribute text: character references decoded (the emitter
     ;; escapes attribute values again)
     ("<a title=\"a &amp; b &lt;&#65;&#x42;&quot;&apos;&gt;&nbsp;\"></a>"
      ((:element "a" ((:attr "title" ,(concatenate 'string "a & b <AB\"'>"
                                                     (string (code-char 160))))))))
     ("<a title=\"x&amp;{{ t }}\"></a>"
      ((:element "a" ((:attr "title" ((:text "x&") (:value (:var "t") :as :attr)))))))
     ;; 0.2.1: html-protocol's decoder, the full WHATWG table; a legacy name
     ;; before = stays (attribute rules)
     ("<a title=\"&copy; &notin; ?a=1&copy=2 &#x1D538;\"></a>"
      ((:element "a" ((:attr "title" "© ∉ ?a=1&copy=2 𝔸"))))))))

(deftest lowering-names
  (check-table
   `(("<DIV CLASS=\"c\"></div>" ((:element "div" ((:attr "class" "c")))))
     ("<svg viewbox=\"0 0 1 1\"><linearGradient></LINEARGRADIENT></svg>"
      ((:element "svg" ((:attr "viewBox" "0 0 1 1"))
         (:element "linearGradient" ())))))))

(deftest lowering-void-and-self-closing
  ;; Void elements take no end tag; "/>" closes any element at once.
  (check-table
   `(("<p>a<br>b<img src=\"x\"/><br/></p>"
      ((:element "p" () (:text "a") (:element "br" ()) (:text "b")
         (:element "img" ((:attr "src" "x"))) (:element "br" ()))))
     ("<svg><path d=\"M0\"/><g /></svg>"
      ((:element "svg" () (:element "path" ((:attr "d" "M0"))) (:element "g" ())))))))

(deftest lowering-conditional-attributes
  (check-table
   `(("<input type=\"checkbox\"{% if on %} checked{% endif %}>"
      ((:element "input" ((:attr "type" "checkbox")
                           (:if (:var "on") ((:attr "checked" "")))))))
     ("<a{% if x %} class=\"on\"{% else %} class=\"off\" title=\"{{ t }}\"{% endif %}></a>"
      ((:element "a" ((:if (:var "x")
                           ((:attr "class" "on"))
                           ((:attr "class" "off")
                            (:attr "title" ((:value (:var "t") :as :attr))))))))))))

(deftest lowering-opaque-content
  ;; Comments, doctype and the content of <script> / <style> are text.
  (check-table
   `(("<!DOCTYPE html><!-- c <p> --><p></p>"
      ((:text "<!DOCTYPE html><!-- c <p> -->") (:element "p" ())))
     ("<script>if (a < b && c) {}</script>"
      ((:element "script" () (:text "if (a < b && c) {}"))))
     ("<style>p > b { color: red }</style>"
      ((:element "style" () (:text "p > b { color: red }")))))))

(deftest lowering-macros
  (let ((source "{% macro item(t) %}<li>{{ t }}</li>{% endmacro %}<ul>{{ item(x) }}</ul>"))
    (ok (equal '(("item" ("t") (:element "li" () (:value (:var "t") :as :text))))
               (strip-at (getf (header source) :macros))))
    (ok (equal '((:element "ul" () (:call "item" ((:var "x")))))
               (body source)))))

(deftest lowering-positions
  ;; An :element carries the position of its "<".
  (let* ((ul (third (ir (format nil "<ul>~%  <li></li></ul>"))))
         (li (find :element (cdddr ul) :key (lambda (x) (and (consp x) (car x))))))
    (ok (eq :element (car ul)))
    (ok (equal '(:at 1 1) (car (last ul))))
    (ok (equal '(:at 2 3) (and li (car (last li)))))))

(deftest lowering-validates-untrusted
  (let ((e (env)))
    (dolist (source '("<ul>{% for x in xs %}<li class=\"i\">{{x}}</li>{% endfor %}</ul>"
                      "<input type=\"checkbox\"{% if on %} checked{% endif %}>"
                      "<a href=\"/u/{{ id }}\">{{ t|safe }}</a>"))
      (ok (handler-case (progn (tp:validate-template (ir source) :profile :untrusted :environment e) t)
            (error () nil))
          source))))
