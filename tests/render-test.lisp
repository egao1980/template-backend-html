(in-package #:template-backend-html/tests)

;;; :jinja-html rendered through the markup and nodes emitters in a
;;; MAKE-JINJA-HTML-ENVIRONMENT: escaping by position, Python value rules,
;;; safe-html, the HTML filters.

(defun check-both (source data expected)
  "SOURCE renders to EXPECTED through the markup and the nodes emitter."
  (check-renders source data expected :emitter :html-markup)
  (check-renders source data expected :emitter :html-nodes))

(deftest render-escapes-by-position
  (check-both "<a href=\"/u/{{ u }}\" title=\"{{ u }}\">{{ u }}</a>"
              (dict "u" (hostile))
              "<a href=\"/u/&lt;&quot;&amp;'>\" title=\"&lt;&quot;&amp;'>\">&lt;\"&amp;'&gt;</a>"))

(deftest render-python-operators
  ;; 0.7.0: :jinja-html is Jinja, so Python's operator rules hold
  ;; (template-backend-jinja 0.12.0, template-protocol 0.13.0)
  (check-both "<p title=\"{{ true + 1 }}\">{{ 1 == true }} {{ '%d items' % n }} {{ '<%s>' % s }}</p>"
              (dict "n" 3 "s" "&")
              "<p title=\"2\">True 3 items &lt;&amp;&gt;</p>"))

(deftest render-literal-markup-unchanged
  (check-both "<p title=\"a &amp; b\">x &amp; y</p>"
              (dict)
              "<p title=\"a &amp; b\">x &amp; y</p>"))

(deftest render-python-values
  (check-both "<p>{{ none }} {{ true }} {{ 1.5 }} {{ [1, 'a'] }} {{ missing }}.</p>"
              (dict)
              "<p>None True 1.5 [1, 'a'] .</p>")
  (check-both "<p data-v=\"{{ false }}\"></p>" (dict) "<p data-v=\"False\"></p>"))

(deftest render-safe-html-data
  (check-both "<div>{{ s }}</div><p title=\"{{ s }}\"></p>"
              (dict "s" (html:safe-html "<em>x</em>"))
              "<div><em>x</em></div><p title=\"&lt;em>x&lt;/em>\"></p>"))

(deftest render-html-filters
  (check-both "<p>{{ '<b>'|safe }}|{{ x|e }}|{{ x|e|e }}|{{ x|escape }}|{{ x|safe|e }}</p>"
              (dict "x" "<i>")
              "<p><b>|&lt;i&gt;|&lt;i&gt;|&lt;i&gt;|<i></p>")
  (check-both "<p data-x=\"{{ d|tojson }}\">{{ d|tojson }}</p>"
              (dict "d" (dict "a" "<"))
              "<p data-x=\"{&quot;a&quot;: &quot;\\u003c&quot;}\">{\"a\": \"\\u003c\"}</p>"))

(deftest render-macros-and-captures
  (check-both "{% macro item(t) %}<li>{{ t }}</li>{% endmacro %}<ul>{{ item(x) }}{{ item('y') }}</ul>"
              (dict "x" "<")
              "<ul><li>&lt;</li><li>y</li></ul>")
  (check-both "{% set c %}<b>{{ x }}</b>{% endset %}<p>{{ c }}{{ c }}</p>"
              (dict "x" "<")
              "<p><b>&lt;</b><b>&lt;</b></p>"))

(deftest render-conditional-attribute
  (let ((source "<input type=\"checkbox\"{% if on %} checked{% endif %}>"))
    (check-both source (dict "on" t) "<input type=\"checkbox\" checked=\"\">")
    (check-both source (dict "on" nil) "<input type=\"checkbox\">")))

(deftest render-page
  (check-both (format nil "<!DOCTYPE html>~%<html><head><title>{{ title }}</title></head>~%<body><ul>{% for p in people %}<li id=\"p-{{ loop.index }}\">{{ p.name }}</li>{% endfor %}</ul></body></html>")
              (dict "title" "A & B" "people" (vector (dict "name" "<x>") (dict "name" "y")))
              (format nil "<!DOCTYPE html>~%<html><head><title>A &amp; B</title></head>~%<body><ul><li id=\"p-1\">&lt;x&gt;</li><li id=\"p-2\">y</li></ul></body></html>")))
