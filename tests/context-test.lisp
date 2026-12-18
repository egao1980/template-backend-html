(in-package #:template-backend-html/tests)

;;; 0.5.0 (#13): safe values by context (brief: template.md "Safe values by
;;; context (0.5.0)"; html-protocol 0.6.0). The emitters write a value as is
;;; only where HTML:SAFE-IN-CONTEXT-P says it is safe (:text for :text and
;;; :raw, :attribute for :attr and attribute value parts); otherwise its
;;; string is escaped as before. Producers that escape quotes (escape / e,
;;; i18n, + and ~ through markup-concat) give safe-markup; |safe, |tojson,
;;; captures and hand-built safe-html stay text-only. Reference: Jinja 3.1.6,
;;; autoescape, frozen in fixtures/jinja-attr.sexp (generator next to it).

(defun context-data ()
  "M: escaped markup (text and attribute). H: hand-built markup (text only).
T: a safe-attribute. X, Q: plain strings with quotes."
  (dict "m" (html:safe-markup "<em>x&#34;</em>")
        "h" (html:safe-html "<em>x</em>")
        "t" (html:safe-attribute "a<b")
        "x" "a\"b'<&"
        "q" "\""))

(defun check-all-emitters (source data expected)
  "SOURCE renders to EXPECTED through the HTML and XML markup emitters and
the nodes emitter (serialized)."
  (check-renders source data expected :emitter :html-markup)
  (check-renders source data expected :emitter :xml-markup)
  (check-renders source data expected :emitter :html-nodes))

;;; Decision 1: the emitters decide through safe-in-context-p.

(deftest context-attribute-expression
  ;; (:attr NAME EXPR): a value safe for :attribute as is, any other value's
  ;; string escaped (escape-attribute)
  (check-all-emitters
   '(:template ()
     (:element "p" ((:attr "a" (:var "m")) (:attr "b" (:var "h")) (:attr "c" (:var "t"))
                    (:attr "d" (:var "x")))
      (:text "-")))
   (context-data)
   "<p a=\"<em>x&#34;</em>\" b=\"&lt;em>x&lt;/em>\" c=\"a<b\" d=\"a&quot;b'&lt;&amp;\">-</p>"))

(deftest context-text-positions
  ;; :text and :raw: as is when safe for :text (safe-markup, safe-html); a
  ;; safe-attribute is not safe for :text: its string escaped
  (check-all-emitters
   '(:template ()
     (:element "p" ()
      (:value (:var "m")) (:text "|") (:value (:var "m") :as :raw) (:text "|")
      (:value (:var "h")) (:text "|") (:value (:var "t")) (:text "|")
      (:value (:var "t") :as :raw)))
   (context-data)
   "<p><em>x&#34;</em>|<em>x&#34;</em>|<em>x</em>|a&lt;b|a&lt;b</p>"))

(deftest context-attr-value-in-content
  ;; (:value E :as :attr): as is when safe for :attribute
  (check-all-emitters
   '(:template ()
     (:element "p" () (:value (:var "m") :as :attr) (:text "|") (:value (:var "t") :as :attr)))
   (context-data)
   "<p><em>x&#34;</em>|a<b</p>")
  ;; other values: their string through escape-attribute (markup emitters)
  (dolist (emitter '(:html-markup :xml-markup))
    (check-renders
     '(:template ()
       (:element "p" () (:value (:var "h") :as :attr) (:text "|") (:value (:var "x") :as :attr)))
     (context-data)
     "<p>&lt;em>x&lt;/em>|a&quot;b'&lt;&amp;</p>"
     :emitter emitter)))

;;; Decision 2: dynamic attributes (emitter-attribute-value parts).

(deftest context-attribute-parts
  ;; literal text escaped, attribute-safe value parts as is, other value
  ;; parts escaped; the nodes emitter serializes to the same markup
  (check-all-emitters
   '(:template ()
     (:element "p" ((:attr "title" ((:text "a&\"") (:value (:var "m") :as :attr) (:text "|")
                                    (:value (:var "x") :as :attr) (:text "|")
                                    (:value (:var "t") :as :attr) (:value (:var "h") :as :attr))))
      (:text "-")))
   (context-data)
   "<p title=\"a&amp;&quot;<em>x&#34;</em>|a&quot;b'&lt;&amp;|a<b&lt;em>x&lt;/em>\">-</p>")
  ;; no safe part: as before
  (check-all-emitters
   '(:template ()
     (:element "p" ((:attr "title" ((:text "<") (:value (:var "x") :as :attr))))
      (:text "-")))
   (context-data)
   "<p title=\"&lt;a&quot;b'&lt;&amp;\">-</p>"))

(deftest context-jinja-html-attributes
  (check-both "<p title=\"{{ m }}\" a=\"[{{ m }}|{{ x }}]\" b=\"{{ t }}{{ h }}\">{{ m }}</p>"
              (context-data)
              "<p title=\"<em>x&#34;</em>\" a=\"[<em>x&#34;</em>|a&quot;b'&lt;&amp;]\" b=\"a<b&lt;em>x&lt;/em>\"><em>x&#34;</em></p>"))

(deftest context-url-check-first
  ;; the URL check runs before the context decision: only safe-url skips it
  (check-both "<a href=\"{{ u }}\">x</a>" (dict "u" (html:safe-markup "javascript:alert(1)"))
              "<a href=\"#unsafe-url\">x</a>")
  (check-both "<a href=\"{{ u|e }}\">x</a>" (dict "u" "javascript:alert(1)")
              "<a href=\"#unsafe-url\">x</a>")
  (check-both "<a href=\"{{ u }}\">x</a>" (dict "u" (html:safe-attribute "javascript:alert(1)"))
              "<a href=\"#unsafe-url\">x</a>")
  (check-renders '(:template () (:element "a" ((:attr "href" (:var "u"))) (:text "x")))
                 (dict "u" (html:safe-markup "javascript:alert(1)"))
                 "<a href=\"#unsafe-url\">x</a>"))

;;; Decision 3: producers that escape quotes tag more.

(deftest context-escape-filters
  (let ((env (env)))
    (dolist (name '("escape" "e"))
      (let ((r (funcall (tp:find-template-filter name env) "a\"b'<&>")))
        (ok (html:safe-markup-p r) (format nil "~A: safe-markup, got ~S" name r))
        (ok (and (html:safe-html-p r)
                 (equal "a&#34;b&#39;&lt;&amp;&gt;" (html:safe-html-string r)))
            (format nil "~A: markupsafe's escape, got ~S" name r))))
    (let ((h (html:safe-html "<b>")))
      (ok (eq h (funcall (tp:find-template-filter "e" env) h))
          "a text-only value comes back as is (never upgraded)"))
    (dolist (name '("safe" "tojson"))
      (let ((r (funcall (tp:find-template-filter name env) "a")))
        (ok (html:safe-in-context-p r :text) (format nil "~A: safe for :text" name))
        (ng (html:safe-in-context-p r :attribute) (format nil "~A: text-only" name)))))
  (check-both "<p title=\"{{ x|e }}\">{{ x|e }}</p>" (context-data)
              "<p title=\"a&#34;b&#39;&lt;&amp;\">a&#34;b&#39;&lt;&amp;</p>"))

(deftest context-operators
  ;; + and ~ through html:markup-concat: contexts intersect, a string side
  ;; escaped by markupsafe rules
  (let ((r (tp:template-concat nil (html:safe-markup "<b>") "\"'")))
    (ok (html:safe-markup-p r) (format nil "safe-markup ~~ str: ~S" r))
    (ok (and (html:safe-html-p r) (equal "<b>&#34;&#39;" (html:safe-html-string r)))))
  (let ((r (tp:template-add nil "\"" (html:safe-markup "<b>"))))
    (ok (html:safe-markup-p r) (format nil "str + safe-markup: ~S" r))
    (ok (and (html:safe-html-p r) (equal "&#34;<b>" (html:safe-html-string r)))))
  (let ((r (tp:template-concat nil (html:safe-html "<b>") "\"")))
    (ok (and (html:safe-html-p r) (not (html:safe-markup-p r))
             (equal "<b>&#34;" (html:safe-html-string r)))
        (format nil "safe-html ~~ str: text-only safe-html, got ~S" r)))
  (let ((r (tp:template-add nil (html:safe-markup "<i>") (html:safe-html "<b>"))))
    (ok (and (html:safe-html-p r) (not (html:safe-markup-p r))
             (equal "<i><b>" (html:safe-html-string r)))
        (format nil "safe-markup + safe-html: text-only, got ~S" r)))
  (ok (signals (tp:template-add nil (html:safe-markup "<b>") 1) 'type-error)
      "safe-markup + 1: the default method's error, as Markup + 1")
  (check-both "<p title=\"{{ m ~ q }}|{{ q + m }}\">{{ h ~ q }}</p>" (context-data)
              "<p title=\"<em>x&#34;</em>&#34;|&#34;<em>x&#34;</em>\"><em>x</em>&#34;</p>"))

(deftest context-i18n
  ;; _() / gettext / ngettext / pgettext / npgettext and trans: variables
  ;; escaped by markupsafe rules, the result safe-markup (as is in an
  ;; attribute) unless the translation has a raw double quote or a variable
  ;; is text-only
  (let ((env (i18n-env)))
    (flet ((r (source) (render source (context-data) :environment env)))
      (ok (equal (r "<p title=\"{{ gettext('Hi <b>%(n)s</b>', n=x) }}\">{{ _('Hi <b>%(n)s</b>', n=q) }}</p>")
                 "<p title=\"Hallo <b>a&#34;b&#39;&lt;&amp;</b> & Co\">Hallo <b>&#34;</b> & Co</p>"))
      (ok (equal (r "<p title=\"{{ pgettext('menu', 'Open & close') }}|{{ npgettext('c', 'a %(w)s', 'b %(w)s', 3, w=q) }}\"></p>")
                 "<p title=\"Öffnen & schließen|b &#34;\"></p>"))
      (ok (equal (r "<p>{% trans v=x %}Hi {{ v }}{% endtrans %}</p>")
                 "<p>Hi a&#34;b&#39;&lt;&amp;</p>"))
      (ok (equal (r "<p title=\"{{ _('Say %(w)s', w=q) }}\">{{ _('Say %(w)s', w=q) }}</p>")
                 "<p title=\"Sag &quot;&amp;#34;&quot;\">Sag \"&#34;\"</p>")
          "raw double quote in the translation: text-only")
      (ok (equal (r "<p title=\"{{ _('Hi <b>%(n)s</b>', n=h) }}\"></p>")
                 "<p title=\"Hallo &lt;b>&lt;em>x&lt;/em>&lt;/b> &amp; Co\"></p>")
          "a text-only variable: text-only")
      (ok (equal (r "<p title=\"{{ _('Hi <b>%(n)s</b>', n=m) }}\"></p>")
                 "<p title=\"Hallo <b><em>x&#34;</em></b> & Co\"></p>")
          "a safe-markup variable: as is"))))

;;; Decision 4: text-only stays text-only.

(defvar *context-captured* nil "A capture's value, seen from (:lisp ...).")

(deftest context-captures-text-only
  (dolist (mode *modes*)
    (setf *context-captured* nil)
    (tp:render-template
     (let ((tp:*template-compile-mode* mode))
       (tp:compile-template
        '(:template ()
          (:set "c" (:capture (:text "plain")))
          (:value (:lisp (progn (setf *context-captured* (tp:template-variable "c")) ""))))
        :env (trusted-env) :emitter :html-markup))
     (dict))
    (ok (html:safe-in-context-p *context-captured* :text)
        (format nil "~S: a capture is safe for :text" mode))
    (ng (html:safe-in-context-p *context-captured* :attribute)
        (format nil "~S: a capture is not safe for :attribute" mode)))
  (check-both "{% set c %}{{ q }}{% endset %}<p title=\"{{ c }}\">{{ c }}</p>" (context-data)
              "<p title=\"&quot;\">\"</p>")
  (check-both "<p title=\"{{ x|safe }}\">{{ x|safe }}</p>" (context-data)
              "<p title=\"a&quot;b'&lt;&amp;\">a\"b'<&</p>"))

;;; Decision 5: user subclasses and methods.

(defclass trusted-title (html:safe-html) ()
  (:documentation "Test: a user safe-html subclass declared safe for :attribute."))

(defmethod html:safe-in-context-p ((value trusted-title) (context (eql :attribute)))
  t)

(defclass attribute-only-markup (html:safe-markup) ()
  (:documentation "Test: a safe-markup subclass narrowed to :attribute."))

(defmethod html:safe-in-context-p ((value attribute-only-markup) (context (eql :text)))
  nil)

(deftest context-user-extension
  (let ((data (dict "u" (make-instance 'trusted-title :string "<i>T</i>")
                    "v" (make-instance 'attribute-only-markup :string "<i>V</i>"))))
    (check-all-emitters
     '(:template ()
       (:element "p" ((:attr "a" (:var "u")) (:attr "b" ((:text "[") (:value (:var "u") :as :attr) (:text "]")))
                      (:attr "c" (:var "v")))
        (:value (:var "u")) (:text "|") (:value (:var "v"))))
     data
     "<p a=\"<i>T</i>\" b=\"[<i>T</i>]\" c=\"<i>V</i>\"><i>T</i>|&lt;i&gt;V&lt;/i&gt;</p>")
    (check-both "<p title=\"{{ u }}\">{{ v }}</p>" data
                "<p title=\"<i>T</i>\">&lt;i&gt;V&lt;/i&gt;</p>")))

;;; Parity: Jinja 3.1.6 attribute corpus.

(defun jinja-attr-rows ()
  (with-open-file (in (asdf:system-relative-pathname "template-backend-html/tests"
                                                     "tests/fixtures/jinja-attr.sexp"))
    (with-standard-io-syntax
      (let ((*read-eval* nil))
        (read in)))))

(defun jinja-attr-data ()
  "The generator's data: m and h are both Markup there; here m is escaped
markup (safe-markup), h hand-built markup (safe-html, text only)."
  (dict "m" (html:safe-markup "<em>x</em>")
        "h" (html:safe-html "<em>x</em>")
        "x" "a\"b'<&"
        "q" "\""
        "d" (dict "a" "<")
        "n" 2))

(deftest context-matches-jinja
  (let ((rows (jinja-attr-rows))
        (agree 0)
        (renders 0))
    (ok (= 37 (length rows)) "the frozen corpus")
    (ok (= 10 (count-if (lambda (row) (getf (cddr row) :diverges)) rows))
        "intentional divergences")
    (dolist (row rows)
      (destructuring-bind (source expected &key diverges jinja) row
        (when diverges
          (ok (and (stringp diverges) (not (equal expected jinja)))
              (format nil "divergence row ~S carries its reason and Jinja's output" source)))
        (dolist (emitter '(:html-markup :html-nodes))
          (dolist (mode *modes*)
            (let ((got (handler-case
                           (render source (jinja-attr-data)
                                   :mode mode :emitter emitter :environment (i18n-env))
                         (tp:template-render-error () :error)
                         (error (c) (list :other-error (type-of c) (princ-to-string c))))))
              (incf renders)
              (when (equal got (if diverges jinja expected)) (incf agree))
              (ok (equal got expected)
                  (format nil "~S ~S ~S~%  expected ~S~@[~%  (diverges: ~A)~]~%  got      ~S"
                          mode emitter source expected diverges got)))))))
    (format t "~&;; Jinja 3.1.6 attribute corpus: ~D of ~D renders agree~%" agree renders)))
