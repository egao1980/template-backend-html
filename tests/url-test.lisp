(in-package #:template-backend-html/tests)

;;; 0.2.0: URL attributes (#5), duplicate attributes (#6), macro calls in
;;; attribute values (#3), Jinja ~ with safe-html (#4).

(defun check-both-emitters (source data expected &rest keys)
  (apply #'check-renders source data expected :emitter :html-markup keys)
  (apply #'check-renders source data expected :emitter :html-nodes keys))

(defparameter *bypasses*
  (list "javascript:alert(1)"
        "JaVaScRiPt:alert(1)"
        (format nil " ~C~C javascript:alert(1)" (code-char 1) (code-char 31))
        (format nil "java~Cscr~Cipt:alert(1)" #\Tab #\Newline)
        (format nil "jav~Cascript:alert(1)" #\Return)
        "javascript&#58;alert(1)"
        "javascript&#x3A;alert(1)"
        "javascript&#0000058alert(1)"
        "javascript&colon;alert(1)"
        "&#106;avascript:alert(1)"
        "data:text/html;base64,PHNjcmlwdD5hbGVydCgxKTwvc2NyaXB0Pg=="
        "vbscript:msgbox(1)"
        "VBScript:msgbox(1)")
  "OWASP-style scheme bypasses: each must be refused.")

(deftest url-scheme-as-a-browser-reads-it
  (dolist (row `(("javascript:alert(1)" "javascript")
                 ("JaVaScRiPt:alert(1)" "javascript")
                 (,(format nil "~C javascript:x" (code-char 0)) "javascript")
                 (,(format nil "java~Cscript:x" #\Tab) "javascript")
                 ("javascript&#58;x" "javascript")
                 ("javascript&#x3a;x" "javascript")
                 ("javascript&colon;x" "javascript")
                 ("data:text/html,x" "data")
                 ("vbscript:x" "vbscript")
                 ("HTTPS://example.com" "https")
                 ("mailto:a@b.c" "mailto")
                 ("web+app:x" "web+app")
                 ("/a/b" nil) ("//evil.example" nil) ("?q=1" nil) ("#top" nil)
                 ("a/b:c" nil) ("" nil) ("java script:x" nil) ("1x:y" nil)
                 (,(format nil "java~Cscript:x" (code-char 0)) nil)))
    (destructuring-bind (url expected) row
      (ok (equal expected (h:url-scheme url)) (format nil "~S -> ~S" url expected)))))

(deftest url-attribute-kinds
  (dolist (row '(("href" :url) ("HREF" :url) ("src" :url) ("action" :url)
                 ("formaction" :url) ("poster" :url) ("cite" :url) ("xlink:href" :url)
                 ("data-src" :url) ("data-href" :url) ("background" :url) ("xmlns:x" :url)
                 ("hx-get-url" :url) ("srcset" :srcset) ("imagesrcset" :srcset)
                 ("ping" :url-list) ("title" nil) ("id" nil) ("data-x" nil) ("alt" nil)))
    (destructuring-bind (name kind) row
      (ok (eq kind (h:url-attribute-kind name)) (format nil "~S -> ~S" name kind)))))

(deftest url-bypasses-neutralised
  (dolist (url *bypasses*)
    (check-both-emitters "<a href=\"{{ u }}\">x</a>" (dict "u" url)
                         "<a href=\"#unsafe-url\">x</a>")))

(deftest url-allowed-schemes-and-relative
  (check-both-emitters "<a href=\"{{ u }}\">x</a>" (dict "u" "https://example.com/?a=1&b=2")
                       "<a href=\"https://example.com/?a=1&amp;b=2\">x</a>")
  (check-both-emitters "<a href=\"{{ u }}\">x</a>" (dict "u" "HTTP://example.com")
                       "<a href=\"HTTP://example.com\">x</a>")
  (check-both-emitters "<a href=\"{{ u }}\">x</a>" (dict "u" "mailto:a@example.com")
                       "<a href=\"mailto:a@example.com\">x</a>")
  (check-both-emitters "<a href=\"{{ u }}\">x</a>" (dict "u" "/a/b?c=d#e")
                       "<a href=\"/a/b?c=d#e\">x</a>")
  (check-both-emitters "<a href=\"{{ u }}\">x</a>" (dict "u" "")
                       "<a href=\"\">x</a>"))

(deftest url-every-url-attribute
  (check-both-emitters
   "<form action=\"{{ u }}\"><button formaction=\"{{ u }}\">b</button></form><img src=\"{{ u }}\" data-src=\"{{ u }}\"><video poster=\"{{ u }}\"></video><q cite=\"{{ u }}\"></q>"
   (dict "u" "javascript:alert(1)")
   "<form action=\"#unsafe-url\"><button formaction=\"#unsafe-url\">b</button></form><img src=\"#unsafe-url\" data-src=\"#unsafe-url\"><video poster=\"#unsafe-url\"></video><q cite=\"#unsafe-url\"></q>")
  (check-renders "<svg><a xlink:href=\"{{ u }}\">x</a></svg>" (dict "u" "javascript:alert(1)")
                 "<svg><a xlink:href=\"#unsafe-url\">x</a></svg>")
  ;; not a URL attribute: escaped only
  (check-both-emitters "<p title=\"{{ u }}\"></p>" (dict "u" "javascript:alert(1)")
                       "<p title=\"javascript:alert(1)\"></p>"))

(deftest url-value-deciding-the-scheme
  ;; a value before any literal text decides the scheme: the whole value is checked
  (check-both-emitters "<a href=\"{{ s }}:alert(1)\">x</a>" (dict "s" "javascript")
                       "<a href=\"#unsafe-url\">x</a>")
  (check-both-emitters "<a href=\"java{{ s }}\">x</a>" (dict "s" "script:alert(1)")
                       "<a href=\"#unsafe-url\">x</a>")
  (check-both-emitters "<a href=\" {{ u }}\">x</a>" (dict "u" "javascript:alert(1)")
                       "<a href=\"#unsafe-url\">x</a>")
  ;; literal text that settles the scheme: values after it are not URLs' schemes
  (check-both-emitters "<a href=\"/u/{{ u }}\">x</a>" (dict "u" "javascript:alert(1)")
                       "<a href=\"/u/javascript:alert(1)\">x</a>")
  (check-both-emitters "<a href=\"https://example.com/{{ u }}\">x</a>" (dict "u" "javascript:x")
                       "<a href=\"https://example.com/javascript:x\">x</a>")
  ;; the template's own literal URL is the author's: kept
  (check-both-emitters "<a href=\"javascript:void(0)\">x</a>" (dict)
                       "<a href=\"javascript:void(0)\">x</a>"))

(deftest url-lists
  (check-both-emitters "<img srcset=\"{{ a }} 1x, {{ b }} 2x\">"
                       (dict "a" "https://example.com/a.png" "b" "javascript:alert(1)")
                       "<img srcset=\"https://example.com/a.png 1x, #unsafe-url 2x\">")
  (check-both-emitters "<img srcset=\"/a.png 1x, {{ b }} 2x\">"
                       (dict "b" "/b.png")
                       "<img srcset=\"/a.png 1x, /b.png 2x\">")
  (check-both-emitters "<a ping=\"{{ p }}\">x</a>" (dict "p" "/p1 vbscript:x https://example.com/p")
                       "<a ping=\"/p1 #unsafe-url https://example.com/p\">x</a>"))

(deftest url-conditional-attribute
  (check-both-emitters "<a{% if on %} href=\"{{ u }}\"{% endif %}>x</a>"
                       (dict "on" t "u" "javascript:alert(1)")
                       "<a href=\"#unsafe-url\">x</a>"))

(deftest url-trust
  ;; safe-url (data or the safe_url filter) is trusted
  (check-both-emitters "<a href=\"{{ u }}\">x</a>" (dict "u" (html:safe-url "javascript:void(0)"))
                       "<a href=\"javascript:void(0)\">x</a>")
  (check-both-emitters "<a href=\"{{ u|safe_url }}\">x</a>" (dict "u" "javascript:void(0)")
                       "<a href=\"javascript:void(0)\">x</a>")
  (check-both-emitters "<a href=\"{{ u }}\">x</a>" (dict "u" (html:safe-url "https://e.com/?a&b"))
                       "<a href=\"https://e.com/?a&amp;b\">x</a>")
  ;; safe-html is markup, not a trusted URL: captures and macros make it too
  (check-both-emitters "<a href=\"{{ u|safe }}\">x</a>" (dict "u" "javascript:alert(1)")
                       "<a href=\"#unsafe-url\">x</a>")
  (check-both-emitters "{% macro m(x) %}{{ x }}{% endmacro %}<a href=\"{{ m(u) }}\">x</a>"
                       (dict "u" "javascript:alert(1)")
                       "<a href=\"#unsafe-url\">x</a>")
  (check-both-emitters "{% set c %}{{ u }}{% endset %}<a href=\"{{ c }}\">x</a>"
                       (dict "u" "javascript:alert(1)")
                       "<a href=\"#unsafe-url\">x</a>")
  ;; one untrusted value part is enough to check the whole value
  (check-both-emitters "<a href=\"{{ a }}{{ b }}\">x</a>"
                       (dict "a" (html:safe-url "javascript:") "b" "alert(1)")
                       "<a href=\"#unsafe-url\">x</a>")
  ;; safe_url in text position is plain text (escaped)
  (check-both-emitters "<p>{{ u|safe_url }}</p>" (dict "u" "a<b") "<p>a&lt;b</p>"))

(deftest url-policy-per-environment
  (let ((environment (env :url-policy (h:make-url-policy :schemes '("https" "tel")))))
    (check-both-emitters "<a href=\"{{ u }}\">x</a>" (dict "u" "tel:+100")
                         "<a href=\"tel:+100\">x</a>" :environment environment)
    (check-both-emitters "<a href=\"{{ u }}\">x</a>" (dict "u" "http://example.com")
                         "<a href=\"#unsafe-url\">x</a>" :environment environment)
    (check-both-emitters "<a href=\"{{ u }}\">x</a>" (dict "u" "/rel")
                         "<a href=\"/rel\">x</a>" :environment environment))
  ;; the default environment reads *url-policy* at render time
  (let ((h:*url-policy* (h:make-url-policy :schemes '("ftp"))))
    (check-both-emitters "<a href=\"{{ u }}\">x</a>" (dict "u" "ftp://example.com")
                         "<a href=\"ftp://example.com\">x</a>")
    (check-both-emitters "<a href=\"{{ u }}\">x</a>" (dict "u" "https://example.com")
                         "<a href=\"#unsafe-url\">x</a>")))

(deftest url-policy-sees-attribute-and-element
  ;; data: images only in <img src>
  (let ((policy (stack-policy:make-policy
                 :name "urls-with-data-images"
                 :default '(forbid :id "url-scheme")
                 :rules '((permit :id "https" :action "url" :resource (:exact "https"))
                          (permit :id "data-img" :action "url" :resource (:exact "data")
                                  :when (and ("element" "img") ("attribute" "src")))))))
    (let ((environment (env :url-policy policy))
          (data-url "data:image/png;base64,iVBORw0KGgo="))
      (check-renders "<img src=\"{{ u }}\"><a href=\"{{ u }}\">x</a>" (dict "u" data-url)
                     (format nil "<img src=\"~A\"><a href=\"#unsafe-url\">x</a>" data-url)
                     :environment environment))))

(deftest url-unsafe-url-condition
  (let ((seen '()))
    (let ((got (handler-bind ((h:unsafe-url
                                (lambda (c)
                                  (push (list (h:unsafe-url-scheme c) (h:unsafe-url-attribute c)
                                              (h:unsafe-url-element c) (h:unsafe-url-url c))
                                        seen)
                                  (use-value "about:blank" c))))
                 (render "<a href=\"{{ u }}\">x</a>" (dict "u" "JavaScript:alert(1)")))))
      (ok (equal "<a href=\"about:blank\">x</a>" got))
      (ok (equal '(("javascript" "href" "a" "JavaScript:alert(1)")) seen))))
  ;; not handled: the inert value, no error
  (ok (equal "#unsafe-url" (h:check-url "vbscript:x")))
  (ok (equal "https://e.com" (h:check-url "https://e.com")))
  (ok (equal "javascript:x" (h:check-url (html:safe-url "javascript:x")))))

(deftest url-decision-explains
  (multiple-value-bind (allowed-p scheme decision) (h:url-decision "javascript:x" :attribute "href")
    (ng allowed-p)
    (ok (equal "javascript" scheme))
    (ok (equal "url-scheme" (stack-policy:policy-rule-id (stack-policy:decision-rule decision))))
    (ok (search "url-scheme" (stack-policy:policy-proof-text decision))))
  (multiple-value-bind (allowed-p scheme decision) (h:url-decision "https://e.com")
    (ok allowed-p)
    (ok (equal "https" scheme))
    (ok (equal "scheme/https" (stack-policy:policy-rule-id (stack-policy:decision-rule decision)))))
  (multiple-value-bind (allowed-p scheme decision) (h:url-decision "/x")
    (ok allowed-p)
    (ok (null scheme))
    (ok (null decision))))

(deftest url-lowering-ir
  ;; 0.3.0 (#9): the lowering writes plain attribute parts; the emitters check
  ;; URLs (EMITTER-ATTRIBUTE-VALUE).
  (check-table
   '(("<a href=\"{{ u }}\"></a>"
      ((:element "a" ((:attr "href" ((:value (:var "u") :as :attr)))))))
     ("<a href=\"{{ s }}:x/{{ t }}\"></a>"
      ((:element "a" ((:attr "href" ((:value (:var "s") :as :attr) (:text ":x/")
                                     (:value (:var "t") :as :attr)))))))
     ("<a href=\"/u/{{ id }}\" title=\"{{ t }}\"></a>"
      ((:element "a" ((:attr "href" ((:text "/u/") (:value (:var "id") :as :attr)))
                      (:attr "title" ((:value (:var "t") :as :attr))))))))))

;;; #9 (0.3.0): the check is in the emitters, so any front end gets it.

(defparameter *ir-links*
  '(:template ()
    (:element "p" ()
              (:element "a" ((:attr "href" (:var "u"))) (:text "x"))
              (:element "img" ((:attr :src ((:text "java") (:value (:var "s"))))))
              (:element "a" ((:attr "href" ((:text "/u/") (:value (:var "u"))))) (:text "y"))
              (:element "a" ((:attr "title" (:var "u"))) (:text "z"))))
  "Hand-written IR, no :jinja-html: a URL from one expression, one decided by
a value part, one settled by literal text, a non-URL attribute.")

(defparameter *ir-link*
  '(:template () (:element "a" ((:attr "href" (:var "u"))) (:text "x"))))

(deftest url-check-in-hand-written-ir
  (check-both-emitters *ir-links* (dict "u" "javascript:alert(1)" "s" "script:x")
                       "<p><a href=\"#unsafe-url\">x</a><img src=\"#unsafe-url\"><a href=\"/u/javascript:alert(1)\">y</a><a title=\"javascript:alert(1)\">z</a></p>")
  (check-both-emitters *ir-links* (dict "u" "https://e.com/?a&b" "s" "/rel")
                       "<p><a href=\"https://e.com/?a&amp;b\">x</a><img src=\"java/rel\"><a href=\"/u/https://e.com/?a&amp;b\">y</a><a title=\"https://e.com/?a&amp;b\">z</a></p>")
  ;; safe-url trusted, *url-policy* read at render time
  (check-both-emitters *ir-link* (dict "u" (html:safe-url "javascript:void(0)"))
                       "<a href=\"javascript:void(0)\">x</a>")
  (let ((h:*url-policy* (h:make-url-policy :schemes '("ftp"))))
    (check-both-emitters *ir-link* (dict "u" "ftp://e.com") "<a href=\"ftp://e.com\">x</a>")
    (check-both-emitters *ir-link* (dict "u" "https://e.com") "<a href=\"#unsafe-url\">x</a>"))
  ;; the XML emitter is a markup emitter: checked too
  (check-renders *ir-link* (dict "u" "vbscript:x") "<a href=\"#unsafe-url\">x</a>"
                 :emitter :xml-markup)
  ;; unsafe-url and use-value from hand-written IR
  (dolist (mode *modes*)
    (ok (equal "<a href=\"about:blank\">x</a>"
               (handler-bind ((h:unsafe-url (lambda (c) (use-value "about:blank" c))))
                 (render *ir-link* (dict "u" "javascript:x") :mode mode)))
        (format nil "~S: use-value" mode))))

(deftest url-checked-once
  ;; a value the policy or a handler allowed is not checked a second time
  (let ((environment (env :url-policy (h:make-url-policy :schemes '("tel")))))
    (check-both-emitters "<a href=\"{{ u }}\">x</a>" (dict "u" "tel:1")
                         "<a href=\"tel:1\">x</a>" :environment environment))
  (dolist (mode *modes*)
    (ok (equal "<a href=\"ftp://e.com\">x</a>"
               (handler-bind ((h:unsafe-url (lambda (c) (use-value "ftp://e.com" c))))
                 (render "<a href=\"{{ u }}\">x</a>" (dict "u" "javascript:x") :mode mode)))
        (format nil "~S: a use-value result is written as given" mode)))
  ;; the template's own scheme settles it, whatever the policy
  (check-both-emitters "<a href=\"tel:{{ n }}\">x</a>" (dict "n" "+1")
                       "<a href=\"tel:+1\">x</a>"))

;;; #6: duplicate attributes, the first wins (as HTML parsers keep it)

(deftest duplicate-attributes-first-wins
  (check-both-emitters "<a id=\"x\" id=\"y\" ID=\"z\">t</a>" (dict) "<a id=\"x\">t</a>")
  (check-both-emitters "<input value=\"{{ a }}\"{% if on %} value=\"b\"{% endif %}>"
                       (dict "a" "1" "on" t) "<input value=\"1\">")
  (check-both-emitters '(:template () (:element "p" ((:attr "class" "a") (:attr :class "b"))))
                       (dict) "<p class=\"a\"></p>")
  (check-renders '(:template () (:element "p" ((:attr "a" "1") (:attr "A" "2"))))
                 (dict) "<p a=\"1\" A=\"2\"/>" :emitter :xml-markup))

;;; #3: a macro call inside an attribute value

(deftest macro-call-in-attribute
  (check-both-emitters "{% macro m(x) %}<b>{{ x }}</b>{% endmacro %}<p title=\"[{{ m(v) }}]\"></p>"
                       (dict "v" "<")
                       "<p title=\"[&lt;b>&amp;lt;&lt;/b>]\"></p>")
  (check-table
   '(("{% macro m(x) %}{% endmacro %}<p title=\"{{ m(1) }}\"></p>"
      ((:element "p" ((:attr "title" ((:value (:call-expr "m" (1)) :as :attr))))))))))

;;; #4: Jinja ~ with safe-html (Markup semantics)

(deftest concat-with-safe-html
  (check-both-emitters "<p>{{ s ~ x }}|{{ x ~ s }}|{{ s ~ s }}</p>"
                       (dict "s" (html:safe-html "<b>") "x" "<i>")
                       "<p><b>&lt;i&gt;|&lt;i&gt;<b>|<b><b></p>")
  (check-both-emitters "<p>{{ x|safe ~ x }}</p>" (dict "x" "<i>") "<p><i>&lt;i&gt;</p>")
  (check-both-emitters "<p>{{ 'a' ~ none ~ 1 ~ true ~ x }}</p>" (dict "x" "<")
                       "<p>aNone1True&lt;</p>")
  ;; 0.5.0 (#13): the string side is escaped by markupsafe rules (&#34;), the
  ;; result is text-only (s is a hand-built safe-html), so escaped in the
  ;; attribute; a safe-markup s is written as is (context-test.lisp)
  (check-both-emitters "<p title=\"{{ s ~ x }}\"></p>" (dict "s" (html:safe-html "<b>") "x" "\"")
                       "<p title=\"&lt;b>&amp;#34;\"></p>"))

;;; #4 (0.3.0): + and ~ through TEMPLATE-ADD / TEMPLATE-CONCAT methods on
;;; safe-html. Reference: Jinja 3.1.6 with autoescape and Markup values,
;;; frozen in fixtures/jinja-markup.sexp (generator next to it).

(defun jinja-markup-rows ()
  (with-open-file (in (asdf:system-relative-pathname "template-backend-html/tests"
                                                     "tests/fixtures/jinja-markup.sexp"))
    (with-standard-io-syntax
        (let ((*read-eval* nil))
          (read in)))))

(defun jinja-markup-data ()
  (dict "s" (html:safe-html "<b>") "t" (html:safe-html "&amp;") "x" "<i>" "q" "\"" "n" 1))

(deftest markup-operators-match-jinja
  (let ((rows (jinja-markup-rows))
        (agree 0))
    (ok (= 23 (length rows)) "the frozen corpus")
    (dolist (row rows)
      (destructuring-bind (source expected) row
        (dolist (emitter '(:html-markup :html-nodes))
          (dolist (mode *modes*)
            (let ((got (handler-case (render source (jinja-markup-data) :mode mode :emitter emitter)
                         (tp:template-render-error () :error)
                         (error (c) (list :other-error (type-of c) (princ-to-string c))))))
              (when (equal got expected) (incf agree))
              (ok (equal got expected)
                  (format nil "~S ~S ~S~%  jinja ~S~%  got   ~S" mode emitter source expected got)))))))
    (format t "~&;; Jinja 3.1.6 Markup corpus: ~D of ~D renders agree~%"
            agree (* 4 (length rows)))))

(deftest markup-operators-in-ir
  ;; hand-written IR: the same methods, no Jinja filters involved
  (check-both-emitters '(:template () (:element "p" () (:value (:op "+" (:var "s") (:var "x")))
                                                (:value (:op "~" (:var "x") (:var "s")))
                                                (:value (:op "~" (:var "s") (:var "n")))))
                       (dict "s" (html:safe-html "<b>") "x" "<i>" "n" 2)
                       "<p><b>&lt;i&gt;&lt;i&gt;<b><b>2</p>")
  (ok (html:safe-html-p (tp:template-add nil (html:safe-html "<b>") "<")))
  (ok (equal "<b>&lt;" (html:safe-html-string (tp:template-concat nil (html:safe-html "<b>") "<"))))
  (ok (equal "&lt;<b>" (html:safe-html-string (tp:template-add nil "<" (html:safe-html "<b>")))))
  (ok (signals (tp:template-add nil (html:safe-html "<b>") 1) 'type-error)
      "the default method: a render turns it into template-render-error")
  ;; the lowering leaves ~ to the operator
  (check-table '(("{{ a ~ b }}" ((:value (:op "~" (:filter "string" (:var "a"))
                                              (:filter "string" (:var "b")))
                                  :as :text))))))
