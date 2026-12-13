(in-package #:template-backend-html/tests)

;;; #11: jinja2.ext.i18n under :jinja-html (brief: template.md "i18n for
;;; Jinja", "HTML filters"). Newstyle gettext under autoescape is
;;; Markup(rv) % variables: translation text as written, variables escaped,
;;; the result safe. Reference: Jinja 3.1.6, autoescape, frozen in
;;; fixtures/jinja-i18n.sexp (generator next to it, with the same catalog).

(defun i18n-catalog ()
  (stack-i18n:make-memory-catalog
   :locale "de"
   :messages '(("Hello" "Hallo")
               ("Hi <b>%(n)s</b>" "Hallo <b>%(n)s</b> & Co")
               ("A & B" "A & B")
               ("%(num)d <i>apple</i>" #("%(num)d <i>Apfel</i>" "%(num)d <i>Äpfel</i>"))
               ("Open & close" "Öffnen & schließen" :context "menu")
               ;; 0.5.0 (#13): a raw double quote in the translation
               ("Say %(w)s" "Sag \"%(w)s\""))))

(defun i18n-env (&rest args)
  (apply #'h:make-jinja-html-environment :i18n t :catalog (i18n-catalog) :cache nil args))

(defun jinja-i18n-rows ()
  (with-open-file (in (asdf:system-relative-pathname "template-backend-html/tests"
                                                     "tests/fixtures/jinja-i18n.sexp"))
    (with-standard-io-syntax
      (let ((*read-eval* nil))
        (read in)))))

(deftest i18n-matches-jinja
  (let ((rows (jinja-i18n-rows))
        (agree 0))
    (ok (= 19 (length rows)) "the frozen corpus")
    (dolist (row rows)
      (destructuring-bind (source expected) row
        (dolist (emitter '(:html-markup :html-nodes))
          (dolist (mode *modes*)
            (let ((got (handler-case
                           (render source (dict "x" "<i>" "s" (html:safe-html "<b>") "n" 2)
                                   :mode mode :emitter emitter :environment (i18n-env))
                         (tp:template-render-error () :error)
                         (error (c) (list :other-error (type-of c) (princ-to-string c))))))
              (when (equal got expected) (incf agree))
              (ok (equal got expected)
                  (format nil "~S ~S ~S~%  jinja ~S~%  got   ~S" mode emitter source expected got)))))))
    (format t "~&;; Jinja 3.1.6 i18n corpus: ~D of ~D renders agree~%"
            agree (* 4 (length rows)))))

(deftest i18n-environment-options
  (testing ":i18n t: the :jinja-html syntax parses trans"
    (let ((env (i18n-env)))
      (ok (typep (tp:environment-syntax env) 'h:jinja-html-syntax))
      (ok (equal (render "<p>{% trans %}Hello{% endtrans %}</p>" (dict) :environment env)
                 "<p>Hallo</p>"))))
  (testing "a :syntax given is kept"
    (let ((env (i18n-env :syntax (make-instance 'h:jinja-html-syntax :i18n t :trim-blocks t))))
      (ok (equal (render (format nil "<p>{% if true %}~%{% trans %}Hello{% endtrans %}{% endif %}</p>")
                         (dict) :environment env)
                 "<p>Hallo</p>"))))
  (testing "without :i18n trans is an unknown tag"
    (ok (signals (render "<p>{% trans %}Hello{% endtrans %}</p>" (dict)) 'tp:template-syntax-error)))
  (testing "value in an attribute: written as is, as Jinja (0.5.0, #13: safe-markup)"
    (ok (equal (render "<p title=\"{{ _('Hi <b>%(n)s</b>', n=x) }}\"></p>" (dict "x" "<i>")
                       :environment (i18n-env))
               "<p title=\"Hallo <b>&lt;i&gt;</b> & Co\"></p>")))
  (testing "a raw double quote in the translation: text-only, escaped in an attribute (fail-safe; Jinja breaks the attribute)"
    (ok (equal (render "<p title=\"{{ _('Say %(w)s', w=x) }}\">{{ _('Say %(w)s', w=x) }}</p>" (dict "x" "<i>")
                       :environment (i18n-env))
               "<p title=\"Sag &quot;&amp;lt;i&amp;gt;&quot;\">Sag \"&lt;i&gt;\"</p>"))))
