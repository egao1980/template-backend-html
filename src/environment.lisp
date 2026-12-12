(in-package #:template-backend-html)

;;; MAKE-JINJA-HTML-ENVIRONMENT (brief: "HTML filters"): Jinja's environment
;;; with syntax :jinja-html, emitter :html-markup and the filters safe,
;;; escape / e and tojson, all marked safe. ARGS override: a :syntax or
;;; :emitter in ARGS wins, their :filters are registered after ours.

(defvar *jinja-tojson*
  (tp:find-template-filter "tojson" (j:make-jinja-environment))
  "Jinja's tojson filter (HTML-safe JSON), from a plain Jinja environment.")

(defun %filter-safe (value)
  (if (html:safe-html-p value)
      value
      (html:safe-html (%value-string value))))

(defun %filter-escape (value)
  (if (html:safe-html-p value)
      value
      (html:safe-html (html:escape-text (%value-string value)))))

(defun %filter-tojson (value &rest args)
  (html:safe-html (apply *jinja-tojson* value args)))

(defun %filter-safe-url (value)
  (if (html:safe-url-p value)
      value
      (html:safe-url (%value-string value))))

(defun %filter-string (value)
  "Jinja's string (Python str()), but safe-html kept as is, as Jinja's
soft_str keeps Markup (0.3.0, #4): Markup ~ str stays markup."
  (cond ((html:safe-html-p value) value)
        ((html:safe-url-p value) (html:safe-url-string value))
        (t (j:jinja-string value))))

(defun make-jinja-html-environment (&rest args &key filters (url-policy nil url-policy-p)
                                                 i18n catalog
                                    &allow-other-keys)
  "MAKE-JINJA-ENVIRONMENT with :syntax :jinja-html, :emitter :html-markup and
the HTML filters (safe, escape, e, tojson, safe_url; 0.3.0: string keeps
safe-html). ARGS override these. URL-POLICY (0.2.0): the policy-protocol
policy for URL attribute schemes in this environment (url.lisp; default
*URL-POLICY* at render time). I18N / CATALOG (0.4.0, #11): passed on (Jinja's
i18n); the default syntax is then a JINJA-HTML-SYNTAX with :I18N T. The i18n
globals build their value in the emitter's capture, so under :html-markup
it is safe-html (Markup(rv) % variables)."
  (let ((args (loop for (key value) on args by #'cddr
                    unless (eq key :url-policy) append (list key value))))
    (apply #'j:make-jinja-environment
           :filters (append (list (list "safe" #'%filter-safe :safe t)
                                  (list "escape" #'%filter-escape :safe t)
                                  (list "e" #'%filter-escape :safe t)
                                  (list "tojson" #'%filter-tojson :safe t)
                                  (list "safe_url" #'%filter-safe-url :safe t)
                                  (list "string" #'%filter-string :safe t))
                            (and url-policy-p
                                 (list (list "html_url" (url-filter url-policy) :safe t)))
                            filters)
           (append args (list :syntax (if (or i18n catalog)
                                          (make-instance 'jinja-html-syntax :i18n t)
                                          :jinja-html)
                              :emitter :html-markup)))))
