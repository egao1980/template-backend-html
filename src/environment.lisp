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
  "markupsafe's escape (0.5.0, #13): HTML:ESCAPE-MARKUP of VALUE's string
(SAFE-MARKUP); a value safe for :text comes back as is."
  (html:escape-markup (if (or (stringp value) (html:safe-in-context-p value :text))
                          value
                          (%value-string value))))

(defun %filter-tojson (value &rest args)
  (html:safe-html (apply *jinja-tojson* value args)))

(defun %filter-safe-url (value)
  (if (html:safe-url-p value)
      value
      (html:safe-url (%value-string value))))

(defun %filter-string (value)
  "Jinja's string (Python str()), but safe-html kept as is, as Jinja's
soft_str keeps Markup (0.3.0, #4): Markup ~ str stays markup. 0.5.0: a
safe-attribute too."
  (cond ((or (html:safe-html-p value) (html:safe-attribute-p value)) value)
        ((html:safe-url-p value) (html:safe-url-string value))
        (t (j:jinja-string value))))

(defclass i18n-capture-emitter (markup-emitter)
  ((text-only :initform nil :accessor %text-only
              :documentation "T after a raw double quote in the translation or a text-only variable."))
  (:documentation "0.5.0 (#13): the capture of an i18n global under :jinja-html
(Markup(rv) % variables): variables escaped by markupsafe rules, the result
SAFE-MARKUP, or text-only SAFE-HTML."))

(defvar *i18n-call* nil
  "T inside an i18n global's call until its capture emitter is made.")

(defun %i18n-capture-or-next (next)
  "The i18n capture when *I18N-CALL* (consumed, so nothing nested inherits
it), else NEXT's emitter."
  (if *i18n-call*
      (progn (setf *i18n-call* nil)
        (make-instance 'i18n-capture-emitter))
      (funcall next)))

(defmethod tp:emitter-capture-emitter :around ((e markup-emitter))
  (%i18n-capture-or-next #'call-next-method))

(defmethod tp:emitter-capture-emitter :around ((e html-node-emitter))
  (%i18n-capture-or-next #'call-next-method))

(defmethod tp:emit-text :before ((e i18n-capture-emitter) string)
  (when (find #\" string)
    (setf (%text-only e) t)))

(defmethod tp:emit-value ((e i18n-capture-emitter) value position)
  (declare (ignore position))
  (let ((out (tp:text-emitter-stream e)))
    (cond ((html:safe-in-context-p value :text)
           (unless (html:safe-in-context-p value :attribute)
             (setf (%text-only e) t))
           (write-string (html:safe-value-string value) out))
          (t (write-string (html:safe-value-string
                            (html:escape-markup (if (stringp value) value (%value-string value))))
                           out))))
  nil)

(defmethod tp:emitter-capture-result ((e i18n-capture-emitter))
  (let ((string (or (tp:emitter-result e) "")))
    (if (%text-only e)
        (html:safe-html string)
        (html:safe-markup string))))

(defun %wrap-i18n-globals (env)
  "Rebind ENV's i18n globals so their capture is an I18N-CAPTURE-EMITTER."
  (dolist (name '("_" "gettext" "ngettext" "pgettext" "npgettext") env)
    (multiple-value-bind (fn safe rest-keywords) (tp:find-template-global name env)
      (when fn
        (let ((fn fn))
          (tp:register-template-global
           name (lambda (&rest args)
                  (let ((*i18n-call* t))
                    (apply fn args)))
           :safe safe :rest-keywords rest-keywords :environment env))))))

(defun make-jinja-html-environment (&rest args &key filters (url-policy nil url-policy-p)
                                                 i18n catalog
                                    &allow-other-keys)
  "MAKE-JINJA-ENVIRONMENT with :syntax :jinja-html, :emitter :html-markup and
the HTML filters (safe, escape, e, tojson, safe_url; 0.3.0: string keeps
safe-html). ARGS override these. URL-POLICY (0.2.0): the policy-protocol
policy for URL attribute schemes in this environment (url.lisp; default
*URL-POLICY* at render time). I18N / CATALOG (0.4.0, #11): passed on (Jinja's
i18n); the default syntax is then a JINJA-HTML-SYNTAX with :I18N T. 0.5.0
(#13): the i18n globals' value is SAFE-MARKUP (variables escaped by
markupsafe rules), or text-only SAFE-HTML (I18N-CAPTURE-EMITTER)."
  (let* ((args (loop for (key value) on args by #'cddr
                     unless (eq key :url-policy) append (list key value)))
         (env (apply #'j:make-jinja-environment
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
    (if (or i18n catalog)
        (%wrap-i18n-globals env)
        env)))
