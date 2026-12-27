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

;;; 0.6.0 (#20): Jinja's string filters on safe values, as on Markup
;;; (Jinja 3.1.6, fixtures/jinja-safe-filters.sexp). Each wraps the plain
;;; Jinja filter of the same name.
;;;   trim upper lower capitalize   a safe value in: the filter on its
;;;       string, the result the same kind of safe value (Markup.strip, …)
;;;   replace join indent   markupsafe rules: when the value or an argument
;;;       is safe, the strings are escaped and the result is safe
;;;   length count first last list reverse   the safe value's string (first
;;;       and last give a plain character, escaped when written)

(defvar *jinja-filter-environment* (j:make-jinja-environment)
  "A plain Jinja environment: the filters the HTML ones wrap.")

(defun %jinja-filter (name)
  (or (tp:find-template-filter name *jinja-filter-environment*)
      (error "No Jinja filter ~S" name)))

(defun %markup-value-p (value)
  "A value Jinja would see as Markup: safe in :text or :attribute."
  (typep value '(or html:safe-html html:safe-attribute)))

(defun %like (value string)
  "STRING as the same kind of safe value as VALUE."
  (etypecase value
    (html:safe-markup (html:safe-markup string))
    (html:safe-html (html:safe-html string))
    (html:safe-attribute (html:safe-attribute string))))

(defun %markup-kind (&rest values)
  "An empty safe value of the contexts all safe VALUES share (strings share
every one), for %LIKE: HTML:MARKUP-CONCAT decides."
  (apply #'html:markup-concat
         (mapcar (lambda (v) (if (%markup-value-p v) (%like v "") "")) values)))

(defun %escaped-string (value)
  "VALUE's markup: a safe value's string, else its string escaped by
markupsafe rules."
  (if (%markup-value-p value)
      (html:safe-value-string value)
      (html:safe-value-string (html:escape-markup (if (stringp value) value (%value-string value))))))

(defun %arguments (args names)
  "ARGS after a filter's value (positional, then keywords) in the order of
NAMES (keywords); :UNSET for a missing one. Second value NIL when ARGS
has a keyword not in NAMES or too many positionals."
  (let* ((split (or (position-if #'keywordp args) (length args)))
         (positional (subseq args 0 split))
         (keywords (nthcdr split args))
         (values (loop for name in names
                       for i from 0
                       collect (if (< i (length positional)) (nth i positional) :unset)))
         (ok (<= (length positional) (length names))))
    (loop for (key value) on keywords by #'cddr
          for i = (position key names)
          do (if (and i (eq (nth i values) :unset))
                 (setf (nth i values) value)
                 (setf ok nil)))
    (values values ok)))

(defun %positional (values)
  "VALUES without the trailing :UNSET ones (a positional argument list)."
  (let ((end (position :unset values)))
    (subseq values 0 end)))

(defun %markup-keeping-filter (name)
  "Jinja's filter NAME; on a safe value, run on its string, the result the
same kind of safe value."
  (let ((next (%jinja-filter name)))
    (lambda (value &rest args)
      (if (%markup-value-p value)
          (let ((result (apply next (html:safe-value-string value) args)))
            (if (stringp result) (%like value result) result))
          (apply next value args)))))

(defun %string-taking-filter (name)
  "Jinja's filter NAME; a safe value is read as its string."
  (let ((next (%jinja-filter name)))
    (lambda (value &rest args)
      (apply next (if (%markup-value-p value) (html:safe-value-string value) value) args))))

(defun %markup-replace-filter ()
  "Jinja's replace(s, old, new, count). Autoescape: when S, OLD or NEW is
safe, S is markup (escaped unless safe), OLD and NEW are escaped unless
safe, and the result is safe."
  (let ((next (%jinja-filter "replace")))
    (lambda (s &rest args)
      (multiple-value-bind (values ok) (%arguments args '(:old :new :count))
        (destructuring-bind (old new count) values
          (if (or (not ok) (eq old :unset) (eq new :unset)
                  (notany #'%markup-value-p (list s old new)))
              (apply next s args)
              (%like (%markup-kind s new)
                     (apply next (%escaped-string s) (%escaped-string old) (%escaped-string new)
                            (%positional (list count))))))))))

(defun %markup-join-filter ()
  "Jinja's join(value, d, attribute). Autoescape: when D or an item is safe,
the others are escaped and the result is safe (HTML:MARKUP-CONCAT)."
  (let ((next (%jinja-filter "join"))
        (to-list (%jinja-filter "list"))
        (map (%jinja-filter "map")))
    (lambda (value &rest args)
      (multiple-value-bind (values ok) (%arguments args '(:d :attribute))
        (destructuring-bind (d attribute) values
          (let* ((d (if (eq d :unset) "" d))
                 (items (and ok
                             (coerce (if (member attribute '(:unset :null))
                                         (funcall to-list value)
                                         (funcall map value :attribute attribute))
                                     'list))))
            (if (or (not ok) (notany #'%markup-value-p (cons d items)))
                (apply next value args)
                (let ((result (apply #'html:markup-concat
                                     (loop for (item . more) on items
                                           collect (%markup-operand item)
                                           when more collect (%markup-operand d)))))
                  (tp:check-template-limit :value-size (length (html:safe-value-string result)))
                  result))))))))

(defun %markup-indent-filter ()
  "Jinja's indent(s, width, first, blank). On a safe value: a string width
escaped, the result the same kind of safe value."
  (let ((next (%jinja-filter "indent")))
    (lambda (s &rest args)
      (multiple-value-bind (values ok) (%arguments args '(:width :first :blank))
        (if (or (not ok) (not (%markup-value-p s)))
            (apply next s args)
            (destructuring-bind (width first blank) values
              (%like s (apply next (html:safe-value-string s)
                              (%positional (list (if (stringp width) (%escaped-string width) width)
                                                 first blank))))))))))

(defclass i18n-capture-emitter (markup-emitter)
  ((text-only :initform nil :accessor %text-only
              :documentation "T after a text-only variable.")
   (quoted :initform nil :accessor %quoted
           :documentation "T after a raw double quote in the translation."))
  (:documentation "0.5.0 (#13): the capture of an i18n global under :jinja-html
(Markup(rv) % variables): variables escaped by markupsafe rules, the result
SAFE-MARKUP, a QUOTED-TRANSLATION (0.7.2, #17), or text-only SAFE-HTML."))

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
    (setf (%quoted e) t)))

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
    (cond ((%text-only e) (html:safe-html string))
          ((%quoted e) (make-instance 'quoted-translation :string string))
          (t (html:safe-markup string)))))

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
                                            (list "string" #'%filter-string :safe t)
                                            ;; 0.6.0 (#20)
                                            (list "replace" (%markup-replace-filter) :safe t)
                                            (list "join" (%markup-join-filter) :safe t)
                                            (list "indent" (%markup-indent-filter) :safe t))
                                      (loop for name in '("trim" "upper" "lower" "capitalize")
                                            collect (list name (%markup-keeping-filter name) :safe t))
                                      (loop for name in '("length" "count" "first" "last" "list" "reverse")
                                            collect (list name (%string-taking-filter name) :safe t))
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
