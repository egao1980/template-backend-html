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

(defun make-jinja-html-environment (&rest args &key filters &allow-other-keys)
  "MAKE-JINJA-ENVIRONMENT with :syntax :jinja-html, :emitter :html-markup and
the HTML filters (safe, escape, e, tojson). ARGS override these."
  (apply #'j:make-jinja-environment
         :filters (append (list (list "safe" #'%filter-safe :safe t)
                                (list "escape" #'%filter-escape :safe t)
                                (list "e" #'%filter-escape :safe t)
                                (list "tojson" #'%filter-tojson :safe t))
                          filters)
         (append args (list :syntax :jinja-html :emitter :html-markup))))
