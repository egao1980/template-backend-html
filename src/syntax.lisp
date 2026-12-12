(in-package #:template-backend-html)

;;; The HTML-aware Jinja mode :jinja-html (brief: "Front ends decide
;;; structure", ":jinja-html lowering"). PARSE-TEMPLATE is the Jinja parse
;;; (CALL-NEXT-METHOD: Jinja's own errors propagate unchanged), then the HTML
;;; structure pass (lowering.lisp). Value strings follow Python's str()
;;; (JINJA-STRING), since the lowering unwraps Jinja's (:filter "string" …);
;;; a safe-html value's string is its markup.

(defclass jinja-html-syntax (j:jinja-syntax)
  ()
  (:default-initargs :keyword :jinja-html)
  (:documentation "Jinja with HTML structure: tags become :element ops."))

(defmethod tp:parse-template ((syntax jinja-html-syntax) source &key name)
  (lower-template (call-next-method) name))

(defmethod tp:template-value-string ((syntax jinja-html-syntax) value)
  (j:jinja-string value))

(defmethod tp:template-value-string ((syntax jinja-html-syntax) (value html:safe-html))
  (html:safe-html-string value))

(defmethod tp:template-value-string ((syntax jinja-html-syntax) (value html:safe-url))
  (html:safe-url-string value))

;;; Jinja's ~ under :jinja-html (0.2.0, #4): the lowering writes a ~ b as
;;; (:filter "html_concat" a b). As Jinja's Markup: when either side is
;;; safe-html the other side's string is escaped and the result is safe-html;
;;; otherwise str(a) + str(b). "+" on safe-html is not handled (it needs an
;;; operator hook in template-protocol).

(defun %concat-part (value)
  (if (html:safe-html-p value) (html:safe-html-string value) (j:jinja-string value)))

(defun html-concat (a b)
  "Jinja's A ~ B with Markup semantics (the html_concat filter)."
  (let ((sa (%concat-part a)) (sb (%concat-part b)))
    (tp:check-template-limit :value-size (+ (length sa) (length sb)))
    (if (or (html:safe-html-p a) (html:safe-html-p b))
        (html:safe-html (concatenate 'string
                                     (if (html:safe-html-p a) sa (html:escape-text sa))
                                     (if (html:safe-html-p b) sb (html:escape-text sb))))
        (concatenate 'string sa sb))))

(tp:register-template-filter "html_concat" #'html-concat :safe t)

(tp:register-syntax :jinja-html 'jinja-html-syntax :extensions '("html" "htm"))
