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

(tp:register-syntax :jinja-html 'jinja-html-syntax :extensions '("html" "htm"))
