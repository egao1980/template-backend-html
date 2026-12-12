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
  ;; 0.3.0 (#2): the Jinja parse's text map gives merged text its positions.
  (multiple-value-bind (ir text-map) (call-next-method)
    (lower-template ir name text-map)))

(defmethod tp:template-value-string ((syntax jinja-html-syntax) value)
  (j:jinja-string value))

(defmethod tp:template-value-string ((syntax jinja-html-syntax) (value html:safe-html))
  (html:safe-html-string value))

(defmethod tp:template-value-string ((syntax jinja-html-syntax) (value html:safe-url))
  (html:safe-url-string value))

;;; safe-html with + and ~ (0.3.0, #4): template-protocol 0.8.0's
;;; TEMPLATE-ADD / TEMPLATE-CONCAT, for any front end. As Jinja's Markup:
;;; when either side is safe-html the other side's string is escaped and the
;;; result is safe-html. + takes a string or safe-html on the other side only
;;; (Markup + 1 is an error in Jinja too: the default method signals); ~
;;; takes any value (its output string). Under :jinja-html the operands of ~
;;; are Jinja's (:filter "string" X): MAKE-JINJA-HTML-ENVIRONMENT's "string"
;;; keeps safe-html, as Jinja's soft_str keeps Markup.

(defun %markup-part (value)
  (if (html:safe-html-p value)
      (html:safe-html-string value)
      (html:escape-text (%value-string value))))

(defun %markup-join (a b)
  "A and B joined as markup (the side that is not safe-html escaped)."
  (let ((sa (%markup-part a)) (sb (%markup-part b)))
    (tp:check-template-limit :value-size (+ (length sa) (length sb)))
    (html:safe-html (concatenate 'string sa sb))))

(defmethod tp:template-concat ((a html:safe-html) b)
  (%markup-join a b))

(defmethod tp:template-concat (a (b html:safe-html))
  (%markup-join a b))

(defmethod tp:template-add ((a html:safe-html) b)
  (if (or (stringp b) (html:safe-html-p b))
      (%markup-join a b)
      (call-next-method)))

(defmethod tp:template-add (a (b html:safe-html))
  (if (stringp a)
      (%markup-join a b)
      (call-next-method)))

(defun html-concat (a b)
  "Jinja's A ~ B with Markup semantics: TP:TEMPLATE-CONCAT with Python str()
for values that are not safe-html (0.2.0; the html_concat filter, kept for
IR that names it)."
  (if (or (html:safe-html-p a) (html:safe-html-p b))
      (%markup-join a b)
      (tp:template-concat (j:jinja-string a) (j:jinja-string b))))

(tp:register-template-filter "html_concat" #'html-concat :safe t)

(tp:register-syntax :jinja-html 'jinja-html-syntax :extensions '("html" "htm"))
