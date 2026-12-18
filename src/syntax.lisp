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

(defmethod tp:template-value-string ((syntax jinja-html-syntax) (value html:safe-attribute))
  (html:safe-attribute-string value))

;;; 0.6.0 (#20): Python's str() of a safe value is its string, as str() of
;;; a Markup is its markup: Jinja filters that take a string (title,
;;; wordcount, …) read it, not the Lisp object.
(defmethod j:jinja-string ((value html:safe-html))
  (html:safe-html-string value))

(defmethod j:jinja-string ((value html:safe-url))
  (html:safe-url-string value))

(defmethod j:jinja-string ((value html:safe-attribute))
  (html:safe-attribute-string value))

;;; safe-html with + and ~ (0.3.0, #4): template-protocol 0.8.0's
;;; TEMPLATE-ADD / TEMPLATE-CONCAT, for any front end. As Jinja's Markup:
;;; when either side is safe the other side's string is escaped. 0.5.0
;;; (#13): HTML:MARKUP-CONCAT, markupsafe's escape, contexts intersect
;;; (safe-markup with strings stays safe-markup; a text-only side gives
;;; text-only safe-html). + takes a string or safe value on the other side
;;; only (Markup + 1 is an error in Jinja too: the default method signals);
;;; ~ takes any value (its output string). Under :jinja-html the operands of
;;; ~ are Jinja's (:filter "string" X): MAKE-JINJA-HTML-ENVIRONMENT's
;;; "string" keeps safe values, as Jinja's soft_str keeps Markup.

(defun %markup-operand (value)
  "VALUE as an HTML:MARKUP-CONCAT part: a string or a value safe for :text or
:attribute as is, anything else its output string (Python str())."
  (if (or (stringp value)
          (html:safe-in-context-p value :text)
          (html:safe-in-context-p value :attribute))
      value
      (%value-string value)))

(defun %markup-join (a b)
  "A and B joined by HTML:MARKUP-CONCAT (0.5.0, #13): a string side escaped by
markupsafe rules, the result safe where both sides are."
  (let ((result (html:markup-concat (%markup-operand a) (%markup-operand b))))
    (tp:check-template-limit :value-size (length (html:safe-value-string result)))
    result))

(defmethod tp:template-concat (syntax (a html:safe-html) b)
  (declare (ignore syntax))
  (%markup-join a b))

(defmethod tp:template-concat (syntax a (b html:safe-html))
  (declare (ignore syntax))
  (%markup-join a b))

(defmethod tp:template-concat (syntax (a html:safe-attribute) b)
  (declare (ignore syntax))
  (%markup-join a b))

(defmethod tp:template-concat (syntax a (b html:safe-attribute))
  (declare (ignore syntax))
  (%markup-join a b))

(defmethod tp:template-add (syntax (a html:safe-html) b)
  (declare (ignore syntax))
  (if (or (stringp b) (%safe-value-p b))
      (%markup-join a b)
      (call-next-method)))

(defmethod tp:template-add (syntax a (b html:safe-html))
  (declare (ignore syntax))
  (if (stringp a)
      (%markup-join a b)
      (call-next-method)))

(defun html-concat (a b)
  "Jinja's A ~ B with Markup semantics: TP:TEMPLATE-CONCAT with Python str()
for values that are not safe (0.2.0; the html_concat filter, kept for IR that
names it). 0.5.0: HTML:MARKUP-CONCAT."
  (if (or (%safe-value-p a) (%safe-value-p b))
      (%markup-join a b)
      (tp:template-concat (tp:current-template-syntax) (j:jinja-string a) (j:jinja-string b))))

(tp:register-template-filter "html_concat" #'html-concat :safe t)

;;; 0.6.0 (#21): no file extensions. A loader's syntax beats the
;;; environment's (TP:GET-TEMPLATE), so claiming "html" turned every .html
;;; template of a plain Jinja environment into :jinja-html. An environment
;;; made by MAKE-JINJA-HTML-ENVIRONMENT reads .html as :jinja-html anyway.
(tp:register-syntax :jinja-html 'jinja-html-syntax)
