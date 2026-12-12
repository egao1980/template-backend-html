(in-package #:template-backend-html)

;;; Markup emitters (brief: "Markup emitters"). A MARKUP-EMITTER is a
;;; TEXT-EMITTER, so RENDER-TEMPLATE passes it :STREAM and EMITTER-RESULT is
;;; the text emitter's (own string, or NIL with :stream). It takes all four
;;; events and escapes values by position:
;;;   :text  safe-html as is, else ESCAPE-TEXT
;;;   :attr  ESCAPE-ATTRIBUTE (a safe-html value's string too)
;;;   :raw   safe-html as is, else ESCAPE-TEXT (fails closed)
;;; Literal template text (EMIT-TEXT) is markup source: written as is
;;; (TEXT-EMITTER's method).
;;; EMITTER-INLINE-CODE is NIL for every event: generated code calls the GFs,
;;; as the interpreter does, so the text emitter's unescaped inline :value
;;; never runs and both compile modes write the same.
;;; XML-MARKUP-EMITTER: names as given (a keyword downcased), no void table,
;;; an element with no content is written <tag …/>.

(defclass markup-emitter (tp:text-emitter)
  ()
  (:documentation "HTML markup, values escaped by position (html-protocol)."))

(defclass xml-markup-emitter (markup-emitter)
  ((pending :initform nil :accessor %pending
            :documentation "T: \"<tag attrs\" written, its \">\" not yet."))
  (:documentation "XML markup: names as given, <tag/> for an empty element."))

(defmethod tp:emitter-events ((e markup-emitter))
  '(:begin-element :end-element :text :value))

(defmethod tp:emitter-inline-code ((e markup-emitter) event emitter-form arg-forms)
  (declare (ignore event emitter-form arg-forms))
  nil)

;;; safe-html in attribute expressions: its string (then escaped once).
(defmethod tp:template-string ((value html:safe-html))
  (html:safe-html-string value))

(defmethod tp:template-string ((value html:safe-url))
  (html:safe-url-string value))

;;; URL attributes (0.3.0, #9; url.lisp): checked here, for any front end.
(defmethod tp:emitter-attribute-value ((e markup-emitter) tag name parts)
  (or (%url-attribute-value tag name parts) (call-next-method)))

(defun %value-string (value)
  "VALUE's output string: a safe-html value's own string, else the string
the text emitter writes (the rendering template's syntax decides)."
  (if (html:safe-html-p value)
      (html:safe-html-string value)
      (with-output-to-string (s) (tp:template-write-string value s))))

(defun %string-name (name)
  "NAME as given, a symbol downcased."
  (if (symbolp name) (string-downcase (symbol-name name)) name))

(defgeneric %element-name (emitter tag)
  (:method ((e markup-emitter) tag) (html:canonical-element-name tag))
  (:method ((e xml-markup-emitter) tag) (%string-name tag)))

(defgeneric %attribute-name (emitter name)
  (:method ((e markup-emitter) name) (html:canonical-attribute-name name))
  (:method ((e xml-markup-emitter) name) (%string-name name)))

(defgeneric %finish-start-tag (emitter stream)
  (:method ((e markup-emitter) stream) (write-char #\> stream))
  (:method ((e xml-markup-emitter) stream)
    (declare (ignore stream))
    (setf (%pending e) t)))

(defun %first-attributes (attrs key)
  "ATTRS (an alist) without any attribute whose name, as KEY gives it, an
earlier one has: the first wins, as HTML parsers keep it (0.2.0, #6)."
  (let ((seen '()))
    (loop for attr in attrs
          for name = (funcall key (car attr))
          unless (member name seen :test #'string=)
            collect attr
            and do (push name seen))))

(defmethod tp:begin-element ((e markup-emitter) tag attrs)
  (let ((out (tp:text-emitter-stream e)))
    (write-char #\< out)
    (write-string (%element-name e tag) out)
    (loop for (name . value) in (%first-attributes attrs (lambda (name) (%attribute-name e name)))
          do (write-char #\Space out)
             (write-string (%attribute-name e name) out)
             (write-string "=\"" out)
             (html:escape-attribute (if (stringp value) value (tp:template-string value)) out)
             (write-char #\" out))
    (%finish-start-tag e out))
  nil)

(defmethod tp:end-element ((e markup-emitter) tag)
  (let ((name (%element-name e tag)))
    (unless (html:void-element-p name)
      (format (tp:text-emitter-stream e) "</~A>" name)))
  nil)

(defmethod tp:emit-value ((e markup-emitter) value position)
  (let ((out (tp:text-emitter-stream e)))
    (ecase position
      ((:text :raw)
       (if (html:safe-html-p value)
           (write-string (html:safe-html-string value) out)
           (html:escape-text (%value-string value) out)))
      (:attr (html:escape-attribute (%value-string value) out))))
  nil)

;;; Captures: the inherited capture emitter (a fresh instance of the same
;;; class, own string); the value is safe-html, so it is not escaped again.
(defmethod tp:emitter-capture-result ((e markup-emitter))
  (html:safe-html (or (tp:emitter-result e) "")))

;;; XML: a pending start tag gets ">" before any content, "/>" at its end.

(defun %flush-pending (e)
  (when (%pending e)
    (setf (%pending e) nil)
    (write-char #\> (tp:text-emitter-stream e))))

(defmethod tp:begin-element :before ((e xml-markup-emitter) tag attrs)
  (declare (ignore tag attrs))
  (%flush-pending e))

(defmethod tp:emit-text :before ((e xml-markup-emitter) string)
  (declare (ignore string))
  (%flush-pending e))

(defmethod tp:emit-value :before ((e xml-markup-emitter) value position)
  (declare (ignore value position))
  (%flush-pending e))

(defmethod tp:end-element ((e xml-markup-emitter) tag)
  (let ((out (tp:text-emitter-stream e)))
    (if (%pending e)
        (progn (setf (%pending e) nil)
               (write-string "/>" out))
        (format out "</~A>" (%element-name e tag))))
  nil)

(tp:register-emitter :html-markup 'markup-emitter)
(tp:register-emitter :xml-markup 'xml-markup-emitter)
