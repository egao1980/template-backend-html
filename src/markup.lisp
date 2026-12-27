(in-package #:template-backend-html)

;;; Markup emitters (brief: "Markup emitters"). A MARKUP-EMITTER is a
;;; TEXT-EMITTER, so RENDER-TEMPLATE passes it :STREAM and EMITTER-RESULT is
;;; the text emitter's (own string, or NIL with :stream). It takes all four
;;; events and escapes values by position. 0.5.0 (#13): a value is written
;;; as is only when HTML:SAFE-IN-CONTEXT-P says so for its position:
;;;   :text, :raw  context :text, else ESCAPE-TEXT (:raw fails closed)
;;;   :attr        context :attribute, else ESCAPE-ATTRIBUTE
;;;   attributes   context :attribute, else ESCAPE-ATTRIBUTE
;;; A safe value's string is HTML:SAFE-VALUE-STRING.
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

;;; Safe values in attribute expressions: their string (then escaped once).
(defmethod tp:template-string ((value html:safe-html))
  (html:safe-html-string value))

(defmethod tp:template-string ((value html:safe-url))
  (html:safe-url-string value))

(defmethod tp:template-string ((value html:safe-attribute))
  (html:safe-attribute-string value))

;;; URL attributes (0.3.0, #9; url.lisp): checked here, for any front end.
;;; 0.5.0 (#13): then attribute-safe values kept (%DYNAMIC-ATTRIBUTE-VALUE).
(defmethod tp:emitter-attribute-value ((e markup-emitter) tag name parts)
  (or (%dynamic-attribute-value tag name parts) (call-next-method)))

(defun %safe-value-p (value)
  "True for a value SAFE-VALUE-STRING reads. Picks the string reader only;
whether it is written as is is SAFE-IN-CONTEXT-P's answer."
  (typep value '(or html:safe-html html:safe-attribute html:safe-url)))

(defun %value-string (value)
  "VALUE's output string: a safe value's own string (SAFE-VALUE-STRING), else
the string the text emitter writes (the rendering template's syntax decides)."
  (if (%safe-value-p value)
      (html:safe-value-string value)
      (with-output-to-string (s) (tp:template-write-string value s))))

(defun %attribute-string (value)
  "The string of an (:attr NAME EXPR) value: a string as is, a safe value's
own string, else TEMPLATE-STRING."
  (cond ((stringp value) value)
        ((%safe-value-p value) (html:safe-value-string value))
        (t (tp:template-string value))))

(defun %write-value (value context escaper stream)
  "0.5.0 (#13): VALUE as is when safe for CONTEXT (HTML:SAFE-IN-CONTEXT-P, the
only decision), else its string through ESCAPER."
  (if (html:safe-in-context-p value context)
      (write-string (html:safe-value-string value) stream)
      (funcall escaper (%value-string value) stream)))

(defun %check-script-attribute (tag name parts)
  "0.6.0 (#19): refuse a value in an event handler, style or srcdoc
attribute (%SCRIPT-ATTRIBUTE-KIND), as :jinja-html refuses one in <script>:
TEMPLATE-RENDER-ERROR. Literal text alone passes."
  (let ((kind (%script-attribute-kind name)))
    (when (and kind (find-if (lambda (part) (member (car part) '(:value :expr))) parts))
      (error 'tp:template-render-error
             :message (format nil "A value in the ~A attribute of <~A>: no ~A escaping; ~
                                   put data in a data- attribute"
                              (%string-name name) (%string-name tag)
                              (ecase kind (:js "JavaScript") (:css "CSS") (:html "nested HTML")))))))

(defclass quoted-translation (html:safe-html) ()
  (:documentation "0.7.2 (#17): an i18n result with a raw double quote in the
translation. Its variables are escaped already, so text takes it as is and an
attribute value needs only the quotes escaped (%FOR-ATTRIBUTE)."))

(defun %for-attribute (value)
  "VALUE, a QUOTED-TRANSLATION as the SAFE-ATTRIBUTE with its double quotes escaped."
  (if (typep value 'quoted-translation)
      (html:safe-attribute
       (with-output-to-string (out)
         (loop for char across (html:safe-value-string value)
               do (if (char= char #\")
                      (write-string "&quot;" out)
                      (write-char char out)))))
      value))

(defun %attribute-safe-part-p (part)
  (and (member (car part) '(:value :expr))
       (html:safe-in-context-p (cdr part) :attribute)))

(defun %joined-attribute (parts)
  "A SAFE-ATTRIBUTE of PARTS: attribute-safe values as is, literal text and other
values' strings escaped."
  (let ((string (with-output-to-string (s)
                  (loop for (kind . x) in parts
                        do (if (eq kind :text)
                               (html:escape-attribute x s)
                               (%write-value x :attribute #'html:escape-attribute s))))))
    (tp:check-template-limit :value-size (length string))
    (html:safe-attribute string)))

(defun %dynamic-attribute-value (tag name parts)
  "0.5.0 (#13): the value of a dynamic attribute, for the markup and nodes
emitters alike. 0.6.0 (#19): none in an event handler, style or srcdoc
attribute (%CHECK-SCRIPT-ATTRIBUTE). The URL check first. One expression: the
value itself when safe for :attribute. Parts with an attribute-safe value part:
%JOINED-ATTRIBUTE. NIL: the default method's plain string."
  (%check-script-attribute tag name parts)
  (let ((parts (loop for (kind . x) in parts
                     collect (cons kind (if (eq kind :text) x (%for-attribute x))))))
    (or (%url-attribute-value tag name parts)
        (let ((first (first parts)))
          (cond ((and (eq (car first) :expr) (null (rest parts)))
                 (and (%attribute-safe-part-p first) (cdr first)))
                ((some #'%attribute-safe-part-p parts) (%joined-attribute parts))
                (t nil))))))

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
             (if (html:safe-in-context-p value :attribute)
                 (write-string (html:safe-value-string value) out)
                 (html:escape-attribute (%attribute-string value) out))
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
      ((:text :raw) (%write-value value :text #'html:escape-text out))
      (:attr (%write-value (%for-attribute value) :attribute #'html:escape-attribute out))))
  nil)

;;; Captures: the inherited capture emitter (a fresh instance of the same
;;; class, own string); the value is safe-html, so it is not escaped again.
;;; Text-only (0.5.0): escaped in an attribute value.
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
