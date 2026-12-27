(in-package #:template-backend-html)

;;; The html-protocol nodes emitter (brief: "Nodes emitter"): a builder.
;;; EMITTER-RESULT is an html-document of the top-level nodes. Attribute
;;; values are kept unescaped (the serializer escapes them once). Literal
;;; text with markup characters is kept verbatim as a safe-html node, so
;;; (serialize document) equals the markup emitter's output. Text-only IR is
;;; refused by the protocol (BUILDER-EMITTER). Captures go to a
;;; MARKUP-EMITTER (value: safe-html).

(defclass html-node-emitter (tp:builder-emitter)
  ((top :initform '() :accessor %top
        :documentation "Finished top-level nodes, last first."))
  (:documentation "Builds html-protocol nodes; the result is an html-document."))

(defun %add-node (e node)
  (let ((open (first (tp:builder-emitter-stack e))))
    (if open
        (push node (html:html-element-children open))
        (push node (%top e)))))

;;; URL attributes (0.3.0, #9; url.lisp): checked here, for any front end.
(defmethod tp:emitter-attribute-value ((e html-node-emitter) tag name parts)
  (or (%dynamic-attribute-value tag name parts) (call-next-method)))

(defmethod tp:begin-element ((e html-node-emitter) tag attrs)
  ;; 0.5.0 (#13): a value safe for :attribute stays a safe value (serialize
  ;; writes it as is); any other value becomes its string.
  (let ((element (html:make-html-element
                  tag
                  :attributes (loop for (name . value) in (%first-attributes attrs #'html:canonical-attribute-name)
                                    collect (cons (html:canonical-attribute-name name)
                                                  (if (html:safe-in-context-p value :attribute)
                                                      value
                                                      (%attribute-string value)))))))
    (%add-node e element)
    (push element (tp:builder-emitter-stack e)))
  nil)

(defmethod tp:end-element ((e html-node-emitter) tag)
  (declare (ignore tag))
  (let ((element (pop (tp:builder-emitter-stack e))))
    (setf (html:html-element-children element)
          (nreverse (html:html-element-children element))))
  nil)

(defmethod tp:emit-text ((e html-node-emitter) string)
  ;; ">" too: the serializer escapes it in a text node, the markup emitter
  ;; writes literal text as is.
  (%add-node e (if (find-if (lambda (c) (member c '(#\& #\< #\>))) string)
                   (html:safe-html string)
                   (make-instance 'html:html-text :data string)))
  nil)

(defmethod tp:emit-value ((e html-node-emitter) value position)
  ;; 0.5.0 (#13): verbatim when safe for the position's context.
  (let ((value (if (eq position :attr) (%for-attribute value) value)))
    (%add-node e (if (html:safe-in-context-p value (if (eq position :attr) :attribute :text))
                     (if (html:safe-html-p value)
                         value
                         (html:safe-html (html:safe-value-string value)))
                     (make-instance 'html:html-text :data (%value-string value)))))
  nil)

(defmethod tp:emitter-result ((e html-node-emitter))
  (html:make-html-document :children (reverse (%top e))))

(defmethod tp:emitter-capture-emitter ((e html-node-emitter))
  (make-instance 'markup-emitter))

(tp:register-emitter :html-nodes 'html-node-emitter)
