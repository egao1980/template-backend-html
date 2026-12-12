(in-package #:template-backend-html/tests)

;;; Milestone T2's "done when": the brief's example ("One template, two
;;; emitters") green through all three emitters: text (plain :jinja), markup
;;; and nodes (:jinja-html).

(defparameter *example* "<ul>{% for x in xs %}<li>{{x}}</li>{% endfor %}</ul>")

(defun example-data ()
  (dict "xs" (vector "a" "<b>")))

(deftest example-plain-jinja-text
  (dolist (mode *modes*)
    (let ((tp:*template-compile-mode* mode))
      (ok (equal "<ul><li>a</li><li><b></li></ul>"
                 (tp:render-template (tp:compile-template *example* :env (j:make-jinja-environment))
                                     (example-data)))
          (format nil "~S: text emitter, no escaping" mode)))))

(deftest example-structural-ir
  (ok (equal '((:element "ul" ()
                (:for ("x" (:var "xs"))
                      ((:element "li" () (:value (:var "x") :as :text))))))
             (body *example*)))
  (ok (not (tp:template-text-only-p (ir *example*)))))

(deftest example-markup
  (check-renders *example* (example-data) "<ul><li>a</li><li>&lt;b&gt;</li></ul>"
                 :emitter :html-markup))

(deftest example-nodes
  (check-renders *example* (example-data) "<ul><li>a</li><li>&lt;b&gt;</li></ul>"
                 :emitter :html-nodes)
  (dolist (mode *modes*)
    (let* ((doc (render-raw *example* (example-data) :emitter :html-nodes :mode mode))
           (ul (and (typep doc 'html:html-document) (first (html:html-document-children doc)))))
      (ok (and ul (html:html-element-p ul)
               (equal '("li" "li") (mapcar #'html:html-element-name (html:html-element-children ul))))
          (format nil "~S: one ul, two li" mode)))))

(deftest example-text-emitter-refuses-structure
  ;; The text emitter has no element events: structural IR is refused before
  ;; compiling.
  (ok (signals (tp:compile-template *example* :env (env) :emitter :text)
               'tp:template-unsupported-emitter)))

(deftest example-markup-on-plain-jinja
  ;; The markup emitter also takes plain Jinja's text-only IR: Jinja with
  ;; autoescaping.
  (dolist (mode *modes*)
    (let ((tp:*template-compile-mode* mode))
      (ok (equal "<ul><li>a</li><li>&lt;b&gt;</li></ul>"
                 (tp:render-template (tp:compile-template *example* :env (j:make-jinja-environment)
                                                                    :emitter :html-markup)
                                     (example-data)))
          (format nil "~S" mode)))))

(deftest example-deftemplate
  ;; The brief's deftemplate example with :html-markup (a :for body is a list
  ;; of ops).
  (let ((name (eval '(tp:deftemplate example-people-list (:emitter :html-markup)
                      (:element :ul ()
                                (:for ("p" (:var "people"))
                                      ((:element :li ((:attr :data-id (:get (:var "p") "id")))
                                                 (:value (:get (:var "p") "name"))))))))))
    (ok (equal "<ul><li data-id=\"1&amp;\">&lt;Ann&gt;</li></ul>"
               (tp:render-template name (dict "people" (vector (dict "id" "1&" "name" "<Ann>"))))))))
