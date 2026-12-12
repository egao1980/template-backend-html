(in-package #:template-backend-html/tests)

;;; The markup emitter on IR (brief: "The emitter protocol"): literal text is
;;; written as is, values are escaped by position.

(deftest markup-escapes-by-position
  (check-renders
   '(:template ()
     (:element "p" ((:attr "title" ((:text "t:") (:value (:var "a") :as :attr))))
      (:text "a &amp; b ")
      (:value (:var "a"))
      (:text "|")
      (:value (:var "a") :as :text)
      (:text "|")
      (:value (:var "a") :as :attr)
      (:text "|")
      (:value (:var "a") :as :raw)))
   (dict "a" (hostile))
   "<p title=\"t:&lt;&quot;&amp;'>\">a &amp; b &lt;\"&amp;'&gt;|&lt;\"&amp;'&gt;|&lt;&quot;&amp;'>|&lt;\"&amp;'&gt;</p>"))

(deftest markup-attribute-expression
  (check-renders
   '(:template () (:element "a" ((:attr "href" (:var "u")) (:attr "id" "x"))))
   (dict "u" "/q?a=1&b=\"2\"")
   "<a href=\"/q?a=1&amp;b=&quot;2&quot;\" id=\"x\"></a>"))

(deftest markup-safe-html
  ;; safe-html is written as is at :text and :raw, escaped in attributes.
  (check-renders
   '(:template ()
     (:element "div" ((:attr "data-s" (:var "s")))
      (:value (:var "s"))
      (:value (:var "s") :as :raw)
      (:value (:var "s") :as :attr)))
   (dict "s" (html:safe-html "<b>x&amp;</b>"))
   "<div data-s=\"&lt;b>x&amp;amp;&lt;/b>\"><b>x&amp;</b><b>x&amp;</b>&lt;b>x&amp;amp;&lt;/b></div>"))

(deftest markup-names
  (check-renders
   '(:template ()
     (:element :div ((:attr :data-x "1") (:attr "CLASS" "c")))
     (:element "svg" ((:attr "viewbox" "0 0 1 1"))
      (:element "LinearGradient" ())))
   (dict)
   "<div data-x=\"1\" class=\"c\"></div><svg viewBox=\"0 0 1 1\"><linearGradient></linearGradient></svg>"))

(deftest markup-void-elements
  (check-renders
   '(:template ()
     (:element "p" () (:text "a") (:element :br ()) (:text "b"))
     (:element "img" ((:attr "src" "a.png") (:attr "alt" "")))
     (:element "input" ((:attr "disabled" ""))))
   (dict)
   "<p>a<br>b</p><img src=\"a.png\" alt=\"\"><input disabled=\"\">"))

(deftest markup-conditional-attributes
  (let ((ir '(:template ()
              (:element "input" ((:attr "type" "checkbox")
                                 (:if (:var "on") ((:attr "checked" ""))
                                  ((:attr "data-off" "1"))))))))
    (check-renders ir (dict "on" t) "<input type=\"checkbox\" checked=\"\">")
    (check-renders ir (dict "on" nil) "<input type=\"checkbox\" data-off=\"1\">")))

(deftest markup-text-only-ir
  ;; Text-only IR (plain Jinja) is accepted: literal text as is, values escaped.
  (check-renders
   '(:template () (:text "<ul><li>") (:value (:var "a")) (:text "</li></ul>"))
   (dict "a" (hostile))
   "<ul><li>&lt;\"&amp;'&gt;</li></ul>"))

(deftest markup-loop
  (check-renders
   '(:template ()
     (:element "ul" ()
      (:for ("x" (:var "xs"))
            ((:element "li" ((:attr "data-i" ((:value (:get (:var "loop") "index") :as :attr))))
               (:value (:var "x")))))))
   (dict "xs" (vector "a" "<b>"))
   "<ul><li data-i=\"1\">a</li><li data-i=\"2\">&lt;b&gt;</li></ul>"))

(defvar *captured* nil "The value of a capture, seen from (:lisp …).")

(deftest markup-capture-is-safe
  ;; A capture made under the markup emitter is a safe-html value: written
  ;; once, never escaped again.
  (check-renders
   '(:template ()
     (:set "c" (:capture (:element "b" () (:value (:var "a")))))
     (:element "p" () (:value (:var "c")) (:value (:var "c"))))
   (dict "a" "<i>")
   "<p><b>&lt;i&gt;</b><b>&lt;i&gt;</b></p>")
  (dolist (mode *modes*)
    (setf *captured* nil)
    (tp:render-template
     (let ((tp:*template-compile-mode* mode))
       (tp:compile-template
        '(:template ()
          (:set "c" (:capture (:element "b" () (:text "x"))))
          (:value (:lisp (progn (setf *captured* (tp:template-variable "c")) ""))))
        :env (trusted-env) :emitter :html-markup))
     (dict))
    (ok (html:safe-html-p *captured*) (format nil "~S: capture value ~S" mode *captured*))
    (ok (and (html:safe-html-p *captured*)
             (string= "<b>x</b>" (html:safe-html-string *captured*))))))

(deftest markup-stream
  (dolist (mode *modes*)
    (let* ((template (let ((tp:*template-compile-mode* mode))
                       (tp:compile-template '(:template () (:element "p" () (:value (:var "a"))))
                                            :env (trusted-env) :emitter :html-markup)))
           (result :unset)
           (out (with-output-to-string (s)
                  (setf result (tp:render-template template (dict "a" "<") :stream s)))))
      (ok (null result) "with :stream the result is NIL")
      (ok (string= "<p>&lt;</p>" out)))))

(deftest xml-markup
  (check-renders
   '(:template ()
     (:element "svg" ((:attr "viewBox" "0 0 1 1"))
      (:element "path" ((:attr "d" "M0 0")))
      (:element "g" () (:value (:var "a"))))
     (:element :br ()))
   (dict "a" "<&>")
   "<svg viewBox=\"0 0 1 1\"><path d=\"M0 0\"/><g>&lt;&amp;&gt;</g></svg><br/>"
   :emitter :xml-markup))
