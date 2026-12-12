(in-package #:template-backend-html/tests)

;;; The html-protocol nodes emitter: a builder. The result is an html-document
;;; holding the top-level nodes; values become text nodes (html-protocol
;;; escapes them on output), safe-html values are kept as safe-html nodes.

(defparameter *list-ir*
  '(:template ()
    (:element "ul" ((:attr "class" "x"))
     (:for ("x" (:var "xs"))
           ((:element "li" () (:value (:var "x"))))))))

(deftest nodes-build-a-document
  (dolist (mode *modes*)
    (let* ((doc (render-raw *list-ir* (dict "xs" (vector "a" "<b>")) :emitter :html-nodes :mode mode))
           (ul (and (typep doc 'html:html-document) (first (html:html-document-children doc)))))
      (ok (typep doc 'html:html-document) (format nil "~S: result ~S" mode doc))
      (ok (and ul (= 1 (length (html:html-document-children doc)))))
      (ok (and ul (html:html-element-p ul) (string= "ul" (html:html-element-name ul))))
      (ok (and ul (html:html-element-p ul)
               (equal '(("class" . "x")) (html:html-element-attributes ul))))
      (let ((lis (and ul (html:html-element-p ul) (html:html-element-children ul))))
        (ok (= 2 (length lis)))
        (ok (every (lambda (li) (and (html:html-element-p li) (string= "li" (html:html-element-name li)))) lis))
        (let ((text (and (= 2 (length lis)) (first (html:html-element-children (second lis))))))
          (ok (html:html-text-p text) "a value becomes a text node")
          (ok (and (html:html-text-p text) (string= "<b>" (html:html-text-data text)))
              "text node data is the value itself, unescaped")))
      (ok (string= "<ul class=\"x\"><li>a</li><li>&lt;b&gt;</li></ul>"
                   (result-string doc))))))

(deftest nodes-safe-html-passthrough
  (dolist (mode *modes*)
    (let* ((s (html:safe-html "<em>hi</em>"))
           (doc (render-raw '(:template () (:element "p" () (:value (:var "s")) (:value (:var "s") :as :raw)))
                            (dict "s" s) :emitter :html-nodes :mode mode))
           (p (and (typep doc 'html:html-document) (first (html:html-document-children doc)))))
      (ok (and p (html:html-element-p p)
               (every #'html:safe-html-p (html:html-element-children p)))
          (format nil "~S: safe-html values stay safe-html nodes" mode))
      (ok (and doc (string= "<p><em>hi</em><em>hi</em></p>" (result-string doc)))))))

(deftest nodes-literal-text-is-markup
  ;; Literal template text is markup source: with "&" or "<" it is kept
  ;; verbatim (a safe-html node), so it is not escaped twice.
  (check-renders
   '(:template ()
     (:element "p" () (:text "a &amp; b <!-- c --> d") (:element :br ()) (:text "e")))
   (dict)
   "<p>a &amp; b <!-- c --> d<br>e</p>"
   :emitter :html-nodes)
  (dolist (mode *modes*)
    (let* ((doc (render-raw '(:template () (:element "p" () (:text "plain"))) (dict)
                            :emitter :html-nodes :mode mode))
           (p (and (typep doc 'html:html-document) (first (html:html-document-children doc)))))
      (ok (and p (html:html-element-p p)
               (html:html-text-p (first (html:html-element-children p)))
               (string= "plain" (html:html-text-data (first (html:html-element-children p)))))
          "text with neither & nor < is a text node"))))

(deftest nodes-attributes-and-capture
  (check-renders
   '(:template ()
     (:set "c" (:capture (:element "b" () (:value (:var "a")))))
     (:element "a" ((:attr "href" ((:text "/u/") (:value (:var "a") :as :attr)))
                     (:if (:var "on") ((:attr "data-on" ""))))
      (:value (:var "c"))))
   (dict "a" (hostile) "on" t)
   "<a href=\"/u/&lt;&quot;&amp;'>\" data-on=\"\"><b>&lt;\"&amp;'&gt;</b></a>"
   :emitter :html-nodes))

(deftest nodes-refuse-text-only-ir
  (ok (signals (tp:compile-template '(:template () (:text "<p>") (:value (:var "x")) (:text "</p>"))
                                    :env (trusted-env) :emitter :html-nodes)
               'tp:template-unsupported-emitter)))

(defparameter *equivalence-irs*
  `(,*list-ir*
    (:template ()
     (:element "div" ((:attr "id" (:var "a")))
      (:text "x &lt; y")
      (:value (:var "a"))
      (:element "img" ((:attr "alt" ((:value (:var "a") :as :attr)))))
      (:value (:var "s"))))
    (:template ()
     (:element "table" ()
      (:for ("x" (:var "xs"))
            ((:element "tr" ()
               (:if (:get (:var "loop") "first")
                    ((:element "th" () (:value (:var "x"))))
                    ((:element "td" () (:value (:var "x")))))))
            :else ((:element "tr" () (:text "none"))))))))

(deftest nodes-and-markup-agree
  (let ((data (dict "a" (hostile) "s" (html:safe-html "<i>&amp;</i>")
                    "xs" (vector "one" "<two>" "&three"))))
    (dolist (ir *equivalence-irs*)
      (dolist (mode *modes*)
        (let ((markup (render ir data :mode mode))
              (nodes (handler-case (render ir data :emitter :html-nodes :mode mode)
                       (error (c) (princ-to-string c)))))
          (ok (equal markup nodes)
              (format nil "~S ~S~%  markup ~S~%  nodes  ~S" mode ir markup nodes)))))))
