(in-package #:template-backend-html)

;;; URL attributes (0.2.0, #5). Like Go html/template: a value written into
;;; a URL attribute is checked before it is escaped. Allowed: a relative URL
;;; (no scheme) and a scheme the URL policy permits (default http, https,
;;; mailto). Anything else becomes +UNSAFE-URL+, unless the value is a
;;; trusted html-protocol SAFE-URL. SAFE-HTML is not trusted here: captures
;;; and macro output are safe-html too.
;;;
;;; The scheme is read as a browser reads it: character references decoded,
;;; leading and trailing C0 controls and spaces stripped, tab / LF / CR
;;; removed, then ALPHA *( ALPHA / DIGIT / "+" / "-" / "." ) ":" (WHATWG
;;; URL), compared case-insensitively.
;;;
;;; THE POLICY (rule rules-and-logic). A policy-protocol policy decides each
;;; scheme: request action "url", resource the scheme (lower case), context
;;; (attribute NAME) and (element NAME). Only :PERMIT allows. MAKE-URL-POLICY
;;; builds the allow-list policy; *URL-POLICY* is the default; an environment
;;; made by MAKE-JINJA-HTML-ENVIRONMENT :URL-POLICY P uses P.
;;;
;;; A refused URL signals UNSAFE-URL (SIGNAL, not an error) with a USE-VALUE
;;; restart: a handler may log it or supply the value written instead.
;;; Unhandled, +UNSAFE-URL+ is written.
;;;
;;; Which attributes hold URLs (URL-ATTRIBUTE-KIND): Go's list, after
;;; dropping a data- prefix and a namespace prefix (xlink:href is href), plus
;;; any name containing src, uri or url. srcset / imagesrcset hold
;;; comma-separated candidates, ping / archive space-separated URLs: each URL
;;; is checked.

(defparameter +unsafe-url+ "#unsafe-url"
  "The inert value written in place of a refused URL.")

(define-condition unsafe-url (condition)
  ((url :initarg :url :reader unsafe-url-url)
   (scheme :initarg :scheme :reader unsafe-url-scheme)
   (attribute :initarg :attribute :initform nil :reader unsafe-url-attribute)
   (element :initarg :element :initform nil :reader unsafe-url-element)
   (decision :initarg :decision :initform nil :reader unsafe-url-decision))
  (:report (lambda (c s)
             (format s "URL scheme ~S refused~@[ in ~A~]~@[ of <~A>~]: ~S~@[ (~A)~]"
                     (unsafe-url-scheme c) (unsafe-url-attribute c) (unsafe-url-element c)
                     (unsafe-url-url c)
                     (let ((d (unsafe-url-decision c)))
                       (and d (stack-policy:decision-feedback d))))))
  (:documentation "Signalled (not an error) when a URL attribute value has a
scheme the URL policy does not permit. Restart USE-VALUE: the value to write."))

(defun make-url-policy (&key (schemes '("http" "https" "mailto")) (name "html-url-schemes"))
  "The URL policy that permits exactly SCHEMES (strings, any case)."
  (stack-policy:make-policy
   :name name
   :default '(forbid :id "url-scheme" :feedback "scheme not in the URL policy")
   :rules (loop for scheme in schemes
                for s = (string-downcase scheme)
                collect `(permit :id ,(concatenate 'string "scheme/" s)
                                 :action "url" :resource (:exact ,s)))))

(defvar *url-policy* (make-url-policy)
  "The default URL policy: http, https, mailto.")

;;; ---- reading a URL as a browser does ----

(defun %c0-or-space-p (c) (<= (char-code c) 32))

(defun %url-text (string)
  "STRING as a browser reads a URL: character references decoded
(html-protocol, attribute rules), leading and trailing C0 controls and
spaces stripped, tab / LF / CR removed."
  (let* ((s (html:decode-character-references string :attribute t))
         (start (or (position-if-not #'%c0-or-space-p s) (length s)))
         (end (1+ (or (position-if-not #'%c0-or-space-p s :from-end t) (1- start)))))
    (remove-if (lambda (c) (member c '(#\Tab #\Newline #\Return))) (subseq s start (max start end)))))

(defun %ascii-alpha-p (c)
  (or (char<= #\a c #\z) (char<= #\A c #\Z)))

(defun %scheme-char-p (c)
  (or (%ascii-alpha-p c) (char<= #\0 c #\9) (member c '(#\+ #\- #\.))))

(defun url-scheme (url)
  "The scheme of URL (a string) in lower case, as a browser reads it, or NIL
for a relative URL."
  (let* ((text (%url-text url))
         (colon (position #\: text)))
    (when (and colon (plusp colon)
               (%ascii-alpha-p (char text 0))
               (every #'%scheme-char-p (subseq text 0 colon)))
      (string-downcase (subseq text 0 colon)))))

;;; ---- deciding ----

(defun url-decision (url &key (policy *url-policy*) attribute element)
  "(values ALLOWED-P SCHEME DECISION) for URL: a relative URL is allowed with
no decision, a scheme is decided by POLICY (only :PERMIT allows)."
  (let ((scheme (url-scheme url)))
    (if (null scheme)
        (values t nil nil)
        (let ((decision (stack-policy:evaluate-policy
                         policy
                         (list :action "url" :resource scheme
                               :context (append (and attribute
                                                     (list (list "attribute" (string-downcase attribute))))
                                                (and element
                                                     (list (list "element" (string-downcase element)))))))))
          (values (eq (stack-policy:decision-effect decision) :permit) scheme decision)))))

(defun check-url (url &key (policy *url-policy*) attribute element)
  "URL if its scheme is allowed (URL-DECISION), else signal UNSAFE-URL and
return +UNSAFE-URL+ or the USE-VALUE restart's value. A SAFE-URL value: its
string, unchecked."
  (if (html:safe-url-p url)
      (html:safe-url-string url)
      (multiple-value-bind (allowed-p scheme decision)
          (url-decision url :policy policy :attribute attribute :element element)
        (if allowed-p
            url
            (restart-case
                (progn (signal 'unsafe-url :url url :scheme scheme :attribute attribute
                                           :element element :decision decision)
                       +unsafe-url+)
              (use-value (value)
                :report "Write another value in place of the URL."
                :interactive (lambda () (list (read-line *query-io*)))
                value))))))

;;; ---- URL attributes ----

(defparameter +url-attribute-names+
  '("action" "archive" "background" "cite" "classid" "codebase" "data"
    "formaction" "href" "icon" "imagesrcset" "longdesc" "manifest" "ping"
    "poster" "profile" "src" "srcset" "usemap")
  "Attributes whose value is a URL (Go html/template's attrTypeMap).")

(defun url-attribute-kind (name)
  "How the attribute NAME (string or symbol) holds URLs: :URL, :SRCSET
(comma-separated candidates), :URL-LIST (space-separated) or NIL."
  (let* ((name (string-downcase (string name)))
         (name (if (and (> (length name) 5) (string= "data-" name :end2 5))
                   (subseq name 5)
                   name))
         (colon (position #\: name)))
    (if (and colon (string= "xmlns" (subseq name 0 colon)))
        :url
        (let ((local (if colon (subseq name (1+ colon)) name)))
          (cond ((member local '("srcset" "imagesrcset") :test #'string=) :srcset)
                ((member local '("ping" "archive") :test #'string=) :url-list)
                ((or (member local +url-attribute-names+ :test #'string=)
                     (search "src" local) (search "uri" local) (search "url" local))
                 :url))))))

(defun %script-attribute-kind (name)
  "0.6.0 (#19): the language the attribute NAME (string or symbol) holds
 code in: :JS for an event handler (on…), :CSS for style, :HTML for srcdoc,
 else NIL. A namespace prefix is dropped (xlink:onclick is onclick). There is
 no JS, CSS or nested-HTML escaping, so values are refused there as in
 <script> and <style>."
  (let* ((name (string-downcase (string name)))
         (colon (position #\: name))
         (local (if colon (subseq name (1+ colon)) name)))
    (cond ((and (> (length local) 2) (string= "on" local :end2 2)) :js)
          ((string= local "style") :css)
          ((string= local "srcdoc") :html))))

(defun %refresh-attribute-p (attribute element)
  "0.6.0 (#19): is ATTRIBUTE of ELEMENT a <meta> content, which a refresh
reads as a URL?"
  (and attribute element
       (string-equal (string attribute) "content")
       (string-equal (string element) "meta")))

(defun %refresh-url-span (value)
  "0.6.0 (#19): the (START . END) of the URL in VALUE read as a refresh
(WHATWG shared declarative refresh steps: time, ; or , or space, optional
url=, optional quotes), or NIL when VALUE is no refresh with a URL."
  (let ((end (length value))
        (i 0))
    (flet ((space-p (c) (member c '(#\Space #\Tab #\Newline #\Return #\Page))))
      (flet ((skip-space () (loop while (and (< i end) (space-p (char value i))) do (incf i))))
        (skip-space)
        (let ((time-start i))
          (loop while (and (< i end) (or (digit-char-p (char value i)) (char= (char value i) #\.)))
                do (incf i))
          (when (= i time-start)
            (return-from %refresh-url-span nil)))
        (let ((spaced (and (< i end) (space-p (char value i)))))
          (skip-space)
          (cond ((>= i end) (return-from %refresh-url-span nil))
                ((member (char value i) '(#\; #\,)) (incf i) (skip-space))
                ((not spaced) (return-from %refresh-url-span nil))))
        (let ((before-url i))
          (when (and (<= (+ i 3) end) (string-equal "url" value :start2 i :end2 (+ i 3)))
            (incf i 3)
            (skip-space)
            (if (and (< i end) (char= (char value i) #\=))
                (progn (incf i) (skip-space))
                (setf i before-url))))
        (let* ((quote-char (and (< i end) (find (char value i) "'\"")))
               (start (if quote-char (1+ i) i))
               (stop (or (and quote-char (position quote-char value :start start)) end)))
          (and (< start stop) (cons start stop)))))))

(defun %replace-urls (value spans check)
  "VALUE with each (START . END) of SPANS replaced by CHECK of that substring."
  (with-output-to-string (out)
    (let ((at 0))
      (loop for (start . end) in spans
            do (write-string value out :start at :end start)
               (write-string (funcall check (subseq value start end)) out)
               (setf at end))
      (write-string value out :start at))))

(defun %token-spans (value start end)
  "The (START . END) of each run of non-space characters in VALUE[START,END)."
  (loop with i = start
        for from = (position-if-not #'%c0-or-space-p value :start i :end end)
        while from
        collect (let ((to (or (position-if #'%c0-or-space-p value :start from :end end) end)))
                  (setf i to)
                  (cons from to))))

(defun %srcset-spans (value)
  "The URL of each comma-separated srcset candidate: its first token."
  (loop with start = 0
        for comma = (position #\, value :start start)
        for span = (first (%token-spans value start (or comma (length value))))
        when span collect span
        while comma
        do (setf start (1+ comma))))

(defun check-url-attribute (value attribute &key (policy *url-policy*) element)
  "VALUE (a string) of the attribute ATTRIBUTE with each URL it holds checked
(CHECK-URL). VALUE unchanged when ATTRIBUTE holds no URL. 0.6.0 (#19): the
content of a <meta> (ELEMENT \"meta\") holds the URL of a refresh."
  (flet ((check (url) (check-url url :policy policy :attribute attribute :element element)))
    (case (or (url-attribute-kind attribute)
              (and (%refresh-attribute-p attribute element) :refresh))
      (:url (check value))
      (:srcset (%replace-urls value (%srcset-spans value) #'check))
      (:url-list (%replace-urls value (%token-spans value 0 (length value)) #'check))
      (:refresh (let ((span (%refresh-url-span value)))
                  (if span (%replace-urls value (list span) #'check) value)))
      (t value))))

;;; ---- the template filter and the emitters ----
;;; (:filter "html_url" (:list PART...) KINDS ATTRIBUTE ELEMENT): PART the
;;; literal text or the value of each part, KINDS a string with #\l
;;; (literal) or #\d (value) per part. The parts are joined as the attribute
;;; would be (TEMPLATE-WRITE-STRING for values) and checked, unless every
;;; value part is a SAFE-URL.
;;;
;;; 0.3.0 (#9): the markup and nodes emitters call it from
;;; TP:EMITTER-ATTRIBUTE-VALUE (%URL-ATTRIBUTE-VALUE), so every front end
;;; (:jinja-html, Lisp syntax, hand-written IR) gets the check, through the
;;; rendering environment's "html_url" (its :URL-POLICY). The :jinja-html
;;; lowering no longer writes the filter: a value is checked once.

(defun url-filter (&optional policy)
  "The \"html_url\" filter function for POLICY (NIL: *URL-POLICY* when called)."
  (lambda (parts kinds attribute &optional element)
    (let* ((parts (coerce parts 'list))
           (trusted (loop for part in parts
                          for kind across kinds
                          always (or (char= kind #\l) (html:safe-url-p part))))
           (value (with-output-to-string (s)
                    (loop for part in parts
                          for kind across kinds
                          do (cond ((char= kind #\l) (write-string part s))
                                   ((html:safe-url-p part) (write-string (html:safe-url-string part) s))
                                   (t (tp:template-write-string part s)))))))
      (if trusted
          value
          (check-url-attribute value attribute :policy (or policy *url-policy*)
                                               :element (and element (not (eq element :null)) element))))))

(tp:register-template-filter "html_url" (url-filter) :safe t)

;;; A literal prefix that already holds a colon (the template's own scheme)
;;; or a character no scheme has ("/u/{{ id }}", "#{{ a }}", "?q={{ q }}")
;;; settles the scheme, as in Go html/template. srcset and URL lists: any
;;; value part is checked.

(defun %scheme-settled-p (text)
  "Does the literal TEXT before the first value of a URL settle its scheme?"
  (let ((text (remove-if (lambda (c) (member c '(#\Tab #\Newline #\Return)))
                         (string-left-trim (loop for i from 0 to 32 collect (code-char i))
                                           text))))
    (and (plusp (length text))
         (or (not (%ascii-alpha-p (char text 0)))
             (find-if-not #'%scheme-char-p text)))))

(defun %url-attribute-value (tag name parts)
  "PARTS (TP:EMITTER-ATTRIBUTE-VALUE's) of the attribute NAME of TAG,
checked by the environment's html_url filter when a value may decide a URL
in it; NIL when there is nothing to check. 0.6.0 (#19): also a <meta>
content (a refresh's URL). 0.7.1 (#14): with an attribute-safe value among PARTS
the check reads the attribute as the browser will, references decoded; what
passes unchanged is written as it is, not escaped again."
  (let ((kind (or (url-attribute-kind name)
                  (%refresh-attribute-p name tag))))
    (when (and kind
               (find-if (lambda (part) (member (car part) '(:value :expr))) parts)
               (not (and (eq kind :url)
                         (eq (car (first parts)) :text)
                         (%scheme-settled-p (cdr (first parts))))))
      (labels ((name-string (x) (if (symbolp x) (string-downcase (symbol-name x)) (string x)))
               (check (parts)
                 (funcall (or (tp:find-template-filter "html_url") (url-filter))
                          (map 'vector #'cdr parts)
                          (map 'string (lambda (part) (if (eq (car part) :text) #\l #\d)) parts)
                          (name-string name)
                          (name-string tag))))
        (if (some #'%attribute-safe-part-p parts)
            (let* ((markup (%joined-attribute parts))
                   (text (html:decode-character-references (html:safe-value-string markup)
                                                           :attribute t))
                   (checked (check (list (cons :value text)))))
              (if (equal checked text) markup checked))
            (check parts))))))
