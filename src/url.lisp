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

(defparameter +url-named-references+
  '(("colon" . #\:) ("Tab" . #\Tab) ("NewLine" . #\Newline) ("amp" . #\&)
    ("lt" . #\<) ("gt" . #\>) ("quot" . #\") ("apos" . #\') ("nbsp" . #\No-break_space))
  "Named references decoded before the scheme is read (others stay as is).")

(defun %decode-references (string)
  "STRING with numeric references (&#58; &#x3A;, ; optional) and the names in
+URL-NAMED-REFERENCES+ decoded. Only to read the scheme."
  (with-output-to-string (out)
    (let ((i 0) (n (length string)))
      (loop while (< i n)
            do (let ((c (char string i)))
                 (if (char/= c #\&)
                     (progn (write-char c out) (incf i))
                     (multiple-value-bind (decoded end) (%reference-at string (1+ i))
                       (if decoded
                           (progn (write-char decoded out) (setf i end))
                           (progn (write-char c out) (incf i))))))))))

(defun %reference-at (string start)
  "The reference after \"&\" at START: (values CHARACTER END) or NIL."
  (let ((n (length string)))
    (if (and (< start n) (char= (char string start) #\#))
        (let* ((hex-p (and (< (1+ start) n) (char-equal (char string (1+ start)) #\x)))
               (from (+ start (if hex-p 2 1)))
               (to (or (position-if-not (lambda (ch) (digit-char-p ch (if hex-p 16 10)))
                                        string :start from)
                       n)))
          (when (> to from)
            (let ((code (parse-integer string :start from :end to :radix (if hex-p 16 10))))
              (values (if (< 0 code char-code-limit) (code-char code) (code-char #xFFFD))
                      (if (and (< to n) (char= (char string to) #\;)) (1+ to) to)))))
        (let ((entry (find-if (lambda (e)
                                (let ((name (car e)))
                                  (and (<= (+ start (length name) 1) n)
                                       (string= name string :start2 start
                                                            :end2 (+ start (length name)))
                                       (char= (char string (+ start (length name))) #\;))))
                              +url-named-references+)))
          (when entry
            (values (cdr entry) (+ start (length (car entry)) 1)))))))

(defun %c0-or-space-p (c) (<= (char-code c) 32))

(defun %url-text (string)
  "STRING as a browser reads a URL: references decoded, leading and trailing
C0 controls and spaces stripped, tab / LF / CR removed."
  (let* ((s (%decode-references string))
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
(CHECK-URL). VALUE unchanged when ATTRIBUTE holds no URL."
  (flet ((check (url) (check-url url :policy policy :attribute attribute :element element)))
    (case (url-attribute-kind attribute)
      (:url (check value))
      (:srcset (%replace-urls value (%srcset-spans value) #'check))
      (:url-list (%replace-urls value (%token-spans value 0 (length value)) #'check))
      (t value))))

;;; ---- the template filter ----
;;; The :jinja-html lowering writes a URL attribute whose scheme a value may
;;; decide as (:filter "html_url" (:list PART...) KINDS ATTRIBUTE ELEMENT):
;;; PART the literal text or the value expression of each part, KINDS a
;;; string with #\l (literal) or #\d (value) per part. The parts are joined
;;; as the attribute would be (TEMPLATE-WRITE-STRING for values) and checked,
;;; unless every value part is a SAFE-URL.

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
