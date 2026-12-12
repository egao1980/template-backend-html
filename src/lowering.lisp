(in-package #:template-backend-html)

;;; The :jinja-html structure pass (brief: ":jinja-html lowering"): Jinja's
;;; IR in, structural IR out. Every op list (body, macro bodies, :if
;;; branches, :for body and :else, :let, :block, caller bodies, :capture) is
;;; rebuilt on its own.
;;;
;;; Input. An op list becomes one vector of ITEMS: a (:text S) op gives one
;;; item per character of S, every other op one item (the op itself), with a
;;; parallel vector of (LINE . COLUMN) positions. A recursive-descent reader
;;; then reads HTML over the items: op boundaries need no state of their own
;;; (a tag name simply ends at an op item), and an element must close inside
;;; the op list that opened it because each list is a separate input.
;;;
;;; Template text is never READ or interned: names stay strings.
;;; Errors: TEMPLATE-SYNTAX-ERROR with the template's name, line and column.
;;; Known limit: text the Jinja parser merged across a comment, a raw block
;;; or whitespace control keeps the position of its first character, so
;;; positions after the merge point inside that text drift.

(defvar *template-name* nil "PARSE-TEMPLATE's :name, for errors.")

(defvar *open-elements* '()
  "The elements open around the op list being read, innermost first, each
(NAME LINE COLUMN): an end tag that closes one of them is named in its error.")

(defvar *in-block* nil
  "True while a nested op list (a block, macro, call or capture body) is read.")

(defun %fail (position control &rest args)
  (error 'tp:template-syntax-error
         :name *template-name*
         :line (car position) :column (cdr position)
         :message (apply #'format nil control args)))

(defun %split-at (op)
  "(values CORE AT): OP without its trailing (:at LINE COLUMN), and that form."
  (let ((tail (car (last op))))
    (if (and (consp tail) (eq (car tail) :at))
        (values (butlast op) tail)
        (values op nil))))

(defun %at-position (at)
  (and at (cons (second at) (third at))))

(defun %with-at (form at)
  (if at (append form (list at)) form))

;;; ---- input ----

(defstruct (input (:constructor %make-input (items positions)))
  (items #() :type simple-vector)
  (positions #() :type simple-vector)
  (index 0 :type fixnum))

(defun %input (ops)
  "The item input of the op list OPS."
  (let ((items (make-array 16 :adjustable t :fill-pointer 0))
        (positions (make-array 16 :adjustable t :fill-pointer 0))
        (last '(1 . 1)))
    (dolist (op ops)
      (multiple-value-bind (core at) (%split-at op)
        (let ((position (or (%at-position at) last)))
          (cond ((eq (car op) :at))
                ((eq (car core) :text)
                 (let ((line (car position)) (column (cdr position)))
                   (loop for ch across (second core)
                         do (vector-push-extend ch items)
                            (vector-push-extend (setf last (cons line column)) positions)
                            (if (char= ch #\Newline)
                                (setf line (1+ line) column 1)
                                (incf column)))))
                (t (vector-push-extend op items)
                   (vector-push-extend (setf last position) positions))))))
    (%make-input (coerce items 'simple-vector) (coerce positions 'simple-vector))))

(defun %eof-p (in)
  (>= (input-index in) (length (input-items in))))

(defun %peek (in &optional (offset 0))
  "The item OFFSET items ahead, or NIL at the end."
  (let ((i (+ (input-index in) offset)))
    (and (< i (length (input-items in))) (svref (input-items in) i))))

(defun %peek-char (in &optional (offset 0))
  "The character OFFSET items ahead, or NIL (an op item or the end)."
  (let ((item (%peek in offset)))
    (and (characterp item) item)))

(defun %position (in &optional (offset 0))
  "The position of the item OFFSET ahead; at the end, the last item's."
  (let ((positions (input-positions in)))
    (if (zerop (length positions))
        '(1 . 1)
        (svref positions (min (+ (input-index in) offset) (1- (length positions)))))))

(defun %next (in)
  (prog1 (%peek in) (incf (input-index in))))

(defun %looking-at (in string)
  "Do the next characters spell STRING (case-insensitive)?"
  (loop for k from 0 below (length string)
        always (let ((c (%peek-char in k)))
                 (and c (char-equal c (char string k))))))

(defun %space-p (c)
  (member c '(#\Space #\Tab #\Newline #\Return #\Page)))

(defun %skip-space (in)
  (loop while (let ((c (%peek-char in))) (and c (%space-p c)))
        do (%next in)))

(defun %op-p (item) (consp item))

(defun %op-head (item) (and (consp item) (car item)))

(defun %op-kind (op)
  "How errors name OP: a value or a block tag."
  (if (member (car op) '(:value :call)) "{{ }}" "a block tag"))

;;; ---- text buffer ----

(defstruct (buffer (:constructor %make-buffer ()))
  (stream (make-string-output-stream))
  (position nil)
  (ops '()))

(defun %buffer-char (buffer char position)
  (unless (buffer-position buffer)
    (setf (buffer-position buffer) position))
  (write-char char (buffer-stream buffer)))

(defun %flush (buffer)
  "Move pending literal text into the buffer's ops (no empty :text)."
  (let ((position (buffer-position buffer)))
    (when position
      (push `(:text ,(get-output-stream-string (buffer-stream buffer))
                    (:at ,(car position) ,(cdr position)))
            (buffer-ops buffer))
      (setf (buffer-position buffer) nil))))

(defun %emit (buffer op)
  (%flush buffer)
  (push op (buffer-ops buffer)))

(defun %result (buffer)
  (%flush buffer)
  (reverse (buffer-ops buffer)))

;;; ---- entry ----

(defun lower-template (ir name)
  "The structural IR of the Jinja IR IR; NAME for errors."
  (let ((*template-name* name)
        (*open-elements* '()))
    (destructuring-bind (head header &rest body) ir
      (let ((header (copy-list header)))
        (setf (getf header :syntax) :jinja-html)
        (when (getf header :macros)
          (setf (getf header :macros)
                (loop for (macro-name params . macro-body) in (getf header :macros)
                      collect (list* macro-name params (lower-ops macro-body t)))))
        `(,head ,header ,@(lower-ops body nil))))))

(defun lower-ops (ops in-block-p)
  "OPS (a Jinja op list) read as HTML. IN-BLOCK-P: a nested op list; the
elements open around it stay visible for errors."
  (let ((in (%input ops))
        (*in-block* in-block-p))
    (if in-block-p
        (%content in nil)
        (let ((*open-elements* '()))
          (%content in nil)))))

;;; ---- content ----

(defun %content (in open)
  "Read content up to the end tag of OPEN ((NAME LINE COLUMN), consumed), or
to the end of the input (OPEN NIL). The child ops."
  (let ((buffer (%make-buffer)))
    (loop
      (let ((item (%peek in)))
        (cond
          ((null item)
           (when open
             (destructuring-bind (name line column) open
               (%fail (cons line column)
                      "<~A> opened at line ~D is not closed~:[~; inside the same block~]"
                      name line *in-block*)))
           (return (%result buffer)))
          ((%op-p item)
           (%next in)
           (%emit buffer (%lower-content-op item)))
          ((and (char= item #\<) (eql (%peek-char in 1) #\!))
           (%markup-declaration in buffer))
          ((and (char= item #\<) (eql (%peek-char in 1) #\/)
                (let ((c (%peek-char in 2))) (and c (alpha-char-p c))))
           (when (%end-tag in open)
             (return (%result buffer))))
          ((and (char= item #\<) (let ((c (%peek-char in 1))) (and c (alpha-char-p c))))
           (%flush buffer)
           (%emit buffer (%element in)))
          (t
           (%buffer-char buffer item (%position in))
           (%next in)))))))

(defun %markup-declaration (in buffer)
  "<!-- … -->, <![CDATA[ … ]]> or <! … >: literal text."
  (let ((start (%position in))
        (terminator (cond ((%looking-at in "<!--") "-->")
                          ((%looking-at in "<![CDATA[") "]]>")
                          (t ">"))))
    (%buffer-char buffer (%next in) start)
    (loop
      (let ((item (%peek in)))
        (cond ((null item)
               (%fail start "Unterminated ~A" (if (string= terminator "-->")
                                                  "comment"
                                                  "markup declaration")))
              ((%op-p item)
               (%fail (%position in) "~A inside a comment or markup declaration"
                      (%op-kind item)))
              ((%looking-at in terminator)
               (loop repeat (length terminator)
                     do (%buffer-char buffer (%next in) start))
               (return))
              (t (%buffer-char buffer (%next in) start)))))))

(defun %read-name (in)
  "Characters up to a space, \"/\", \">\", \"=\", an op item or the end."
  (with-output-to-string (s)
    (loop for c = (%peek-char in)
          while (and c (not (%space-p c)) (not (member c '(#\/ #\> #\=))))
          do (write-char (%next in) s))))

(defun %end-tag (in open)
  "Read an end tag. True when it closes OPEN; otherwise signal."
  (let ((start (%position in)))
    (%next in) (%next in)
    (let ((name (%read-name in)))
      (%skip-space in)
      (let ((item (%peek in)))
        (cond ((null item) (%fail start "Unterminated end tag </~A" name))
              ((%op-p item) (%fail (%position in) "~A inside the end tag </~A>"
                                   (%op-kind item) name))
              ((char/= item #\>) (%fail (%position in) "Malformed end tag </~A" name))))
      (%next in)
      (let ((canonical (html:canonical-element-name name)))
        (cond
          ((html:void-element-p canonical)
           (%fail start "End tag </~A> of the void element <~A>" name canonical))
          ((null open)
           (let ((outer (find canonical *open-elements* :key #'first :test #'string-equal)))
             (if outer
                 (destructuring-bind (outer-name line column) outer
                   (%fail (cons line column)
                          "End tag </~A> closes <~A> (line ~D), opened outside this block"
                          name outer-name line))
                 (%fail start "End tag </~A> with no open element" name))))
          ((string-equal canonical (first open)) t)
          (t (destructuring-bind (open-name line column) open
               (%fail (cons line column)
                      "End tag </~A> does not match <~A> opened at line ~D"
                      name open-name line))))))))

;;; ---- elements ----

(defun %element (in)
  "Read an element from its \"<\". The :element op."
  (let* ((start (%position in))
         (at `(:at ,(car start) ,(cdr start))))
    (%next in)
    (let ((name (html:canonical-element-name (%read-name in))))
      (multiple-value-bind (attrs self-closing-p) (%attributes in t name start)
        (cond
          ((or self-closing-p (html:void-element-p name))
           `(:element ,name ,attrs ,at))
          ((html:opaque-text-element-p name)
           `(:element ,name ,attrs ,@(%opaque-content in name start) ,at))
          (t
           (let* ((open (list name (car start) (cdr start)))
                  (children (let ((*open-elements* (cons open *open-elements*)))
                              (%content in open))))
             `(:element ,name ,attrs ,@children ,at))))))))

(defun %opaque-content (in name start)
  "<script> / <style> content up to its end tag (consumed): one :text or none."
  (let ((buffer (%make-buffer))
        (end (concatenate 'string "</" name)))
    (loop
      (let ((item (%peek in)))
        (cond ((null item)
               (%fail start "<~A> opened at line ~D is not closed" name (car start)))
              ((%op-p item)
               (%fail (%position in)
                      "~A inside <~A>: put data in a data- attribute" (%op-kind item) name))
              ((and (%looking-at in end)
                    (let ((c (%peek-char in (length end))))
                      (or (null c) (%space-p c) (member c '(#\/ #\>)))))
               (loop repeat (length end) do (%next in))
               (loop for c = (%peek in)
                     do (cond ((null c)
                               (%fail start "Unterminated end tag </~A" name))
                              ((%op-p c)
                               (%fail (%position in) "~A inside the end tag </~A>"
                                      (%op-kind c) name))
                              ((char= c #\>) (%next in) (return))
                              (t (%next in))))
               (return (%result buffer)))
              (t (%buffer-char buffer item (%position in))
                 (%next in)))))))

;;; ---- attributes ----

(defun %attributes (in top-p name start)
  "Read attributes. TOP-P: a start tag (ends at \">\" or \"/>\"), else an if
branch between attributes (ends with its input). (values ATTRS SELF-CLOSING-P)."
  (let ((attrs '()))
    (loop
      (%skip-space in)
      (let ((item (%peek in)))
        (cond
          ((null item)
           (if top-p
               (%fail start "Unterminated tag <~A" name)
               (return (values (nreverse attrs) nil))))
          ((%op-p item)
           (%next in)
           (push (%attribute-op item name) attrs))
          ((char= item #\>)
           (unless top-p
             (%fail (%position in) "An if between attributes of <~A> may hold only whole attributes" name))
           (%next in)
           (return (values (nreverse attrs) nil)))
          ((and (char= item #\/) (eql (%peek-char in 1) #\>))
           (unless top-p
             (%fail (%position in) "An if between attributes of <~A> may hold only whole attributes" name))
           (%next in) (%next in)
           (return (values (nreverse attrs) t)))
          ((member item '(#\/ #\= #\" #\' #\<))
           (%fail (%position in) "Malformed tag <~A>: unexpected ~S" name (string item)))
          (t (push (%attribute in name start) attrs)))))))

(defun %attribute-op (op name)
  "An op between attributes: an if holding whole attributes, else an error."
  (multiple-value-bind (core at) (%split-at op)
    (case (car core)
      (:if (destructuring-bind (test then &optional (else nil else-p)) (rest core)
             (let ((position (or (%at-position at) '(1 . 1))))
               (flet ((branch (ops)
                        (%attributes (%input ops) nil name position)))
                 (%with-at `(:if ,(%lower-expr test) ,(branch then)
                                 ,@(and else-p (list (branch else))))
                           at)))))
      ((:value :call)
       (%fail (or (%at-position at) '(1 . 1))
              "{{ }} inside the tag <~A> outside a quoted attribute value" name))
      (t (%fail (or (%at-position at) '(1 . 1))
                "Only if blocks may stand between the attributes of <~A>" name)))))

(defun %attribute (in name start)
  "One attribute: (:attr NAME VALUE)."
  (let ((attr-name (html:canonical-attribute-name (%read-name in))))
    (%skip-space in)
    (if (not (eql (%peek-char in) #\=))
        `(:attr ,attr-name "")
        (progn
          (%next in)
          (%skip-space in)
          (let ((item (%peek in)))
            (cond
              ((null item) (%fail start "Unterminated tag <~A" name))
              ((%op-p item)
               (%fail (%position in) "~A in the unquoted value of ~A in <~A>"
                      (%op-kind item) attr-name name))
              ((member item '(#\" #\'))
               `(:attr ,attr-name ,(%url-attribute-value attr-name name (%quoted-value in attr-name name))))
              ((char= item #\>)
               (%fail (%position in) "Missing value of ~A in <~A>" attr-name name))
              (t `(:attr ,attr-name ,(%unquoted-value in attr-name name)))))))))

(defun %attribute-part (op)
  "OP inside a quoted attribute value as a (:value EXPR :as :attr) part, or
NIL. {{ m() }} (Jinja's (:call NAME ARGS), no caller) is the macro's output
as a value, (:call-expr NAME ARGS) (0.2.0, #3)."
  (multiple-value-bind (core at) (%split-at op)
    (case (car core)
      (:value (%with-at `(:value ,(%unwrap-value (second core)) :as :attr) at))
      (:call (destructuring-bind (name args &rest options) (rest core)
               (unless options
                 (%with-at `(:value (:call-expr ,(%lower-expr name) ,(%lower-expr args)) :as :attr)
                           at)))))))

(defun %quoted-value (in attr-name name)
  "A quoted value: a string, or a list of :text / :value parts."
  (let* ((start (%position in))
         (quote-char (%next in))
         (parts '())
         (text (make-string-output-stream))
         (text-p nil))
    (flet ((flush ()
             (when text-p
               (push `(:text ,(get-output-stream-string text)) parts)
               (setf text-p nil))))
      (loop
        (let ((item (%peek in)))
          (cond
            ((null item)
             (%fail start "Unterminated value of ~A in <~A>" attr-name name))
            ((%op-p item)
             (let ((value (%attribute-part item)))
               (if value
                   (progn (flush)
                     (push value parts)
                     (%next in))
                   (%fail (%position in) "~A inside the value of ~A in <~A>"
                          (%op-kind item) attr-name name))))
            ((char= item quote-char)
             (%next in)
             (flush)
             (return (cond ((null parts) "")
                           ((and (null (rest parts)) (eq (car (first parts)) :text))
                            (second (first parts)))
                           (t (nreverse parts)))))
            ((char= item #\&)
             (setf text-p t)
             (write-string (%character-reference in) text))
            (t (setf text-p t)
               (write-char (%next in) text))))))))

;;; URL attributes (0.2.0, #5; url.lisp): a quoted value whose scheme a value
;;; part may decide goes through the html_url filter. A literal prefix that
;;; already holds a colon (the template's own scheme) or a character no
;;; scheme has ("/u/{{ id }}", "#{{ a }}", "?q={{ q }}") settles it, as in
;;; Go html/template. srcset and URL lists: any value part.

(defun %scheme-settled-p (parts)
  "Does the literal text before the first value part of PARTS settle the
URL's scheme?"
  (let ((first (first parts)))
    (and (eq (car first) :text)
         (let* ((text (remove-if (lambda (c) (member c '(#\Tab #\Newline #\Return)))
                                 (string-left-trim
                                  (loop for i from 0 to 32 collect (code-char i))
                                  (second first)))))
           (and (plusp (length text))
                (or (not (%ascii-alpha-p (char text 0)))
                    (find-if-not #'%scheme-char-p text)))))))

(defun %url-attribute-value (attr-name element value)
  "VALUE (a quoted value) of ATTR-NAME in ELEMENT, as an html_url filter call
when a value part may decide a URL's scheme."
  (let ((kind (url-attribute-kind attr-name)))
    (if (or (null kind)
            (not (consp value))
            (notany (lambda (part) (eq (car part) :value)) value)
            (and (eq kind :url) (%scheme-settled-p value)))
        value
        (let ((at (some (lambda (part) (nth-value 1 (%split-at part))) value)))
          (%with-at `(:filter "html_url"
                              (:list ,@(mapcar (lambda (part) (second (%split-at part))) value))
                              ,(map 'string (lambda (part) (if (eq (car part) :text) #\l #\d)) value)
                              ,attr-name ,element)
                    at)))))

(defun %unquoted-value (in attr-name name)
  (with-output-to-string (s)
    (loop
      (let ((item (%peek in)))
        (cond ((null item) (return))
              ((%op-p item)
               (%fail (%position in) "~A in the unquoted value of ~A in <~A>"
                      (%op-kind item) attr-name name))
              ((or (%space-p item) (char= item #\>)) (return))
              ((char= item #\&) (write-string (%character-reference in) s))
              (t (write-char (%next in) s)))))))

(defparameter *named-references*
  `(("amp" . "&") ("lt" . "<") ("gt" . ">") ("quot" . "\"") ("apos" . "'")
    ("nbsp" . ,(string (code-char 160))))
  "The named character references decoded in literal attribute text.")

(defun %character-reference (in)
  "At \"&\" in literal attribute text: the decoded reference (consumed), or
\"&\" alone when no reference follows (?a=1&b=2)."
  (let ((start (%position in)))
    (flet ((run (offset predicate)
             (loop for k from offset
                   for c = (%peek-char in k)
                   while (and c (funcall predicate c))
                   finally (return k))))
      (cond
        ((eql (%peek-char in 1) #\#)
         (let* ((hex-p (member (%peek-char in 2) '(#\x #\X)))
                (from (if hex-p 3 2))
                (to (run from (lambda (c) (digit-char-p c (if hex-p 16 10))))))
           (unless (and (> to from) (eql (%peek-char in to) #\;))
             (%fail start "Malformed character reference in an attribute value"))
           (let ((code (parse-integer (coerce (loop for k from from below to
                                                    collect (%peek-char in k))
                                              'string)
                                      :radix (if hex-p 16 10))))
             (unless (and (< 0 code #x110000) (not (<= #xD800 code #xDFFF)))
               (%fail start "Character reference &#~:[~D~;x~X~]; out of range" hex-p code))
             (loop repeat (1+ to) do (%next in))
             (string (code-char code)))))
        (t
         (let ((to (run 1 #'alphanumericp)))
           (if (and (> to 1) (eql (%peek-char in to) #\;))
               (let* ((reference (coerce (loop for k from 1 below to collect (%peek-char in k))
                                         'string))
                      (entry (assoc reference *named-references* :test #'string=)))
                 (unless entry
                   (%fail start "Unknown character reference &~A; in an attribute value"
                          reference))
                 (loop repeat (1+ to) do (%next in))
                 (cdr entry))
               (progn (%next in) "&"))))))))

;;; ---- ops and expressions ----

(defun %unwrap-value (expression)
  "Jinja's (:filter \"string\" E) as E: the syntax's value string is str().
Any other expression unchanged (walked for captures)."
  (let ((core (%split-at-expr expression)))
    (if (and (consp core) (eq (car core) :filter) (equal (second core) "string")
             (= (length core) 3))
        (%lower-expr (third core))
        (%lower-expr expression))))

(defun %split-at-expr (expression)
  (if (consp expression) (values (%split-at expression)) expression))

(defun %lower-content-op (op)
  "A non-text op in content."
  (multiple-value-bind (core at) (%split-at op)
    (if (eq (car core) :value)
        (%with-at `(:value ,(%unwrap-value (second core)) :as :text ,@(cddr core)) at)
        (%lower-op op))))

(defun %lower-op (op)
  "OP with each op list it holds lowered, its expressions walked."
  (multiple-value-bind (core at) (%split-at op)
    (flet ((ops (list) (lower-ops list t)))
      (%with-at
       (case (car core)
         (:if (destructuring-bind (test then &optional (else nil else-p)) (rest core)
                `(:if ,(%lower-expr test) ,(ops then) ,@(and else-p (list (ops else))))))
         (:for (destructuring-bind (spec body &rest options) (rest core)
                 `(:for ,(%lower-expr spec) ,(ops body)
                        ,@(loop for (key value) on options by #'cddr
                                append (list key (if (eq key :else) (ops value) value))))))
         ((:let :indent) (destructuring-bind (head &rest body) (rest core)
                           `(,(car core) ,(%lower-expr head) ,@(ops body))))
         (:block (destructuring-bind (name &rest body) (rest core)
                   (if (eq (first body) :scoped)
                       `(:block ,name :scoped ,(second body) ,@(ops (cddr body)))
                       `(:block ,name ,@(ops body)))))
         (:call (destructuring-bind (name args &rest options) (rest core)
                  `(:call ,(%lower-expr name) ,(%lower-expr args)
                          ,@(loop for (key value) on options by #'cddr
                                  append (list key (if (eq key :caller) (ops value) value))))))
         (:include (destructuring-bind (name &rest options) (rest core)
                     `(:include ,(%lower-expr name)
                                ,@(loop for (key value) on options by #'cddr
                                        append (list key
                                                     (if (eq key :blocks)
                                                         (loop for (block-name . block-ops) in value
                                                               collect (cons block-name (ops block-ops)))
                                                         value))))))
         (t (%lower-expr core)))
       at))))

(defun %concat-operand (x)
  "An operand of Jinja's ~ without its (:filter \"string\" X), lowered:
html_concat makes the string itself."
  (let ((core (%split-at-expr x)))
    (if (and (consp core) (eq (car core) :filter) (equal (second core) "string")
             (= (length core) 3))
        (%lower-expr (third core))
        (%lower-expr x))))

(defun %lower-expr (x)
  "X with the bodies of (:capture …) and (:call-expr … :caller …) lowered.
Strings and other atoms are left alone; (:lisp …) is not entered."
  (cond
    ((atom x) x)
    ((eq (car x) :lisp) x)
    ((and (eq (car x) :op) (equal (second x) "~"))
     (multiple-value-bind (core at) (%split-at x)
       (%with-at `(:filter "html_concat" ,(%concat-operand (third core))
                           ,(%concat-operand (fourth core)))
                 at)))
    ((eq (car x) :capture)
     (multiple-value-bind (core at) (%split-at x)
       (%with-at `(:capture ,@(lower-ops (rest core) t)) at)))
    ((eq (car x) :call-expr)
     (multiple-value-bind (core at) (%split-at x)
       (destructuring-bind (name args &rest options) (rest core)
         (%with-at `(:call-expr ,(%lower-expr name) ,(%lower-expr args)
                                ,@(loop for (key value) on options by #'cddr
                                        append (list key (if (eq key :caller)
                                                             (lower-ops value t)
                                                             value))))
                   at))))
    (t (loop for tail on x
             collect (%lower-expr (car tail)) into items
             finally (return (if (cdr (last x))
                                 (append items (cdr (last x)))
                                 items))))))
