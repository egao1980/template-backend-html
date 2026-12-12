(in-package #:template-backend-html/tests)

;;; Helpers shared by the T2 contract.

(defparameter *modes* '(:compile :interpret)
  "Every render runs in both compile modes; both must give the same output.")

(defun strip-at (x)
  "X with every (:at LINE COLUMN) list removed, at any depth."
  (if (consp x)
      (mapcar #'strip-at
              (remove-if (lambda (y) (and (consp y) (eq (car y) :at))) x))
      x))

(defun dict (&rest plist)
  "A render-data mapping: an EQUAL hash table with string keys."
  (let ((h (make-hash-table :test 'equal)))
    (loop for (k v) on plist by #'cddr
          do (setf (gethash k h) v))
    h))

(defun ir (source)
  "The IR of SOURCE under :jinja-html, positions kept."
  (tp:parse-template (tp:find-syntax :jinja-html) source))

(defun body (source)
  "The body ops of SOURCE under :jinja-html, positions removed."
  (strip-at (cddr (ir source))))

(defun header (source)
  (second (ir source)))

(defun env (&rest args)
  (apply #'h:make-jinja-html-environment args))

(defun trusted-env ()
  (tp:make-template-environment :profile :trusted))

(defun result-string (result)
  "A render result as a string: a nodes emitter's document is serialized."
  (if (typep result 'html:html-document)
      (html:serialize result)
      result))

(defun render (source data &key (emitter :html-markup) (mode :compile) environment)
  "Render SOURCE (template text or IR) in MODE through EMITTER, as a string.
Text is compiled in a MAKE-JINJA-HTML-ENVIRONMENT, IR in a :trusted one,
unless ENVIRONMENT is given."
  (let* ((tp:*template-compile-mode* mode)
         (environment (or environment (if (stringp source) (env) (trusted-env))))
         (template (tp:compile-template source :env environment :emitter emitter)))
    (result-string (tp:render-template template data))))

(defun render-raw (source data &key (emitter :html-markup) (mode :compile) environment)
  "As RENDER, but the result unchanged (a nodes emitter's document)."
  (let* ((tp:*template-compile-mode* mode)
         (environment (or environment (if (stringp source) (env) (trusted-env))))
         (template (tp:compile-template source :env environment :emitter emitter)))
    (tp:render-template template data)))

(defun check-renders (source data expected &rest keys)
  "SOURCE renders to EXPECTED in every mode."
  (dolist (mode *modes*)
    (let ((got (handler-case (apply #'render source data :mode mode keys)
                 (error (c) (list :error (type-of c) (princ-to-string c))))))
      (ok (equal got expected)
          (format nil "~S ~S ~S~%  expected ~S~%  got      ~S"
                  mode (getf keys :emitter :html-markup) source expected got)))))

(defun check-table (table)
  "Each row (SOURCE EXPECTED-BODY): the :jinja-html body, positions removed."
  (dolist (row table)
    (destructuring-bind (source expected) row
      (let ((got (handler-case (body source)
                   (error (c) (list :error (type-of c) (princ-to-string c))))))
        (ok (equal got expected)
            (format nil "~S~%  expected ~S~%  got      ~S" source expected got))))))

(defun syntax-error-of (source)
  "The TEMPLATE-SYNTAX-ERROR that parsing SOURCE under :jinja-html signals, or
NIL (no error, or another condition)."
  (handler-case (progn (ir source) nil)
    (tp:template-syntax-error (c) c)
    (error () nil)))

(defun hostile ()
  "A value with every character the escapes care about."
  "<\"&'>")
