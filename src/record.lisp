(in-package #:tool-server)

;;; State that outlives a load into the running image lives in classes, not
;;; structures. SBCL cannot give live structure instances a new layout, so a
;;; structure that gains a slot breaks every instance the registry, a cache or
;;; an open view still holds; a redefined class updates its instances instead.

(defun copy-instance (object)
  "A shallow copy of OBJECT."
  (let ((copy (allocate-instance (class-of object))))
    (dolist (slot (sb-mop:class-slots (class-of object)) copy)
      (let ((name (sb-mop:slot-definition-name slot)))
        (when (slot-boundp object name)
          (setf (slot-value copy name) (slot-value object name)))))))

(defun symbolicate (name control &rest args)
  "A symbol named by CONTROL and ARGS, in the package of NAME."
  (intern (apply #'format nil control args) (symbol-package name)))

(defmacro defrecord (name-and-options &body slots)
  "Define a class with DEFSTRUCT's syntax: an optional docstring, then slots
that are NAME or (NAME INITFORM), and the options :CONC-NAME and :CONSTRUCTOR.
The constructor takes every slot as a keyword, NAME-P tests for one and
COPY-NAME copies one shallowly."
  (destructuring-bind (name &rest options) (if (listp name-and-options) name-and-options (list name-and-options))
    (dolist (option options)
      (unless (member (first option) '(:conc-name :constructor))
        (error "DEFRECORD ~S: unsupported option ~S" name option)))
    (let* ((documentation (and (stringp (first slots)) (rest slots) (pop slots)))
           (conc-name (let ((option (assoc :conc-name options)))
                        (if option (string (or (second option) "")) (format nil "~A-" name))))
           (constructor (or (second (assoc :constructor options)) (symbolicate name "MAKE-~A" name)))
           (slots (loop for slot in slots
                        collect (destructuring-bind (slot &optional initform) (if (listp slot) slot (list slot))
                                  (list slot initform (intern (string slot) :keyword))))))
      `(progn
         (defclass ,name ()
           ,(loop for (slot initform initarg) in slots
                  collect `(,slot :initarg ,initarg :initform ,initform
                                  :accessor ,(symbolicate name "~A~A" conc-name slot)))
           ,@(and documentation `((:documentation ,documentation))))
         (defun ,constructor (&key ,@(loop for (slot initform) in slots collect `(,slot ,initform)))
           (make-instance ',name ,@(loop for (slot nil initarg) in slots append `(,initarg ,slot))))
         (defun ,(symbolicate name "~A-P" name) (object)
           (typep object ',name))
         (defun ,(symbolicate name "COPY-~A" name) (object)
           (copy-instance object))
         ',name))))

(defstruct (counter (:constructor make-counter ()))
  "A word threads bump with SB-EXT:ATOMIC-INCF, which wants a structure slot."
  (value 0 :type sb-ext:word))
