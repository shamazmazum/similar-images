(in-package :similar-images)

(defconstant +process-at-once+ 1500
  "How many entries to write to the database at once.")

(declaim (type boolean *remove-errored*))
(defparameter *remove-errored* nil
  "Remove an image if the error occured during reading")

(declaim (type boolean *recursive*))
(defparameter *recursive* t
  "Do recursive scan for images if T")

(declaim (type list *image-types*))
(defparameter *image-types* '("jpg" "jpeg" "png" "heic")
  "Image file extensions")

(declaim (type boolean *use-sqlite*))
(defparameter *use-sqlite* t
  "Use SQLite database backend. NIL is only good for benchmarking
perceptual-hashes.")

(declaim (type (integer 0 64) *threshold*))
(defparameter *threshold* 5
  "Sensivity of algorithm. The bigger this value is the more different
images are considered similar. When the value is more than 4096 all
the images are considered similar.")

(declaim (type (integer 1) *workers*))
(defparameter *workers* 6
  "Default number of workers for calculation of hashes")

(deftype perceptual-hash () '(member :ahash :dhash :phash))
(declaim (type perceptual-hash *hash-function*))
(defparameter *hash-function* :dhash
  "Perceptual hash function to use by default (:ahash, :dhash or :phash)")

(defvar *fftw-plan* nil
  "A plan for pHash computation")

(defvar *plan-lock* (bt:make-lock "Plan lock"))

(defun call-with-plan-lock (f)
  (bt:with-lock-held (*plan-lock*)
    (funcall f)))

(defmacro define-search-function (name arguments doc &body body)
  "Define search function which does all necessary bindings"
  `(defun ,name ,(append arguments
                  '(&key
                    (image-types    *image-types*)
                    (workers        *workers*)
                    (threshold      *threshold*)
                    (hash-function  *hash-function*)
                    (recursive      *recursive*)
                    (remove-errored *remove-errored*)
                    (use-sqlite     *use-sqlite*)))
     ,doc
     (declare (type perceptual-hash hash-function)
              (type (integer 0 1024) threshold))
     (let ((*threshold*        threshold)
           (*hash-function*    hash-function)
           (*recursive*        recursive)
           (*remove-errored*   remove-errored)
           (*image-types*      image-types)
           (*use-sqlite*       use-sqlite)
           (lparallel:*kernel* (lparallel:make-kernel
                                workers
                                :bindings `((*standard-output* . ,*standard-output*)
                                            (*error-output*    . ,*error-output*)
                                            (*hash-function*   . ,hash-function))
                                :context (lambda (f)
                                           (with-phash-plan
                                               (*fftw-plan* :ctx #'call-with-plan-lock)
                                             (funcall f))))))
       ;; Lparallel executes futures in the main thread also, even if :use-caller is nil
       (unwind-protect
            (with-phash-plan (*fftw-plan* :ctx #'call-with-plan-lock)
              ,@body)
         (lparallel:end-kernel)))))
