(in-package :similar-images)

(defun handle-condition (c)
  (declare (ignore c))
  (invoke-restart
   (if *remove-errored*
       'remove-file
       'skip-image)))

(defun report-warning (c)
  (log:warn
   "~a"
   (with-output-to-string (out)
     (princ c out)))
  (muffle-warning c))

(serapeum:-> imagep ((or pathname string))
             (values boolean &optional))
(defun imagep (pathname)
  "T if pathname designates an image, NIL otherwise"
  (declare (optimize (speed 3)))
  (serapeum:true
   (find (pathname-type (pathname pathname))
         *image-types*
         :test #'string-equal)))

(defun list-directory-shallow (directory)
  (si:list->iterator
   (fad:list-directory
    (fad:pathname-as-directory directory))))

(defun list-directory-recursive (directory)
  (si:join
   (si:imap
    (lambda (entry)
      (if (fad:directory-pathname-p entry)
          (list-directory-recursive entry)
          (si:singleton entry)))
    (list-directory-shallow directory))))

(defun list-directory (directory)
  "Return an iterator over files in the @c(directory) and, when
*RECURSIVE* is T, its subdirectories."
  (if *recursive*
      (list-directory-recursive directory)
      (list-directory-shallow   directory)))

(defun collect-images (directory)
  (si:filter #'imagep (list-directory directory)))

(defun consume (iterator n)
  (labels ((%go (acc iterator n)
             (if (zerop n)
                 (values acc iterator)
                 (multiple-value-bind (value iterator new-value-p)
                     (si:consume-one iterator)
                   (if new-value-p
                       (%go (cons value acc) iterator (1- n))
                       (values acc si:+empty+))))))
    (%go nil iterator n)))

;; Workaround for task-handler-error
(deftype image-error () '(or imago:decode-error jpeg-turbo:jpeg-error))

(serapeum:-> fmap-cons ((function (t) t) cons)
             (values cons &optional))
(defun fmap-cons (f cons)
  (declare (optimize (speed 3)))
  (cons (car cons)
        (funcall f (cdr cons))))

(serapeum:-> collect-hashes ((or string pathname))
             (values list &optional))
(defun collect-hashes (directory)
  "Return consed pathname and hash for images in the @c(directory) and
its subdirectories"
  (log:info "Collecting hashes")
  (with-database (db (open-database directory))
    (let ((progress-state (make-progress-state))
          (image-hashes   (si:imap
                           (lambda (image)
                             (cons image (hash db image)))
                           (collect-images directory))))
      (task-handler-bind
          ((image-error #'handle-condition)
           (warning     #'report-warning))
        (labels ((%go (acc iterator)
                   (multiple-value-bind (hash-futures iterator)
                       (consume iterator +process-at-once+)
                     (if (null hash-futures) acc
                         (%go
                          (nconc
                           acc (insert-new
                                db (loop for name+future in hash-futures
                                         for name+hash = (fmap-cons #'force name+future)
                                         do (report-processed! progress-state)
                                         when (cdr name+hash) collect name+hash)))
                          iterator)))))
          (%go nil image-hashes))))))

(serapeum:-> prune-database ((or string pathname))
             (values &optional))
(defun prune-database (directory)
  "Remove database entries for files which are not present on the
filesystem."
  (with-database (db (open-database directory))
    (remove-missing db))
  (values))
