(in-package :similar-images/cli)

(deftype operation-mode () '(member :view :print))

(serapeum:-> parse-mode (string)
             (values operation-mode &optional))
(defun parse-mode (mode)
  (cond
    ((string= mode "view")   :view)
    ((string= mode "print")  :print)
    (t (error "Wrong mode"))))

(serapeum:-> parse-ignored-types (string)
             (values list &optional))
(defun parse-ignored-types (string)
  (values
   (split-sequence:split-sequence #\, string)))

(serapeum:-> parse-hash-function (string)
             (values perceptual-hash &optional))
(defun parse-hash-function (string)
  (cond
    ((string= string "ahash") :ahash)
    ((string= string "dhash") :dhash)
    ((string= string "phash") :phash)
    (t (error "Wrong hash function"))))

(defparameter *prune-parser*
  (argument :directory "DIRECTORY"))

(defparameter *process-parser*
  (seq
   (optional
    (flag   :recursive
            :short       #\r
            :long        "recursive"
            :description "Search for images recursively")
    (flag   :no-db
            :long        "no-db"
            :description "Do not use the database")
    (option :threads "N"
            :long        "threads"
            :description "Number of threads for hash calculation"
            :fn          #'parse-integer)
    (option :threshold "T"
            :long        "threshold"
            :short       #\t
            :description "Sensitivity of the algorithm (0-1024). Lesser values mean lower sensibility. Good values to try are (40-60)."
            :fn          #'parse-integer)
    (option :hash "HASH"
            :short       #\h
            :long        "hash"
            :description "Hash function to use (can be ahash, dhash or phash)"
            :fn          #'parse-hash-function)
    (flag   :exhaustive
            :short       #\e
            :long        "exhaustive"
            :description "Run exhaustive search (slow)")
    (flag   :remove-errored
            :long        "remove-errored"
            :description "Remove images which cannot be read (dangerous!)")
    (option :big-set "BIG-DIRECTORY"
            :long        "big-set"
            :description "Specify the big set to match against")
    (option :ignore-types "TYPES"
            :long        "ignore-types"
            :description "List of image types to be ignored, separated by comma"
            :fn          #'parse-ignored-types)
    (option :mode "MODE"
            :short       #\m
            :long        "mode"
            :fn          #'parse-mode
            :description "Mode of operation (view or print)"))
   (argument :directory "DIRECTORY")))

(defparameter *cmd-parser*
  (seq
   (optional
    (flag :quiet
          :short       #\q
          :long        "quiet"
          :description "Be quiet"))
   (choice
    (seq
     (command :what "prune" :prune
              :description "Remove old entries from the database")
     *prune-parser*)
    (seq
     (command :what "find" :find
              :description "Find similar images in a directory")
     *process-parser*))))

(defun print-usage-and-quit ()
  (print-usage *cmd-parser* "similar-images")
  (uiop:quit 1))

(defun get-arguments-or-fail ()
  (handler-case
      (parse-argv *cmd-parser*)
    (error () (print-usage-and-quit))))

(defun prune (args)
  (prune-database (%assoc :directory args)))

(defun process (args)
  ;; Disable multithreaded decoding in libheif
  (setq imago/libheif:*heic-threads* 0)
  (let* ((big-set    (%assoc :big-set    args))
         (exhaustive (%assoc :exhaustive args))
         (key-args (list :threshold       (%assoc :threshold      args *threshold*)
                         :recursive       (%assoc :recursive      args)
                         :remove-errored  (%assoc :remove-errored args)
                         :hash-function   (%assoc :hash           args *hash-function*)
                         :workers         (%assoc :threads        args *workers*)
                         :use-sqlite (not (%assoc :no-db          args (not *use-sqlite*)))
                         :image-types (set-difference *image-types*
                                                      (%assoc :ignore-types args)
                                                      :test #'string=)))
         (set (%assoc :directory args))
         (similar
          (cond
            (big-set
             (apply #'similar-subset set big-set key-args))
            (exhaustive
             (apply #'find-similar set key-args))
            (t
             (apply #'find-similar-prob set key-args)))))
    ;; Re-enable multithreaded decoding in libheif
    (setq imago/libheif:*heic-threads* nil)
    (case (%assoc :mode args :print)
      (:print
       (format t "~a~%" similar))
      (:view
       (when similar
         (view-images similar (%assoc :directory args)))))))

(defun set-signal-handlers ()
  ;; Tried trivial-signal without success
  ;; At least sbcl is covered
  #+(and sbcl (not win32))
  (sb-unix::enable-interrupt
   sb-unix:sigint :default))

(defun main ()
  (set-signal-handlers)
  (let ((args (get-arguments-or-fail)))
    (log:config
     (if (%assoc :quiet args) :warn :info))
    (ecase (%assoc :what args)
      (:prune (prune   args))
      (:find  (process args))))
  (uiop:quit 0))
