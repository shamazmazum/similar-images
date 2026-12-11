(in-package :similar-images/viewer)

(sera:defconstructor image-info
  (label       string)
  (pathname    pathname)
  (local-idx   unsigned-byte)
  (local-total unsigned-byte)
  (group-idx   unsigned-byte)
  (group-total unsigned-byte))

(sera:-> unfold-groups (list (or pathname null))
         (values list &optional))
(defun unfold-groups (list base-directory)
  (loop with group-total = (length list)
        for group-idx from 0 by 1
        for group in list
        for local-total = (length group)
        append
        (loop for local-idx from 0 by 1
              for pathname in group
              collect
              (image-info
               (if base-directory
                   (enough-namestring pathname base-directory)
                   (namestring pathname))
               pathname local-idx local-total group-idx group-total))))

(defun create-texture (filename)
  (ignore-errors
   (gdk4:make-texture
    :path (uiop:native-namestring filename))))

(defun widgets-updater (picture label)
  (lambda (image-info)
    (if image-info
        (let ((texture (create-texture (image-info-pathname image-info))))
          (setf (gtk:picture-paintable picture) texture
                (gtk:label-text label)
                (let ((prefix (format nil "~a [~d/~d] [~d/~d]:"
                                      (image-info-label image-info)
                                      (image-info-group-idx   image-info)
                                      (image-info-group-total image-info)
                                      (image-info-local-idx   image-info)
                                      (image-info-local-total image-info))))
                  (if texture
                      (format nil "~a ~dx~d"
                              prefix
                              (gdk:texture-width  texture)
                              (gdk:texture-height texture))
                      (format nil "~a cannot be loaded" prefix))))
          (when texture
            (tg:cancel-finalization
             (gir::this-of texture))
            ;; Decrement 2 references: one added at the texture
            ;; creation, one added by cl-gobject-introspection. The
            ;; only reference left is the one added by
            ;; gtk_picture_set_paintable(). We need to cancel the
            ;; finalizer after that. This is because we cannot wait
            ;; for GC to destroy an old texture. Let GTK do this job.
            (gobject:object-unref texture)
            (gobject:object-unref texture)))
        (setf (gtk:picture-paintable picture) nil
              (gtk:label-text label) "No similar images"))
    (values)))

(defun safely-delete-file (filename)
  (handler-case
      (delete-file filename)
    (file-error ()
      (log:warn "Cannot remove ~a" filename)))
  (values))

(defvar *similar-list*)
(defvar *base-directory*)

(gtk4:define-application (:name %view-images
                          :id "org.shamazmazum.view-images")
  (gtk4:define-main-window
      (window (gtk4:make-application-window
               :application gtk4:*application*))
    (setf (gtk4:window-title window) "Similar images"
          (gtk4:window-default-size window) '(800 600))
    (multiple-value-bind (current next previous remove)
        (sera:deconstruct
         (make-image-walker
          (unfold-groups
           *similar-list*
           (if *base-directory* (uiop:ensure-directory-pathname *base-directory*)))))
      (let* ((picture (gtk4:make-picture))
             (label   (gtk4:make-label :str ""))
             (info    (gtk4:make-label
                       :str #.(concatenate
                               'string
                               "Navigation: left/right arrows: previous/next image, "
                               "delete: delete the current image")))
             (box (gtk4:make-box :orientation gtk4:+orientation-vertical+ :spacing 2))
             (updater (widgets-updater picture label)))
        (gtk4:box-append box info)
        (gtk4:box-append box picture)
        (gtk4:box-append box label)
        (setf (gtk4:window-child window) box)
        (funcall updater (funcall current))
        ;; Image navigation
        (flet ((add-action (f name hotkey)
                 (let ((action (gio:make-simple-action
                                :name name :parameter-type nil)))
                   (gtk4:connect
                    action "activate"
                    (lambda (action param)
                      (declare (ignore action param))
                      (funcall f)))
                   (gio:action-map-add-action window action))
                 (gir:invoke (gtk4:*application* "set_accels_for_action")
                             (format nil "win.~a" name)
                             (list hotkey))))
          (add-action
           (lambda ()
             (funcall updater (funcall next)))
           "next-image" "Right")
          (add-action
           (lambda ()
             (funcall updater (funcall previous)))
           "prev-image" "Left")
          (add-action
           (lambda ()
             (safely-delete-file
              (image-info-pathname (funcall current)))
             (funcall updater (funcall remove)))
           "delete-image" "Delete")))
      (unless (gtk4:widget-visible-p window)
        (gtk4:window-present window)))))
