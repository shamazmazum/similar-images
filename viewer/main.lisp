(in-package :similar-images/viewer)

(defun view-images (similar-list &optional base-directory)
  (let ((*similar-list*   similar-list)
        (*base-directory* base-directory))
    (%view-images)))
