(defpackage similar-images/cli
  (:use #:cl
        #:similar-images
        #-similar-images-no-gui
        #:similar-images/viewer
        #:command-line-parse)
  (:export #:main))
