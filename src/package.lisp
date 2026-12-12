(defpackage similar-images
  (:use #:cl
        #:perceptual-hashes
        #:fad
        #:sqlite
        #:lparallel
        #:snakes)
  (:local-nicknames (#:vp   #:vp-trees)
                    (#:fftw #:cl-fftw/single))
  (:shadowing-import-from
   #:snakes
   #:chain)
  (:export #:find-similar
           #:find-similar-prob
           #:similar-subset
           #:prune-database
           #:perceptual-hash

           #:*hash-function*
           #:*threshold*
           #:*remove-errored*
           #:*recursive*
           #:*image-types*
           #:*use-sqlite*
           #:*workers*))
