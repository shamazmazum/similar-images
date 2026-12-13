(defpackage similar-images
  (:use #:cl
        #:perceptual-hashes
        #:sqlite
        #:lparallel)
  (:local-nicknames (#:vp   #:vp-trees)
                    (#:fftw #:cl-fftw/single)
                    (#:si   #:stateless-iterators))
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
