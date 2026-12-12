(in-package :similar-images)

;; Code and constants here need clarification. This search algorithm
;; is O(n^2) just like a naive search algorithm, but with a tiny
;; constant. It is based on random projections of 64-bit hash
;; space. Take N < 64 (in our case N = 14). Fix N *random* bits from a
;; hash. If we want hashes of two different images to have only n
;; different bits (say n = 5), a probability that they will have the
;; same N-bit projection is p_{bin} = C_{64-N}^n/C_{64}^n (where C_n^m
;; is a Russian notation for combination of m elements out of n). In
;; our case p = 0.278. Now take M > 0 different projections (also
;; selected randomly). The probability of two hashes to be equal at
;; least in one projection is 1 - (1 - p)^M. For M=15 it is 0.992.
;; All this gives as a huge speedup. Consider hashes are totally
;; random. If we bin hashes which have the same projection, each bin
;; will contain roughly #IMAGES/2^N hashes. Also we need to check each
;; bin, so the total speedup is 2^N/M ≈ 1092.

(defconstant +hash-length+ 64
  "Length of a perceptual hash (in bits)")
(defconstant +number-of-bins+ 15
  "Number of sets of bins for classification.")
(defconstant +bin-width+ 14
  "A set of bins will have 2^+bin-width+ bins.")

(defgenerator make-random-gen (max)
  "Make a generator of integer random numbers in the range [0, MAX]
without repetitions. When all numbers are returned, this generator
will return NIL."
  (loop with list = (loop for x below max collect x)
        while list
        for random = (nth (random (length list)) list) do
        (setq list (delete random list))
        (yield random)))

(defun make-bin-classifier (n &optional (rnd (make-random-gen +hash-length+)))
  "Return bin classifier which designates a bit-vector to one of 2^N
bins. RND is a random number generator."
  (declare (type basic-generator rnd))
  (let ((random-bit-indices (take n rnd)))
    (lambda (vector)
      (declare (optimize (speed 3)))
      (loop
         with acc fixnum = 0
         for idx in random-bit-indices
         for bit = (ldb (byte 1 idx) vector)
         do (setq acc (logior (ash acc 1) bit))
         finally (return acc)))))

(defun make-bins-and-classifiers (n m)
  "Make N bin sets where each set has 2^M places. Also make
corresponding bin classifiers."
  (loop ;;with rnd-gen = (make-random-gen +hash-length+)
        repeat n
        collect (cons (make-bin-classifier m #+nil rnd-gen)
                      (make-array (ash 1 m) :initial-element nil))))

(defun classify-vector (bins-and-classifiers element
                        &key (key #'identity))
  "Put an ELEMENT to one bin of each bin set. Bin sets and classifiers
are specified in BINS-AND-CLASSIFIERS argument."
  (declare (optimize (speed 3))
           (type function key))
  (dolist (bin-and-classifier bins-and-classifiers)
    (destructuring-bind (classifier . bin)
        bin-and-classifier
      (declare (type function classifier)
               (type simple-vector bin))
      (let ((bin-idx (funcall classifier
                              (funcall key element))))
        (push element (svref bin bin-idx)))))
  bins-and-classifiers)

(defun find-close-prob (bins-and-classifiers element
                        &key (key #'identity))
  "Search bins for all elements which are close enough to ELEMENT."
  (declare (optimize (speed 3))
           (type function key))
  (let (similar)
    (dolist (bin-and-classifier bins-and-classifiers)
      (destructuring-bind (classifier . bin)
          bin-and-classifier
        (declare (type function classifier)
                 (type simple-vector bin))
        (dolist (entry
                  (let ((bin-idx
                         (funcall classifier
                                  (funcall key element))))
                    (svref bin bin-idx)))
          (let ((distance (hamming-distance
                           (funcall key entry)
                           (funcall key element))))
            (declare (type fixnum distance))
            (if (and (not (eq entry element))
                     (<= distance *threshold*))
                (pushnew entry similar
                         :test #'equal
                         :key  #'car))))))
    similar))

(define-search-function find-similar-prob (directory)
    "Return a list of sets of similar images for images in
@c(directory). If @c(recursive) is @c(T), all subdirectories of
@c(directory) are also scanned for images. If @c(remove-errored) is
@c(T) the pictures which cannot be read are removed. @c(Threshold) is
a sensitivity of algorithm. The bigger the value is the more different
pictures are considered similar.
  This is a faster version of @c(find-similar). This algorithm is
probabilistic which means that close images are found only with a
certain degree of probability, e.g. if a distance between images is
45, there is about 2% chance that they will not be recognized as
similar."
  (let ((images-and-hashes (collect-hashes directory))
        (bins (make-bins-and-classifiers +number-of-bins+
                                         +bin-width+)))
    (log:info "Searching for similar images")
    (mapc
     (lambda (image-and-hash)
       (classify-vector bins image-and-hash :key #'cdr))
     images-and-hashes)
    (loop
      for image-and-hash in images-and-hashes
      for similar = (find-close-prob bins image-and-hash :key #'cdr)
      when similar
        collect (mapcar #'car (cons image-and-hash similar)) into similars
      finally (return (remove-duplicates similars :test #'subsetp)))))
