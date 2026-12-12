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

(serapeum:-> projection-indices (alexandria:positive-fixnum
                                 alexandria:non-negative-fixnum)
             (values list &optional))
(defun projection-indices (n m)
  "Make a list of m random integers in the range 0 ≤ k < n without
repetitions."
  (assert (<= m n))
  (let ((indices (make-array n :element-type 'fixnum)))
    (loop for i below n do (setf (aref indices i) i))
    (loop for i below m
          for k = (random (- n i))
          collect (aref indices k)
          do (rotatef (aref indices k)
                      (aref indices (- n i 1))))))

(serapeum:-> make-bin-classifier (unsigned-byte)
             (values (function (fixnum)
                               (values alexandria:non-negative-fixnum &optional))
                     &optional))
(defun make-bin-classifier (n)
  "Return bin classifier which designates a hash to one of 2^N bins."
  (declare (optimize (speed 3)))
  (let ((projection (projection-indices +hash-length+ n)))
    (lambda (hash)
      ;; FIXME: Isn't SBCL's reduce too slow for this?
      (reduce
       (lambda (acc idx)
         (declare (type fixnum acc))
         (logior (ash acc 1)
                 (ldb (byte 1 idx) hash)))
       projection :initial-value 0))))

(serapeum:defconstructor projection
  (f    (function (fixnum) (values alexandria:non-negative-fixnum &optional)))
  (bins simple-vector))

(defun make-projections (n m)
  "Make N bin sets where each set has 2^M places. Also make
corresponding bin classifiers."
  (loop repeat n
        collect (projection
                 (make-bin-classifier m)
                 (make-array (ash 1 m) :initial-element nil))))

(defun classify-vector! (projections element &key (key #'identity))
  "Put an ELEMENT to one bin of each bin set. Bin sets and classifiers
are specified in PROJECTIONS argument."
  (declare (optimize (speed 3))
           (type function key))
  (dolist (projection projections)
    (let* ((f    (projection-f    projection))
           (bins (projection-bins projection))
           (bin-idx (funcall f (funcall key element))))
      (push element (svref bins bin-idx))))
  (values))

(defun find-close-prob (projections element &key (key #'identity))
  "Search bins for all elements which are close enough to ELEMENT."
  (declare (optimize (speed 3))
           (type function key))
  (let (similar)
    (dolist (projection projections)
      (let ((f    (projection-f    projection))
            (bins (projection-bins projection)))
        (dolist (entry
                 (let ((bin-idx (funcall f (funcall key element))))
                   (svref bins bin-idx)))
          (let ((distance (hamming-distance
                           (funcall key entry)
                           (funcall key element))))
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
  (let ((ihs (collect-hashes directory))
        (projections (make-projections +number-of-bins+ +bin-width+)))
    (log:info "Searching for similar images")
    (dolist (ih ihs)
      (classify-vector! projections ih :key #'cdr))
    (remove-duplicates
     (reduce
      (lambda (acc ih)
        (let ((similar (find-close-prob projections ih :key #'cdr)))
          (if (not similar) acc
              (cons (mapcar #'car (cons ih similar)) acc))))
      ihs :initial-value nil)
     :test #'subsetp)))
