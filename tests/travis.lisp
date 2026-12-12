(defun do-all()
  (handler-case
      (progn
        ;; Check if similar-images/cli is buildable
        (asdf:load-system :similar-images/cli)
        (asdf:load-system :similar-images/tests))
    (error ()
      (uiop:quit 1)))
  (uiop:quit
   (if (uiop:call-function "similar-images/tests:run-tests")
       0 1)))

(do-all)
