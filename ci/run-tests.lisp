;; run the tests and exit non-zero on failure, for CI: <lisp> --load ci/run-tests.lisp
;; expects CL_SOURCE_REGISTRY to cover this repo and lisp-unit

(require :asdf)

(handler-case
    (progn
      (asdf:load-system :edit-distance-test)
      (asdf:test-system :edit-distance)
      (uiop:quit 0))
  (error (e)
    (format *error-output* "~&Test run failed: ~A~%" e)
    (uiop:quit 1)))
