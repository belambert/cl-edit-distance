;; Copyright (c) 2014 Ben Lambert. Released under the MIT License; see LICENSE.txt.


;; To run these tests: (asdf:test-system :edit-distance)

(defpackage :edit-distance-tests
  (:use :common-lisp
        :edit-distance
        :lisp-unit)
  (:export :run))

(in-package :edit-distance-tests)

(defun run ()
  "Run all tests, signaling an error if any fail."
  (let ((results (run-tests :all :edit-distance-tests)))
    (when (or (failed-tests results) (error-tests results))
      (error "Tests failed."))))

(define-test test-distance-fast
    (let ((result (distance '(1 2 3) '(1 2 4))))
      (assert-equal 1 result)))

(define-test test-distance-slow
  (multiple-value-bind (path distance)
      (diff '("1" "2" "3") '("1" "2" "4"))
    (assert-equal path '((:MATCH "1" "1") (:MATCH "2" "2") (:SUBSTITUTION "3" "4")))
    (assert-equal distance 1)))

(define-test test-printing
  (multiple-value-bind (path distance)
      (diff '(0 1 2 3) '(1 2 4 5))
    (assert-equal distance 3)
    (assert-equal (format nil "seq1: 0 1 2 * [3] ~%seq2: * 1 2 4 [5] ~%")
                  (formatted path))))

(define-test test-arrays
    (let ((result (distance #(1 2 3) #(1 2 4))))
      (assert-equal 1 result)))

(define-test test-strings
    (let ((result (distance "123" "124")))
      (assert-equal 1 result)))

(define-test test-string-printing
  (multiple-value-bind (path distance)
      (diff "0123" "1245")
    (assert-equal distance 3)
    (assert-equal (format nil "seq1: 0 1 2 * [3] ~%seq2: * 1 2 4 [5] ~%")
                  (formatted path))))

(defun formatted (path &rest args)
  (with-output-to-string (out)
    (apply #'format-diff path :file-stream out args)))

(defun printed (seq1 seq2 &rest args)
  (with-output-to-string (out)
    (apply #'print-diff seq1 seq2 :file-stream out args)))

(define-test test-print-numeric-substitution
  (assert-equal (format nil "seq1: f o o [1] ~%seq2: f o o [2] ~%")
                (printed "foo1" "foo2")))

(define-test test-print-substitution-width
  (assert-equal (format nil "seq1: [A]   ~%seq2: [BCD] ~%")
                (printed '(a) '(bcd))))

(define-test test-print-preserves-case
  (assert-equal (format nil "seq1: A b ~%seq2: A b ~%")
                (printed "Ab" "Ab")))

(define-test test-print-gaps
  (assert-equal (format nil "seq1: 1 2 3 4 5 * ~%seq2: * 2 3 4 5 6 ~%")
                (printed '(1 2 3 4 5) '(2 3 4 5 6))))

(define-test test-print-aligns-custom-test
  (assert-equal (format nil "seq1: 5  ~%seq2: 15 ~%")
                (printed '(5) '(15) :test (lambda (x y) (= (mod x 10) (mod y 10))))))

(define-test test-print-suffix
  (assert-equal (format nil "seq1: 1 2 [3] [a]~%seq2: 1 2 [4] [b]~%")
                (printed '(1 2 3) '(1 2 4) :suffix1 "a" :suffix2 "b")))

(define-test test-format-diff-default-labels
  (let ((path (diff '(1 2 3) '(1 2 4))))
    (assert-equal (format nil "seq1: 1 2 [3] ~%seq2: 1 2 [4] ~%")
                  (formatted path))
    (assert-equal (printed '(1 2 3) '(1 2 4))
                  (formatted path))))

(define-test test-distance-over-100k-elements
  (assert-equal 100001 (distance (make-string 100001 :initial-element #\a) "b")))

(define-test test-distance-empty
  (assert-equal 0 (distance "" ""))
  (assert-equal 2 (distance "" "ab"))
  (assert-equal 2 (distance "ab" ""))
  (assert-equal 3 (distance '() '(1 2 3))))

(define-test test-diff-empty
  (multiple-value-bind (path distance)
      (diff "" "ab")
    (assert-equal '((:insertion nil #\a) (:insertion nil #\b)) path)
    (assert-equal 2 distance))
  (multiple-value-bind (path distance)
      (diff "ab" "")
    (assert-equal '((:deletion #\a nil) (:deletion #\b nil)) path)
    (assert-equal 2 distance)))

(define-test test-distance-custom-test
  (assert-equal 0 (distance '("ONE" "TWO") '("one" "two") :test 'string-equal))
  (assert-equal 2 (distance '("ONE" "TWO") '("one" "two"))))

(define-test test-non-simple-input
  (let ((v (make-array 3 :adjustable t :fill-pointer 3 :initial-contents '(1 2 3))))
    (assert-equal 1 (distance v #(1 2 4)))
    (assert-equal 1 (nth-value 1 (diff v #(1 2 4))))))

(define-test test-insertions-and-deletions-substitution
  ;; a substitution counts as both an insertion and a deletion
  (assert-equal '((x) b) (insertions-and-deletions '(a b c) '(a x c))))

(define-test test-insertions-and-deletions-insertion
  (assert-equal '((x)) (insertions-and-deletions '(a b c) '(a b x c))))

(define-test test-insertions-and-deletions-deletion
  (assert-equal '(nil b) (insertions-and-deletions '(a b c) '(a c))))

(define-test test-insertions-and-deletions-identical
  (assert-equal '(nil) (insertions-and-deletions '(a b c) '(a b c))))
