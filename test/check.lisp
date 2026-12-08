;;;; check.lisp -- the smallest test harness: named suites of CHECKs, counted; RUN-ALL signals if any failed.

(defpackage #:stage-test
  (:use #:cl #:stage)
  (:export #:run-all #:deftest #:check #:check-near))

(in-package #:stage-test)

(defvar *tests* '() "(name . function), in the order defined.")
(defvar *failures* 0)
(defvar *checks* 0)
(defvar *current* nil)

(defmacro deftest (name &body body)
  `(progn (setf *tests* (append (remove ',name *tests* :key #'car) (list (cons ',name (lambda () ,@body)))))
          ',name))

(defmacro check (form &optional description)
  `(progn (incf *checks*)
          (unless (ignore-errors ,form)
            (incf *failures*)
            (format t "~&  FAIL ~(~A~): ~A~%" *current* ,(or description (let ((*print-length* 8) (*print-level* 4)) (prin1-to-string form)))))))

(defun near (a b eps)
  (cond ((and (numberp a) (numberp b)) (<= (abs (- a b)) eps))
        ((and (vectorp a) (vectorp b)) (and (= (length a) (length b)) (every (lambda (x y) (<= (abs (- x y)) eps)) a b)))
        (t nil)))

(defmacro check-near (a b &optional (eps 1e-3))
  `(progn (incf *checks*)
          (let ((va (ignore-errors ,a)) (vb ,b))
            (unless (near va vb ,eps)
              (incf *failures*)
              (format t "~&  FAIL ~(~A~): ~S = ~S, wanted ~S~%" *current* ',a va vb)))))

(defun run-all (&key only)
  "Every test (or those in ONLY); signals an error if a check failed or a test errored."
  (setf *failures* 0 *checks* 0)
  (dolist (entry *tests*)
    (when (or (null only) (member (car entry) only))
      (let ((*current* (car entry)) (stage:*scene* nil))
        (handler-case (funcall (cdr entry))
          (error (e) (incf *failures*) (format t "~&  ERROR in ~(~A~): ~A~%" (car entry) e))))))
  (format t "~&stage: ~D checks, ~D failed~%" *checks* *failures*)
  (when (plusp *failures*) (error "stage: ~D checks failed" *failures*))
  t)
