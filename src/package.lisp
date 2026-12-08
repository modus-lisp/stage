;;;; package.lisp -- one package, STAGE, as a game engine's scripting API is one namespace.
;;;;
;;;; Each file exports what it defines at its top, so the list of a part's API is beside its code.

(defpackage #:stage
  (:use #:cl))

(in-package #:stage)

(defmacro defexport (&rest symbols)
  "Export SYMBOLS from STAGE, at compile and load time alike."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (export ',symbols '#:stage)))
