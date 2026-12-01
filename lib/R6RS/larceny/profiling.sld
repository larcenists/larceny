;;; Makes Larceny's R5RS profiling tools available
;;; to R7RS/R6RS programs and libraries.
;;;
;;; Usage:
;;;     (run-with-profiling <thunk>)
;;;     (profile <expr>)

(define-library (larceny profiling setup)

  (export) ; imported for effect, doesn't export anything

  (import (scheme base)
          (only (scheme process-context)
                get-environment-variable)
          (primitives r5rs:load))

  (begin

    (define root-path
      (get-environment-variable "LARCENY_ROOT"))

    (r5rs:load (string-append root-path "/lib/Debugger/profile.sch"))))


(define-library (larceny profiling)

  (export run-with-profiling
          profile)

  (import (scheme base)
          (larceny profiling setup)
          (primitives run-with-profiling))

  (begin

    (define-syntax profile
      (syntax-rules ()
        ((_ expr)
         (run-with-profiling (lambda () expr)))))

  ))
