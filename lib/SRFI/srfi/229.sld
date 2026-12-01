;;; SRFI 229: Tagged Procedures

(define-library (srfi 229)

  (export case-lambda/tag
          lambda/tag
          procedure/tag?
          procedure-tag)

  (import (scheme base)
          (scheme case-lambda)
          (srfi 126))

  (include "229.body.scm"))
