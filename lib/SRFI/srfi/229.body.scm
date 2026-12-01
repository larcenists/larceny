;;; This ought to be a weak hashtable, but Larceny's SRFI 126
;;; doesn't yet support weak hashtables.
;;;
;;; We could get the equivalent of a weak hashtable by playing
;;; games with the source-code slot of a procedure's constant
;;; vector, but that would be highly non-portable and slightly
;;; more fragile.
;;;
;;; This implementation is portable, and should work well in
;;; systems whose equal-hash procedure does a good job on
;;; procedures.

(define all-tagged-procedures
  (make-hashtable equal-hash eq?))

(define (procedure/tag? x)
  (hashtable-contains? all-tagged-procedures x))

(define (procedure-tag proc)
  (if (and (procedure? proc)
           (procedure/tag? proc))
      (hashtable-ref all-tagged-procedures proc)
      (error "procedure-tag: not a tagged procedure: " proc)))

(define-syntax case-lambda/tag
  (syntax-rules ()
    ((case-lambda/tag expr (formals . body) ...)
     (let* ((tag expr)
            (proc (case-lambda (formals . body) ...)))
       (hashtable-set! all-tagged-procedures proc tag)
       proc))))

(define-syntax lambda/tag
  (syntax-rules ()
    ((lambda/tag expr formals . body)
     (let* ((tag expr)
            (proc (lambda formals . body)))
       (hashtable-set! all-tagged-procedures proc tag)
       proc))))
