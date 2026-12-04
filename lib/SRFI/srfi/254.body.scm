#!larceny

;; © 2024 Marc Nieper-Wißkirchen.

;; Permission is hereby granted, free of charge, to any person
;; obtaining a copy of this software and associated documentation
;; files (the "Software"), to deal in the Software without
;; restriction, including without limitation the rights to use, copy,
;; modify, merge, publish, distribute, sublicense, and/or sell copies
;; of the Software, and to permit persons to whom the Software is
;; furnished to do so, subject to the following conditions:

;; The above copyright notice and this permission notice (including
;; the next paragraph) shall be included in all copies or substantial
;; portions of the Software.

;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
;; EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
;; MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
;; NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS
;; BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN
;; ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
;; CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
;; SOFTWARE.

;; SPDX-FileCopyrightText: 2024 Marc Nieper-Wißkirchen
;; SPDX-License-Identifier: MIT

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; This code has been modified by porting it to use R7RS syntax
;;; and to replace several Chez-specific procedures by some sort
;;; of Larceny-specific semi-equivalent.
;;;
;;; The Chez-specific procedures that it looked like we were
;;; going to have to replace are
;;;
;;;     $immediate?
;;;     keep-live
;;;     ephemeron-cons                      (same as make-ephemeron)
;;;     ephemeron-pair?                     (same as ephemeron?)
;;;     weak-cons                   *
;;;     weak-pair?                  *
;;;     bwp-object?                 *
;;;     $make-guardian              *
;;;     $guardian?
;;;     make-wrapper-procedure
;;;     wrapper-procedure?
;;;     object->reference-address
;;;
;;; In that list, a single asterisk marks those procedures that
;;; are documented here:
;;;
;;;     https://www.scheme.com/csug8/smgmt.html#./smgmt:h2
;;;
;;; It should be noted that neither SRFI 124 nor SRFI 254 actually
;;; guarantee that objects reachable only through the mechanisms
;;; described by those SRFIs will ever be detected as such and be
;;; reclaimed by garbage collection, which implies SRFI 254 does
;;; not guarantee that any of its guardians will ever respond to
;;; a query by saying an object can be reclaimed.
;;;
;;; This implementation relies upon Larceny's implementation of
;;; SRFI 124, which never breaks an ephemeron unless that ephemeron
;;; contains the only reference to its key.  In particular, the
;;; reachability of multiple ephemerons with the same key will
;;; prevent the key's storage from being recycled until all but
;;; one of the ephemerons becomes unreachable.
;;;
;;; That's good enough to be useful for simple cases, and is a
;;; limitation that can often be worked around, but programmers who
;;; assume ephemerons and guardians will always be able to prove
;;; an object has become unreachable except through the mechanisms
;;; of this SRFI are likely to be disappointed.

(define (immediate? x)
  (and (not (pair? x))
       (not (procedure? x))
       (not (vector-like? x))
       (not (bytevector-like? x))))

;;; This procedure does nothing, but should be complicated
;;; enough to keep the Twobit compiler from figuring that out.
;;;
;;; Commented out because we now import reference-barrier
;;; from (srfi 124).

#;
(define (keep-live x)
  (if (= (.internal:machine-address x)
         (current-second))
      (keep-live (- (current-second) 1e6))
      #!unspecified))

(define ephemeron-cons make-ephemeron)
(define ephemeron-pair? ephemeron?)

;;; Weak pairs would be hard to implement efficiently in Larceny.
;;; Fortunately, they are not exported from this library.
;;; The bwp-object? predicate is not exported either.

(define-record-type %%guardian
  (%%make-guardian guarded resurrected)
  %%guardian?
  (guarded     %%guardian.guarded     %%guardian.guarded!)
  (resurrected %%guardian.resurrected %%guardian.resurrected!))

;;; FIXME: This doesn't work if the key is the same as the representative.

(define ($make-guardian)
  (let ((g (%%make-guardian '() '())))
    (case-lambda
     ((a b c d)    ; FIXME: hack for debugging
      (list (%%guardian.guarded g)
            (%%guardian.resurrected g)))
     (()
      (let* ((broken (filter (lambda (entry)
                               (ephemeron-broken? (vector-ref entry 0)))
                             (%%guardian.guarded g)))
             (alive (filter (lambda (entry)
                              (not (ephemeron-broken? (vector-ref entry 0))))
                            (%%guardian.guarded g)))
             (r (append (map (lambda (v) (vector-ref v 1))
                             broken)
                        (%%guardian.resurrected g))))
        (%%guardian.guarded! g alive)
        (if (null? r)
            #f
            (begin (%%guardian.resurrected! g (cdr r))
                   (car r)))))
     ((obj)
      (%%guardian.guarded! g (cons (vector (make-ephemeron obj #t) obj)
                                   (%%guardian.guarded g))))
     ((obj rep)
      (%%guardian.guarded! g (cons (vector (make-ephemeron obj #t) rep)
                                   (%%guardian.guarded g)))))))

;;; A crude hack, just for debugging.

(define (show-guardian g)
  (g 1 2 3 4))

;;; Just guessing here, but it looks to me as though wrapper
;;; procedures are procedures that behave exactly the same as
;;; the procedure they wrap, except they are also identifiable
;;; as wrapper procedures, and have a unique tag to identify
;;; the particular kind of wrapper procedure.
;;;
;;; Within this library, the procedure that is wrapped must
;;; accept 0, 1, or 2 arguments, and must not accept more
;;; than 2 arguments.  We don't need to enforce the "no more
;;; than 2 arguments" part of that, so we can fetch the tag
;;; of a wrapper procedure by passing it 3 arguments, of
;;; which the third argument is the symbol 'tag.

(define (make-wrapper-procedure g tag)
  (case-lambda (()                (g))
               ((a b c d)         (g a b c d))
               ((obj)             (g obj))
               ((obj rep)         (g obj rep))
               ((obj rep sym)
                (assert (eq? sym 'tag))
                tag)))

(define wrapper-procedure?
  (let* ((prototype (make-wrapper-procedure values 'ignored))
         (machine-code (procedure-ref prototype 0)))
    (lambda (x)
      (and (procedure? x)
           (eq? machine-code (procedure-ref x 0))))))

(define (wrapper-procedure-data x)
  (and (wrapper-procedure? x)
       (x 'ignored1 'ignored2 'tag)))

(define (object->reference-address x)
  (.internal:machine-address x))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Important note:  None of the language lawyering detailed
;;; within this block comment ended up being relevant to
;;; Larceny's implementation of guardians or transport cell
;;; guardians.  We ended up using a simpler and, in several
;;; ways, a better implementation than the one given in the
;;; sample implementation of SRFI 254.
;;;
;;; As for these, I don't see how to implement weak pairs in
;;; Larceny without modifying car, cdr, and all of the other
;;; procedures that operate on lists.
;;;
;;;     weak-cons                   *
;;;     weak-pair?                  *
;;;     bwp-object?                 *
;;;     $make-guardian              *
;;;
;;; According to Chez Scheme's documentation, however, the only
;;; differences between a weak pair and an ordinary pair are:
;;;
;;;     weak pairs can be distinguished from pairs using the
;;;         weak-pair? predicate, and
;;;     weak pairs maintain a weak pointer to the object in
;;;         the car of the pair
;;;
;;; Donning my language-lawyer hat, I observe that the only
;;; difference between a weak pointer and an ordinary pointer
;;; is that weak pointers will not retain the object if the
;;; implementation can prove the object is accessible only
;;; through weak pointers.  Whether an implementation can
;;; prove such a property, and whether it can prove such a
;;; property prior to the heat death of the running program,
;;; depends upon so many arcane details that programmers can't
;;; really count on such properties being proved.  Since the
;;; entire concept of a weak pointer is inherently unreliable
;;; (with regard to deallocation), any program that uses weak
;;; pointers should work if strong pointers are used in place
;;; of weak pointers, so long as the program doesn't run out
;;; of memory, which is of course a risk the program must run
;;; even with weak pointers.
;;;
;;; As Chez Scheme puts it:
;;;
;;;     The storage management system guarantees only that
;;;     the object will be reclaimed eventually once all
;;;     nonweak pointers to it are dropped, but makes no
;;;     guarantees about when this will occur.
;;;
;;; Which means an implementation of Scheme that guarantees
;;; it will not occur until the program terminates, and
;;; perhaps not even then, is actually making a (very
;;; slightly!) stronger guarantee than if it just says
;;; there are "no guarantees about when this will occur."
;;;
;;; Conclusion:  There is no portable way for any program to
;;; tell whether its weak pointers are actually implemented
;;; as strong pointers.
;;;
;;; We now consider what to do about the weak-pair? predicate.
;;; As it turns out, the sample implementation of SRFI 254 uses
;;; that predicate only to distinguish transport cells from
;;; ordinary pairs.  That distinction serves no apparent purpose
;;; beyond helping to detect a certain category of conceptual
;;; type errors: using ordinary pairs as though they were
;;; transport cells.  So a program that works correctly when
;;; weak pairs are actually weak pairs will also work correctly
;;; when weak pairs are implemented by ordinary pairs.
;;;
;;; Furthermore, the abstraction barrier defined by SRFI 254's
;;; specification of transport cells makes it impossible for
;;; any portable program to care whether transport cells are
;;; represented as weak pairs, which is how we were able to
;;; avoid dealing with any of the cruft discussed above.
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; So we can get away with this:

#|
(define (weak-cons x y) (cons x y))
(define (weak-pair? x) (pair? x))
(define (bwp-object? x) #f)
|#

;; Finally, to remove all dependence upon R6RS libraries:

(define (fxrotate-bit-field fx1 start end count)
  (fxbit-field-rotate fx1 count start end))

(define (fixnum-width)
  fx-width)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; End of Larceny-specific semi-equivalents for Chez-specific procedures.
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Reference barrier

;;; The reference-barrier procedure is imported from SRFI 124,
;;; which now uses the code that's commented out here.

#;
(define reference-barrier
  (lambda (obj)
    (keep-live obj)))

;; Ephemerons
;;
;; Here, we can just use Larceny's implementation of SRFI 124.

#|
(define make-ephemeron
  (lambda (key value)
    (assert (not (immediate? key)))
    (ephemeron-cons key value)))

(define ephemeron?
  (lambda (obj)
    (ephemeron-pair? obj)))

(define ephemeron-broken?
  (lambda (obj)
    (assert (ephemeron-pair? obj))
    (bwp-object? (car obj))))

(define ephemeron-key
  (lambda (eph)
    (assert (ephemeron-pair? eph))
    (let ((key (car eph)))
      (and (not (bwp-object? key)) key))))
|#

;; SRFI 254 just renames the ephemeron-datum procedure of SRFI 124.

#;
(define ephemeron-value
  (lambda (eph)
    (assert (ephemeron-pair? eph))
    (let ((value (cdr eph)))
      (and (not (bwp-object? (car eph))) value))))

(define (ephemeron-value eph)
  (ephemeron-datum eph))

;; The ephemeron-ref procedure is new in SRFI 254.

(define ephemeron-ref
  (case-lambda
   ((eph key default)
    (assert (ephemeron-pair? eph))
    (if (eq? (ephemeron-key eph) key)
        (let ((val (ephemeron-value eph)))
          (reference-barrier key)
          val)
        default))
   ((eph key) (ephemeron-ref eph key #f))))

;; Guardians

(define $guardian (string-copy "guardian"))

(define make-guardian
  (lambda ()
    (let ((g ($make-guardian)))
      (make-wrapper-procedure
       (case-lambda
        ((a b c d) (g a b c d))    ; FIXME: hack for debugging
        (()
         (g))
        ((obj)
         (assert (not (immediate? obj)))
         (g obj))
        ((obj rep)
         (assert (not (immediate? obj)))
         (g obj rep)))
       #;7
       $guardian))))

(define (guardian? g)
  (and (wrapper-procedure? g)
       (eq? (wrapper-procedure-data g) $guardian)))

;; Transport guardians

(define current-hash
  (let ((w (fixnum-width)))
    (lambda (obj)
      (fxrotate-bit-field (object->reference-address obj)
                          0 (fx- w 1) (fx- w 4)))))

;;; The sample implementation of transport-cell-guardians
;;; made absolutely no attempt to do its primary job, which
;;; is to report objects that have moved.
;;;
;;; The sample implementation did try to use weak pointers
;;; for keys, but did so by relying on weak pairs as in
;;; Chez Scheme, which would be infeasible to implement for
;;; Larceny.
;;;
;;; In short, there is no reason for us to pay any attention
;;; to the sample implementation of transport-cell-guardians.
;;; We'll get a better implementation if we start from scratch.
;;;
;;; The transport-cell abstraction barrier should let us use
;;; ephemerons to implement weak keys.  (Chez Scheme probably
;;; used its weak pairs because their design was closely tied
;;; to their representation of hash table buckets as linked
;;; lists.  Clients of SRFI 254 can represent those buckets
;;; as chains of transport cells instead of lists.  Extracting
;;; the key or link from a transport cell will probably be more
;;; expensive than taking the car or cdr of a pair, but that's
;;; a reasonable price to pay for weak keys.)
;;;
;;; Since we get to decide how transport cells are represented,
;;; we might as well stuff the last known address into that
;;; representation.  So a transport cell will have three fields,
;;; of which only the key and value fields are accessible by
;;; clients of the transport cell guardian.  The guardian could
;;; clear the last known address field of a transport cell when
;;; it returns the transport cell to a client, but that doesn't
;;; really matter because that field will always be a fixnum.
;;;
;;; Names that begin with %% are not exported from this library.

(define-record-type %%transport-cell
  %%make-transport-cell
  transport-cell?
  (key %%transport-cell-key)    ; always an ephemeron
  (val transport-cell-value)
  (addr %%transport-cell-address %%transport-cell-address!))

;;; transport-cell? and transport-cell-value are defined by
;;; the record definition.

;;; The transport-cell-key procedure must return the key,
;;; not the ephemeron that wraps the key.  If those who
;;; call that procedure retain the key, that's their problem.
;;; If not, the ephemeron may be broken if the ephemeron turns
;;; out to be the only remaining reference to the key.
;;;
;;; Invariant:  The ephemeron encapsulated within a transport
;;; cell is referenced only by the transport cell itself.
;;; (The transport-cell-key procedure has to create a second
;;; reference to the ephemeron, but only for a brief instant.)
;;;
;;; Invariant:  The transport cell guardian will not retain
;;; any direct references to the key or to the ephemeron
;;; that encapsulates the key.  The key will remain accessible
;;; only through the transport cell.
;;;
;;; Caution:  Clients are free to retain direct references to
;;; the key, but that's their choice.  If a client retains
;;; the transport key and also creates another ephemeron
;;; encapsulating the key, then Larceny will be unable to
;;; reclaim the key's storage so long as there are multiple
;;; pointers to it, even if all of those pointers to the key
;;; are encapsulated within ephemerons.  SRFI 254 would allow
;;; the key to be reclaimed even if it is contained within
;;; multiple ephemerons, but Larceny won't be able to do that.

(define (transport-cell-key tc)
  (ephemeron-key (%%transport-cell-key tc)))

(define (transport-cell-broken? tc)
  (ephemeron-broken? (%%transport-cell-key tc)))

(define %%transport-cell-guardian-tag
  (list 'transport-cell-guardian))

(define (transport-cell-guardian? x)
  (and (procedure? x)
       (procedure/tag? x)
       (eq? (procedure-tag x)
            %%transport-cell-guardian-tag)))

(define (make-transport-cell-guardian)
  (let ((cells '()))
    (case-lambda/tag
     %%transport-cell-guardian-tag

     ;; When called with two arguments, this guardian adds
     ;; a new transport cell to its list of such cells.

     ((key val)
      (let* ((addr (object->reference-address key))
             (eph (make-ephemeron key val))
             (tc (%%make-transport-cell eph val addr)))
        (set! cells (cons tc cells))
        tc))

     ;; When called with no arguments, this guardian goes
     ;; through its list of cells, discarding broken cells
     ;; and searching for a transport cell whose key has
     ;; been moved.

     (()
      (let loop ((tcs cells))

        ;; After deleting this cell, which was (car tcs),
        ;; the loop can continue with tcs.

        (define (delete-this-cell!)
          (cond ((null? (cdr tcs))
                 ;; deleting the last one is tricky
                 (set! cells
                       (remove (lambda (x) (eq? x (car tcs)))
                               cells))
                 (set! tcs '()))
                (else
                 ;; deleting one in the middle
                 (let* ((tc (car tcs))
                        (other-tcs (cdr tcs))    ; always non-null
                        (next-tc (car other-tcs))
                        (more-tcs (cdr other-tcs)))
                   (set-car! tcs next-tc)
                   (set-cdr! tcs more-tcs)
                   ;; The loop can continue with tcs
                   ;; as the list of transport cells
                   ;; that have not yet been examined.
                   ))))

        (cond ((null? tcs)
               #f)
              ((ephemeron-broken? (%%transport-cell-key (car tcs)))
               (delete-this-cell!)
               (loop tcs))
              (else
               (let* ((tc (car tcs))
                      (key (transport-cell-key tc))
                      (old-address (%%transport-cell-address tc))
                      (new-address (object->reference-address key)))
                 (if (= old-address new-address)
                     (loop (cdr tcs))
                     (begin (delete-this-cell!)
                            tc))))))))))
