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
;;; The Chez-specific procedures that had to be replaced are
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
     ((a b c d)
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
;;; End of Larceny-specific semi-equivalents for Chez-specific procedures.
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Reference barrier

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
;;
;; The sample implementation of SRFI 254 is pretty silly,
;; possibly to avoid using the wretched record system of R6RS.

(define $guardian (string-copy "guardian"))

(define make-guardian
  (lambda ()
    (let ((g ($make-guardian)))
      (make-wrapper-procedure
       (case-lambda
	((a b c d) (g a b c d))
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

#|

;; Transport guardians

(define current-hash
  (let ((w (fixnum-width)))
    (lambda (obj)
      (fxrotate-bit-field (object->reference-address obj)
			  0 (fx- w 1) (fx- w 4)))))

(define $transport-cell-guardian (string-copy "transport-cell-guardian"))

(define make-transport-cell-guardian
  (lambda ()
    (let ((g ($make-guardian)))
      (make-wrapper-procedure
       (case-lambda
        ((key value)
         (let ((tc (weak-cons key value)))
           (unless (immediate? key)
             (g (weak-cons tc #f))
             tc)))
        (()
         (let f ((m (g)))
	   (and m
		(cond
		 ((bwp-object? (car m))
		  (f (g)))
		 (else
		  (g m)
		  (car m)))))))
       #;5
       $transport-cell-guardian))))

(define (transport-cell-guardian? g)
  (and (wrapper-procedure? g)
       (eq? (wrapper-procedure-data g) $transport-cell-guardian)))

(define transport-cell?
  (lambda (obj)
    (weak-pair? obj)))

(define transport-cell-key
  (lambda (tc)
    (assert (weak-pair? tc))
    (let ((key (car tc)))
      (and (not (bwp-object? key)) key))))

(define transport-cell-value
  (lambda (tc)
    (assert (weak-pair? tc))
    (cdr tc)))

(define transport-cell-broken?
  (lambda (tc)
    (assert (weak-pair? tc))
    (bwp-object? (car tc))))

;; Implementation

(define immediate?
  (lambda (x)
    (or (fixnum? x) ($immediate? x)))))

|#
