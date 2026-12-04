;;; Copyright (C) John Cowan (2015). All Rights Reserved.
;;; 
;;; Permission is hereby granted, free of charge, to any person
;;; obtaining a copy of this software and associated documentation
;;; files (the "Software"), to deal in the Software without
;;; restriction, including without limitation the rights to use,
;;; copy, modify, merge, publish, distribute, sublicense, and/or
;;; sell copies of the Software, and to permit persons to whom the
;;; Software is furnished to do so, subject to the following
;;; conditions:
;;; 
;;; The above copyright notice and this permission notice shall be
;;; included in all copies or substantial portions of the Software.
;;; 
;;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
;;; EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES
;;; OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
;;; NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT
;;; HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY,
;;; WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
;;; FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR
;;; OTHER DEALINGS IN THE SOFTWARE. 

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; John Cowan's reference implementation has been modified by
;;; making all three fields of the record into mutable fields.
;;; The mutators are not exported, so they can only be used by
;;; this file.
;;;
;;; The exported procedures have also been modified to detect
;;; major garbage collections.
;;;
;;; Finally, ephemerons whose key and datum are eq? have been
;;; special-cased.
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define same-as-key (list 'same-as-key))

(define-record-type <ephemeron>
  (%make-ephemeron key datum broken?)
  ephemeron?
  (key %ephemeron-key %ephemeron-key!)
  (datum %ephemeron-datum %ephemeron-datum!)
  (broken? %ephemeron-broken? %ephemeron-broken!))

(define (make-ephemeron key datum)
  (if (> (counter) next-breaking)
      (break-ephemera!))
  (if (eq? key datum)
      (%make-ephemeron key same-as-key #f)
      (%make-ephemeron key datum #f)))

(define (ephemeron-key x)
  (if (> (counter) next-breaking)
      (break-ephemera!))
  (%ephemeron-key x))

(define (ephemeron-datum x)
  (if (> (counter) next-breaking)
      (break-ephemera!))
  (let ((result (%ephemeron-datum x)))
    (if (eq? result same-as-key)
        (%ephemeron-key x)
        result)))

(define (ephemeron-broken? x)
  (if (> (counter) next-breaking)
      (break-ephemera!))
  (%ephemeron-broken? x))

;;; The specification of reference-barrier in SRFI 124 makes no
;;; sense at all, and the only implementation given is this one:
;;;
;;;     (define (reference-barrier key) #t)
;;;
;;; I believe the intended purpose of reference-barrier is to
;;; prevent its argument from becoming unreachable until after
;;; the reference-barrier procedure returns.  The implementation
;;; quoted above doesn't accomplish that, because it is trivial
;;; for an optimizing compiler to replace all calls to that
;;; implementation of the reference-barrier procedure by the
;;; constant #t.
;;;
;;; So the reference-barrier procedure needs to refer to its
;;; argument in some way that can't have any side effects,
;;; but in such a way as to prevent an optimizing compiler
;;; from recognizing that it has no side effects.
;;;
;;; In Larceny, the reference-barrier can accomplish that
;;; by passing its argument to some side-effect-free primitive
;;; that Twobit will never know anything about.

;;; This procedure does nothing, but should be complicated
;;; enough to keep the Twobit compiler from figuring that out.

(define (keep-live x)
  (if (= (.internal:machine-address x)
	 (current-second))
      (keep-live (- (current-second) 1e6))
      #!unspecified))

(define reference-barrier
  (lambda (obj)
    (keep-live obj)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; End of John Cowan's reference implementation, as modified
;;; for Larceny.
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; Breaking ephemerons is expensive in Larceny, on the order of
;;; several major garbage collections.  To reduce that overhead
;;; to a fraction of runtime at most 1/N, ephemerons are broken
;;; only after N major garbage collections have been performed.
;;; Furthermore the overhead is avoided altogether in programs
;;; that don't import (srfi 124) or (srfi 254).

;;; The details of that policy depend upon which collector
;;; we're using.

(define (using-this-collector? tech)
  (if (memq tech (features))
      #t
      #f))

(define (using-stop-and-copy-collector?)
  (using-this-collector? 'stop-and-copy))

(define (using-generational-collector?)
  (using-this-collector? 'generational))

(define (using-regional-collector?)
  (using-this-collector? 'regional))

(define gcs-between-breaking 10)    ; default if we don't know which gc

(define counter
  (cond ((using-stop-and-copy-collector?)
	 (set! gcs-between-breaking 5)
	 major-gc-counter)
	((using-generational-collector?)
	 (set! gcs-between-breaking 2)
	 major-gc-counter)
	((using-regional-collector?)
	 (set! gcs-between-breaking 1000)
	 gc-counter)
	(else
	 major-gc-counter)))

(define next-breaking
  (+ (counter)
     gcs-between-breaking))

(define (break-ephemera!)

  (define (break-ephemeron! e)
    (%ephemeron-broken! e #t)
    (%ephemeron-key!    e #f)
    (%ephemeron-datum!  e #f))

  (let* ((v1 (sro 1 -1 1))
         (v3 (sro 3 -1 1))
         (v5 (sro 5 -1 1))
         (rl (sro 3  5 -1))
         (ht (make-eq-hashtable)))

    (define (walk-singly-referenced! x)
      (if (hashtable-contains? ht x)
          (break-ephemeron! (hashtable-ref ht x #f))))

    ;; ht will contain all ephemerons indexed by key

    (vector-for-each (lambda (x)
                       (if (ephemeron? x)
                           (hashtable-set! ht (%ephemeron-key x) x)))
                     ;; all record-like objects
                     rl)

    (vector-for-each walk-singly-referenced! v1)
    (vector-for-each walk-singly-referenced! v3)
    (vector-for-each walk-singly-referenced! v5))

  (set! next-breaking
        (+ (counter)
           gcs-between-breaking)))

