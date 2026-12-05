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
;;; SRFI 254 contains two numbered stipulations, which state
;;; invariants that must hold within any implementation of
;;; SRFI 254.  The second of those numbered stipulations is
;;; not true of Larceny, as demonstrated by the test program in
;;; lib/SRFI/test/srfi-254-stipulation2.sps7
;;; (In all likelihoood, that stipulation is not true in any
;;; implementation of Scheme that uses a generational garbage
;;; collector.)
;;;
;;; I (Will) suspected SRFI 254's second numbered stipulation
;;; was just a mistake, but a rather interesting conversation
;;; on the SRFI 254 mailing list revealed that the stipulation
;;; was intended, but was also intended to be interpreted by
;;; using the words "location" and "moved" to have meanings
;;; that are rather different from what those words mean in
;;; the R*RS documents, in the world of denotational semantics,
;;; and in the garbage collection community.  At the same time,
;;; the author of SRFI 254 continues to insist SRFI 254 uses
;;; those words to mean exactly what they mean within the R*RS
;;; documents, within the denotational semantics of Scheme,
;;; and within the garbage collection community.
;;;
;;; I have come to regard the author's position as incoherent.
;;; He regards my opinion as condescending.  Whatever.  It is
;;; clear, however, that I cannot make sense of what the author
;;; of SRFI 254 thinks that document is intended to be saying.
;;; It is also clear that the second numbered stipulation of
;;; SRFI 254 does not hold in Larceny when the words "location"
;;; and "moved" have what I (Will) believe to be their standard
;;; meanings.  Furthermore, it is a fact that I (Will) have
;;; been doing research in formal semantics and in garbage
;;; collection for nigh upon 50 years, that I wrote the
;;; formal semantics that, with a few minor additions, appears
;;; with the R7RS (small) document, and that I wrote the
;;; original version (in other documents) of most of the R7RS
;;; prose that mentions the word "location".  It is therefore
;;; highly unlikely that the author of SRFI 254 will succeed
;;; in convincing me that I do not understand the accepted
;;; technical meanings of "location" and "moved" in contexts
;;; of formal semantics or garbage collection.
;;;
;;; It is therefore impossible for Larceny to support SRFI 254.
;;;
;;; Larceny can, however, support these two libraries:
;;;
;;;     (srfi 254 ephemerons-and-guardians ephemerons)
;;;     (srfi 254 ephemerons-and-guardians guardians)
;;;
;;; Neither of those library names are mentioned by SRFI 254,
;;; although SRFI 254 does mention two library names differing
;;; from the above by substituting a colonic :254 for 254.
;;; For the time being, those two libraries will import the
;;; (srfi not254) library defined here.  It is to be expected
;;; that the library defined here will eventually be given a
;;; different name, possibly when its implemention of transport
;;; cell guardians (or some similar concept) becomes compatible
;;; with the specification given by some document that has yet
;;; to be written.
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-library (srfi not254)

  (export
    reference-barrier
    make-ephemeron
    ephemeron?
    ephemeron-key
    ephemeron-value
    ephemeron-broken?
    ephemeron-ref

    make-guardian
    guardian?

    current-hash
    make-transport-cell-guardian
    transport-cell-guardian?
    transport-cell?
    transport-cell-key
    transport-cell-value
    transport-cell-broken?

)

  (import (scheme base)
          (scheme case-lambda)
          (only (scheme fixnum) fxbit-field-rotate fx-width fx-)
          (only (scheme list) filter remove)
          (srfi 124) ; ephemerons
          (srfi 229) ; tagged procedures

          ;; SRFI 254 is, by nature, highly implementation-dependent.

          (primitives
           assert
           .internal:machine-address
           filter
           current-second
           procedure-ref
           vector-like?
           bytevector-like?
           )
)

  (include "254.body.scm"))
