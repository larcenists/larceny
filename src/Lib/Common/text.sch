;;; Hacked version of kernel8.body.scm from SRFI 135 sample implementation.

;;; Copyright (C) William D Clinger (2016).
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

;;; Some additional changes were made at the start of 2027:
;;;     several comments were added
;;;     a hash field was added to the representation
;;;     that hash field encodes whether all characters are fixed-width
;;;         (this implements John Cowan's suggestion in issue #824)

($$trace "text")

(define (larceny:text-complain name . args)
  (error name
         (errmsg 'msg:illegalargs)
         args))

;;; 1-argument version for internal use

(define (%string->text s)
  (if (string? s)
      (text-tabulate (lambda (i) (string-ref s i))
                     (string-length s))
      (larceny:text-complain 'string->text s)))

;;; Maximum chunk size, in characters.

(define larceny:text-N 128)

;;; len is the total length of the text
;;; i0 is how many characters at the start of the first chunk
;;;     are not actually part of this text, but are present
;;;     because they were part of some text from which this
;;;     text was obtained (via subtext, for example)

(define (length&i0 len i0)
  (+ (* larceny:text-N len) i0))

;;; A portable implementation can't rely on inlining,
;;; but it can rely on macros.

#;
(define (length&i0.length k)
  (quotient k larceny:text-N))

#;
(define (length&i0.i0 k)
  (remainder k larceny:text-N))

(define-syntax length&i0.length
  (syntax-rules ()
   ((_ k)
    (quotient k larceny:text-N))))

(define-syntax length&i0.i0
  (syntax-rules ()
   ((_ k)
    (remainder k larceny:text-N))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; At the end of 2026, issue #824 was implemented by adding a
;;; hash field to the representation of records.
;;;
;;; A hash value is stored into that field whenever a new text
;;; is created.
;;;
;;; If the hash value is even, then all of the text's characters
;;; (including characters in the first chunk that aren't really
;;; part of the text) are of fixed width.  Since this file uses
;;; UTF-8, that would mean all characters occupy 1 byte.
;;;
;;; If the hash value is odd, then the text contains at least
;;; one character that occupies more than 1 byte.
;;; (That character might be in the part of the first chunk
;;; that isn't really part of this text.)
;;;
;;; To compute the hash in O(1) time, the hash value uses only
;;;     the true length of the text
;;;     all of the characters in the final chunk,
;;;         which might be the first chunk, in which case the
;;;         hash value does not depend on characters that are
;;;         not really part of the text being created;
;;;         in any case, the hash value does not depend on
;;;         characters at the end of the chunk that are not
;;;         really part of the text being created
;;;     whether all characters occupy 1 byte
;;;         (as implemented here, that takes time proportional
;;;         to the number of chunks, so the hash isn't really
;;;         created in O(1) time)
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define hash-bound 16777216) ; 2^24

(define (%hash-value len i0 chunks)
  (let* ((nchunks (vector-length chunks))
         (first   (vector-ref chunks 0))
         (last    (vector-ref chunks (- nchunks 1)))
         ;; number of characters in the text being created
         ;; plus the number of characters in the first chunk
         ;; that aren't really part of the text being created
         (nchars  (+ len i0))
         ;; True if all but the last chunk are entirely Ascii.
         (ascii-but-last?
          (let loop ((j 0))
            (let* ((sj  (vector-ref chunks j))
                   (sjn (bytevector-length sj)))
              (cond ((eq? sj last)
                     #t)
                    ((= sjn larceny:text-N)
                     (loop (+ j 1)))
                    (else #f))))))
    (call-with-values
        (lambda ()
          (let* ((nbytes (bytevector-length last))
                 (start (if (eq? first last) i0 0))
                 (end   (+ i0
                           (remainder len larceny:text-N))))
            (define (combine h byte i)
              ;; (write (list h byte i)) (newline)
              (if (and (<= start i)
                       (< i end))
                  (remainder (+ (* 33 h) byte) hash-bound)
                  h))
            ;; We have to examine every byte of the last chunk,
            ;; but we only hash on chars between start and end.
            (let loop ((i 0)   ; character index
                       (j 0)   ; byte index
                       (h len) ; hash being computed
                       (ascii? ascii-but-last?))
              (if (= j nbytes)
                  (values h ascii?)
                  (let ((byte (bytevector-u8-ref last j)))
                    (cond ((< byte 128)
                           (loop (+ i 1)
                                 (+ j 1)
                                 (combine h byte i)
                                 ascii?))
                          ((< byte #x0800)
                           (loop (+ i 1)
                                 (+ j 2)
                                 (combine h byte i)
                                 #f))
                          ((< byte #x10000)
                           (loop (+ i 1)
                                 (+ j 3)
                                 (combine h byte i)
                                 #f))
                          (else
                           (loop (+ i 1)
                                 (+ j 4)
                                 (combine h byte i)
                                 #f))))))))
      (lambda (h ascii?)
        (+ h h (if ascii? 0 1))))))

(define (text-hash txt)
  (if (text? txt)
      (larceny:text.hash txt)
      (larceny:text-complain 'text-hash txt)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

#;
(define-record-type larceny:text-rtd
  (new-text0 k chunks)
  text?
  (k      larceny:text.k)
  (chunks larceny:text.chunks))

(define larceny:text-rtd
  (make-rtd ':text
            '#((immutable k)
               (immutable chunks)
               (immutable hash))))

(define new-text0           (rtd-constructor larceny:text-rtd))
(define text?               (rtd-predicate   larceny:text-rtd))
(define larceny:text.k      (rtd-accessor    larceny:text-rtd 'k))
(define larceny:text.chunks (rtd-accessor    larceny:text-rtd 'chunks))
(define larceny:text.hash   (rtd-accessor    larceny:text-rtd 'hash))

(define (text-write txt p)
  (let* ((q (open-output-string))
         (s (begin (write (textual->string txt) q)
                   (get-output-string q))))
    (write-char (integer->char #x00ab) p)
    (write-string (substring s 1 (- (string-length s) 1)) p)
    (write-char (integer->char #x00bb) p)))

(rtd-printer-set! larceny:text-rtd text-write)

(define (%new-text len i0 chunks)
  (new-text0 (length&i0 len i0)
             chunks
             (%hash-value len i0 chunks)))

(define larceny:the-empty-text
  (%new-text 0 0 (vector (make-bytevector 0))))

;;; used by src/Compiler/common.imp.sch

(define larceny:text-inheritance-vector
  (vector-like-ref larceny:the-empty-text 0))

;;; text? is defined by the record definition above.

(define (text-length txt)
  (if (text? txt)
      (length&i0.length (larceny:text.k txt))
      (error "text-length: not a text" txt)))

(define (text-ref txt i)
  (if (and (text? txt)
           (exact-integer? i)
           (<= 0 i))
      (let* ((k      (larceny:text.k txt))
             (chunks (larceny:text.chunks txt))
	     #;(h      (text-hash txt))
             (len    (length&i0.length k))
             (i0     (length&i0.i0 k))
             (i+i0   (+ i i0))
             (j      (quotient i+i0 larceny:text-N))
             (ii     (remainder i+i0 larceny:text-N)))
        (if (< i len)
            (let* ((sj (vector-ref chunks j))
                   (sjn (bytevector-length sj)))
              (if #;(even? h)
		  (if (< j (- (vector-length chunks) 1))
                      (= sjn larceny:text-N)
                      (= sjn (remainder (+ i0 len) larceny:text-N)))
                  (integer->char (bytevector-u8-ref sj ii))
                  (%utf8-ref sj ii)))
            (error "text-ref: index out of range" txt i)))
      (error "text-ref: illegal arguments" txt i)))

;;; Non-checking versions for internal use.

(define (%text-length txt)
  (length&i0.length (larceny:text.k txt)))

(define (%text-ref txt i)
  (let* ((k      (larceny:text.k txt))
         (chunks (larceny:text.chunks txt))
         (len    (length&i0.length k))
         (i0     (length&i0.i0 k))
         (i+i0   (+ i i0))
         (j      (quotient i+i0 larceny:text-N))
         (ii     (remainder i+i0 larceny:text-N))
         (sj     (vector-ref chunks j))
         (sjn    (bytevector-length sj)))
    (if (if (< j (- (vector-length chunks) 1))
            (= sjn larceny:text-N)
            (= sjn (remainder (+ i0 len) larceny:text-N)))
        (integer->char (bytevector-u8-ref sj ii))
        (%utf8-ref sj ii))))

;;; Returns character i of the UTF-8.

(define (%utf8-ref bv i)
  (let loop ((j 0)     ; character index of (bytevector-u8-ref bv k)
             (k 0))    ; byte index into bv
    (if (= i j)
        (%utf8-char-at bv k)
        (let ((byte (bytevector-u8-ref bv k)))
          (cond ((< byte 128)
                 (loop (+ j 1) (+ k 1)))
                ((< byte #b11100000)
                 (loop (+ j 1) (+ k 2)))
                ((< byte #b11110000)
                 (loop (+ j 1) (+ k 3)))
                (else
                 (loop (+ j 1) (+ k 4))))))))

(define (%utf8-char-at bv k)
  (let ((byte (bytevector-u8-ref bv k)))
    (cond ((< byte 128)
           (integer->char byte))
          ((< byte #b11100000)
           (let* ((byte2 (bytevector-u8-ref bv (+ k 1)))
                  (bits1 (- byte  #b11000000))
                  (bits2 (- byte2 #b10000000))
                  (cp    (+ (* 64 bits1) bits2)))
             (integer->char cp)))
          ((< byte #b11110000)
           (let* ((byte2 (bytevector-u8-ref bv (+ k 1)))
                  (byte3 (bytevector-u8-ref bv (+ k 2)))
                  (bits1 (- byte  #b11100000))
                  (bits2 (- byte2 #b10000000))
                  (bits3 (- byte3 #b10000000))
                  (cp    (+ (* 64 64 bits1) (* 64 bits2) bits3)))
             (integer->char cp)))
          (else
           (let* ((byte2 (bytevector-u8-ref bv (+ k 1)))
                  (byte3 (bytevector-u8-ref bv (+ k 2)))
                  (byte4 (bytevector-u8-ref bv (+ k 3)))
                  (bits1 (- byte  #b11110000))
                  (bits2 (- byte2 #b10000000))
                  (bits3 (- byte3 #b10000000))
                  (bits4 (- byte4 #b10000000))
                  (cp    (+ (* 64 64 64 bits1)
                            (* 64 64 bits2)
                            (* 64 bits3)
                            bits4)))
             (integer->char cp))))))

;;; text-tabulate avoids side effects (in case proc returns more than once)

(define (text-tabulate proc len)
  (if (= 0 len)
      larceny:the-empty-text
      (let loop ((i len)       ; highest index that's been tabulated
                 (chunks '())
                 (bytes '()))
        (cond ((= 0 i)
               (%new-text len
                           0
                           (list->vector
                            (cons (list->bytevector bytes)
                                  chunks))))
              ((and (= 0 (remainder i larceny:text-N))
                    (not (null? bytes)))
               (loop i
                     (cons (list->bytevector bytes) chunks)
                     '()))
              (else
               (let* ((i-1 (- i 1))
                      (c (proc i-1)))
                 (if (char? c)
                     (let ((cp (char->integer c)))
                       (loop i-1
                             chunks
                             (cond ((< cp #x0080)
                                    (cons cp bytes))
                                   ((< cp #x0800)
                                    (let* ((bits1 (quotient cp 64))
                                           (bits2 (remainder cp 64))
                                           (byte1 (+ bits1 #b11000000))
                                           (byte2 (+ bits2 #b10000000)))
                                      (cons byte1 (cons byte2 bytes))))
                                   ((< cp #x10000)
                                    (let* ((bits1 (quotient cp (* 64 64)))
                                           (bits2 (quotient
                                                   (remainder cp (* 64 64))
                                                   64))
                                           (bits3 (remainder cp 64))
                                           (byte1 (+ bits1 #b11100000))
                                           (byte2 (+ bits2 #b10000000))
                                           (byte3 (+ bits3 #b10000000)))
                                      (cons byte1
                                            (cons byte2
                                                  (cons byte3 bytes)))))
                                   (else
                                    (let* ((bits1 (quotient cp (* 64 64 64)))
                                           (bits2 (quotient
                                                   (remainder cp (* 64 64 64))
                                                   (* 64 64)))
                                           (bits3 (quotient
                                                   (remainder cp (* 64 64))
                                                   64))
                                           (bits4 (remainder cp 64))
                                           (byte1 (+ bits1 #b11110000))
                                           (byte2 (+ bits2 #b10000000))
                                           (byte3 (+ bits3 #b10000000))
                                           (byte4 (+ bits4 #b10000000)))
                                      (cons byte1
                                            (cons byte2
                                                  (cons byte3
                                                        (cons byte4
                                                              bytes)))))))))
                     (error "text-tabulate: proc returned a non-character"
                            proc len c))))))))

;;; FIXME: should the fast case do something different
;;; if the length of the result is sufficiently small?
;;; Probably not: splitting a 100-character text into
;;; 100 1-character texts should be fast, and programmers
;;; can now use text-copy instead if they're worried about it.
;;;
;;; subtext is now defined only for texts; use subtextual
;;; if the first argument might be a string.

(define (subtext txt start end)
  (cond ((and (text? txt)
              (exact-integer? start)
              (exact-integer? end)
              (<= 0 start end))
         (%subtext txt start end))
#;      ((string? txt)
         (%string->text (substring txt start end)))
        (else
         (larceny:text-complain 'subtext txt start end))))

(define (%subtext txt start end)
  (let* ((k      (larceny:text.k txt))
         (chunks (larceny:text.chunks txt))
         (len    (length&i0.length k))
         (i0     (length&i0.i0 k))
         (i+i0   (+ start i0))
         (end+i0 (+ end i0))
         (len+i0 (+ len i0))
         (jstart (quotient i+i0 larceny:text-N))
         (jend   (quotient end+i0 larceny:text-N))
         (jlen   (quotient len larceny:text-N)))
    (if (<= end len)
        (cond ((= start end)
               larceny:the-empty-text)
              ((and (= 0 jstart)
                    (= jlen jend))
               ;; the fast case
               (%new-text (- end start) i+i0 chunks))
              (else
               (let* ((v (make-vector (+ 1 (- jend jstart)))))
                 (vector-copy-into-down! chunks jstart (+ jend 1) v 0)
                 (%new-text (- end start)
                            (remainder i+i0 larceny:text-N)
                            v))))
        (error "subtext: end out of range" txt start end))))

;;; There are a lot of special cases that could be exploited here:
;;;     share the characters of the longest text
;;;     share the characters of the longest run of texts
;;;         whose characters don't have to be copied
;;;             if (text-length txt1) is a multiple of N,
;;;                 and txt2 starts at offset 0,
;;;                 then txt1 and txt2 can be concatenated
;;;                 without copying any of their characters
;;;
;;; That's a partial list.
;;; It would be easy to spend more time detecting special cases
;;; than would be saved on average.
;;; In the interest of simplicity and reliability, this code
;;; currently implements only two special cases:
;;;     share the full chunks of the longest text
;;;         provided
;;;             it contains at least N characters
;;;             it contains at least half the characters of the result
;;;             its characters start at offset zero
;;;     share the full chunks of the first text
;;;         provided
;;;             it contains at least N characters
;;;             its characters start at offset zero

(define (textual-concatenate texts)
  (cond ((not (list? texts))
         (larceny:text-complain 'textual-concatenate texts))
        ((null? texts) larceny:the-empty-text)
        ((null? (cdr texts))
         (let ((txt (car texts)))
           (cond ((text? txt) txt)
                 ((string? txt)
                  (%string->text txt))
                 (else (larceny:text-complain 'textual-concatenate texts)))))
        (else
         (let loop ((items (reverse texts))
                    (real-texts '())
                    (n 0)
                    (longest #f)
                    (longest-length 0))
           (cond ((null? items)
                  (%text-concatenate-n real-texts n longest longest-length))
                 ((text? (car items))
                  (let* ((txt (car items))
                         (k (%text-length txt)))
                    (loop (cdr items)
                          (cons txt real-texts)
                          (+ n k)
                          (if (> k longest-length) txt longest)
                          (max k longest-length))))
                 ((string? (car items))
                  (loop (cons (%string->text (car items)) (cdr items))
                        real-texts n longest longest-length))
                 (else
                  (larceny:text-complain 'textual-concatenate texts)))))))

;;; All of the texts are really texts.  No strings.
;;; n is the length of the result.
;;; longest is #f or the longest of the texts, and
;;; longest-length is its length (or zero).

(define (%text-concatenate-n texts n longest longest-length)
  (if (and longest
           (> longest-length larceny:text-N)
           (< n (+ longest-length longest-length))
           (= 0 (length&i0.i0 (larceny:text.k longest))))
      (if (eq? longest (car texts))
          (%%text-concatenate-n texts n)
          (let loop ((texts texts)
                     (front '())
                     (front-length 0))
            (cond ((eq? longest (car texts))
                   (%%text-concatenate-front
                    (reverse front)
                    (%%text-concatenate-n texts (- n front-length))
                    front-length
                    n))
                  (else
                   (let ((txt (car texts)))
                     (loop (cdr texts)
                           (cons txt front)
                           (+ front-length (%text-length txt))))))))
      (%%text-concatenate-n texts n)))

;;; texts is a non-empty list of texts, with no strings.
;;; n is the length of the result.
;;;
;;; The text returned has a start index of zero.
;;;
;;; Special case:
;;; If the first text has a start index of zero,
;;; then its full chunks don't have to be copied.

(define (%%text-concatenate-n texts n)
  (if (= 0 n)
      larceny:the-empty-text
      (let* ((n/N     (quotient n larceny:text-N))
             (m       (remainder n larceny:text-N))
             (nchunks (+ n/N (if (= 0 m) 0 1)))
             (chunks  (make-vector nchunks 'bug-in-text-concatenate))
             (txt (car texts))
             (k   (larceny:text.k txt))
             (len (length&i0.length k))
             (i0  (length&i0.i0 k)))
        (if (and (> len larceny:text-N)
                 (= 0 i0))
            (let* ((j (quotient len larceny:text-N))
                   (ti (* j larceny:text-N))
                   (chunks0 (larceny:text.chunks txt)))
              (vector-copy-into-down! chunks0 0 j chunks 0)
              (%%text-concatenate-finish n 0 chunks j texts ti))
            (%%text-concatenate-finish n 0 chunks 0 texts 0)))))

;;; All of the texts are really texts.  No strings.
;;; The second argument is a text that starts at offset zero.
;;; k is the total length of the texts passed as first argument.
;;; n is the length of the result.
;;;
;;; Returns the texts concatenated with the second argument,
;;; without copying any chunks of the second argument.

(define (%%text-concatenate-front texts txt k n)
  (let* ((k/N     (quotient k larceny:text-N))
         (mk      (remainder k larceny:text-N))
         (i0      (if (= 0 mk)                 ; start offset for result
                      0
                      (- larceny:text-N mk)))
         (kchunks (+ k/N (if (= 0 mk) 0 1)))   ; number of new chunks
         (n-k     (- n k))
         (n-k/N   (quotient n-k larceny:text-N))
         (m       (remainder n-k larceny:text-N))
         (nchunks (+ kchunks
                     n-k/N
                     (if (= 0 m) 0 1)))
         (chunks  (make-vector nchunks 'bug-in-text-concatenate))
         (chunks2 (larceny:text.chunks txt)))

    ;; copy extant chunks

    (vector-copy-into-down! chunks2 0 (- nchunks kchunks) chunks kchunks)

    (%%text-concatenate-finish n i0 chunks 0 texts 0)))

;;; Given:
;;;
;;;     n      : the length of a text to be created
;;;     i0     : start offset for the text to be created
;;;     chunks : the vector of chunks for that new text
;;;     j      : vector index of first uninitialized chunk
;;;     texts  : a non-empty list of texts to be copied into the chunks
;;;     ti     : index of first uncopied character in the first text
;;;
;;; Creates new chunks as necessary, copies the texts into those chunks
;;; and returns a new text.
;;; The given texts may not fill the chunks because the chunks
;;; of some shared text may already have been copied into some
;;; tail of the chunks vector.

(define (%%text-concatenate-finish n i0 chunks j texts ti)
  (let loop ((texts (cdr texts))
             (txt (car texts))
             (j j)    ; index into chunks
             (k i0)   ; index into (vector-ref chunks j)
             (ti ti)  ; index into txt
             (bytes (make-list i0 0))) ; bytes being collected for next chunk
    (cond ((= k larceny:text-N)
           (let ((bv (list->bytevector (reverse bytes))))
             (vector-set! chunks j bv))
           (loop texts txt (+ j 1) 0 ti '()))
          ((= ti (%text-length txt))
           (if (null? texts)
               (begin (if (not (null? bytes))
                          (let ((bv (list->bytevector (reverse bytes))))
                            (vector-set! chunks j bv)))
                      (%new-text n i0 chunks))
               (loop (cdr texts) (car texts) j k 0 bytes)))
          (else
           (let* ((cp (char->integer (%text-ref txt ti)))
                  (bytes (cond ((< cp #x0080)
                                (cons cp bytes))
                               ((< cp #x0800)
                                (let* ((bits1 (quotient cp 64))
                                       (bits2 (remainder cp 64))
                                       (byte1 (+ bits1 #b11000000))
                                       (byte2 (+ bits2 #b10000000)))
                                  (cons byte2 (cons byte1 bytes))))
                               ((< cp #x10000)
                                (let* ((bits1 (quotient cp (* 64 64)))
                                       (bits2 (quotient
                                               (remainder cp (* 64 64))
                                               64))
                                       (bits3 (remainder cp 64))
                                       (byte1 (+ bits1 #b11100000))
                                       (byte2 (+ bits2 #b10000000))
                                       (byte3 (+ bits3 #b10000000)))
                                  (cons byte3
                                        (cons byte2
                                              (cons byte1 bytes)))))
                               (else
                                (let* ((bits1 (quotient cp (* 64 64 64)))
                                       (bits2 (quotient
                                               (remainder cp (* 64 64 64))
                                               (* 64 64)))
                                       (bits3 (quotient
                                               (remainder cp (* 64 64))
                                               64))
                                       (bits4 (remainder cp 64))
                                       (byte1 (+ bits1 #b11110000))
                                       (byte2 (+ bits2 #b10000000))
                                       (byte3 (+ bits3 #b10000000))
                                       (byte4 (+ bits4 #b10000000)))
                                  (cons byte4
                                        (cons byte3
                                              (cons byte2
                                                    (cons byte1
                                                          bytes)))))))))
             (loop texts txt j (+ k 1) (+ ti 1) bytes))))))
