(define-library (srfi 254 ephemerons-and-guardians ephemerons)

  (export reference-barrier
          make-ephemeron
          ephemeron?
          ephemeron-key
          ephemeron-value
          ephemeron-broken?
          ephemeron-ref)

  (import (srfi 254)))

(define-library (srfi 254 ephemerons-and-guardians guardians)

  (export make-guardian
          guardian?)

  (import (srfi 254)))
