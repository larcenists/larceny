(define-library (srfi 254 ephemerons-and-guardians)

  (export reference-barrier
          make-ephemeron
          ephemeron?
          ephemeron-key
          ephemeron-value
          ephemeron-broken?
          ephemeron-ref
	  
          make-guardian
          guardian?)

  (import (srfi not254)))
