(library (srfi :254 ephemerons-and-guardians ephemerons)

  (export reference-barrier
          make-ephemeron
          ephemeron?
          ephemeron-key
          ephemeron-value
          ephemeron-broken?
          ephemeron-ref)

  (import (srfi 254)))

(library (srfi :254 ephemerons-and-guardians guardians)

  (export make-guardian
          guardian?)

  (import (srfi 254)))

(library (srfi :254 ephemerons-and-guardians transport-cell-guardians)

  (export
    current-hash
    make-transport-cell-guardian
    transport-cell-guardian?
    transport-cell?
    transport-cell-key
    transport-cell-value
    transport-cell-broken?)

  (import (srfi 254)))
