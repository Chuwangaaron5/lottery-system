;; lottery-utils.clar
;; Independent helpers for the lottery project.
;; NOTE: No cross-contract calls, no traits - purely standalone utilities.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-constant ERR-BOUNDS u400)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Pure utility functions (read-only)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-read-only (u-min (a uint) (b uint))
  (ok (if (< a b) a b)))

(define-read-only (u-max (a uint) (b uint))
  (ok (if (> a b) a b)))

(define-read-only (clamp (x uint) (lo uint) (hi uint))
  (if (<= lo hi)
      (ok (if (< x lo) lo (if (> x hi) hi x)))
      (err ERR-BOUNDS)))

(define-read-only (within (x uint) (lo uint) (hi uint))
  (if (<= lo hi)
      (ok (and (>= x lo) (<= x hi)))
      (err ERR-BOUNDS)))

(define-read-only (is-zero (x uint)) (ok (is-eq x u0)))
(define-read-only (is-nonzero (x uint)) (ok (> x u0)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Small math helpers (wrapping-safe by design of uint domain)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-read-only (uadd (a uint) (b uint)) (ok (+ a b)))
(define-read-only (usub (a uint) (b uint))
  (if (>= a b)
      (ok (- a b))
      (err ERR-BOUNDS)))

(define-read-only (umul (a uint) (b uint)) (ok (* a b)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Sequence helpers over a fixed-size range
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Sum the integers from lo..hi inclusive (lo <= hi), result as uint
(define-read-only (sum-range (lo uint) (hi uint))
  (if (<= lo hi)
      (ok (/ (* (+ lo hi) (+ (- hi lo) u1)) u2))
      (err ERR-BOUNDS)))

;; Compute an index from a seed by modulo n (n > 0)
(define-read-only (index-from-seed (seed uint) (n uint))
  (if (> n u0)
      (ok (mod seed n))
      (err ERR-BOUNDS)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Deterministic demo selector
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Select index from block-height and round the same way as lottery-core
(define-read-only (demo-pick (round uint) (n uint) (pot uint) (tickets uint))
  (if (> n u0)
      (ok (mod (+ pot (* tickets u13) (+ round u7)) n))
      (err ERR-BOUNDS)))
