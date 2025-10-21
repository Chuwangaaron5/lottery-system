;; lottery-core.clar
;; A simple blockchain-based lottery implemented in Clarity.
;; No cross-contract calls. No trait usage.
;; Deterministic winner selection based on block-height and round.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants (errors and limits)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-constant ERR-NOT-OWNER u100)
(define-constant ERR-ROUND-OPEN u101)
(define-constant ERR-ROUND-NOT-OPEN u102)
(define-constant ERR-ZERO-PRICE u103)
(define-constant ERR-WRONG-PRICE u104)
(define-constant ERR-NO-TICKETS u105)
(define-constant ERR-ALREADY-DRAWN u106)
(define-constant ERR-NOT-CLOSED u107)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data variables
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Owner is set to the deployer (the tx-sender at deploy time)
(define-data-var owner principal tx-sender)

;; Configuration
(define-data-var ticket-price uint u0)

;; Round lifecycle
(define-data-var current-round uint u0)
(define-data-var round-open bool false)
(define-data-var round-open-height uint u0)

;; Accounting
(define-data-var ticket-count uint u0)
(define-data-var pot uint u0) ;; total STX collected for the round

;; Outcome
(define-data-var drawn bool false)
(define-data-var winner (optional principal) none)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data maps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; All tickets sold, indexed by (round, id) where id starts from u0
(define-map tickets
  {
    round: uint,
    id: uint
  }
  {
    buyer: principal
  }
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-private (only-owner)
  (if (is-eq tx-sender (var-get owner))
      (ok true)
      (err ERR-NOT-OWNER)))

(define-read-only (is-owner (p principal)) (ok (is-eq p (var-get owner))))

(define-read-only (contract-principal)
  ;; Get this contract's principal by evaluating tx-sender under as-contract
  (ok (as-contract tx-sender)))

(define-private (ensure-round-open)
  (if (var-get round-open)
      (ok true)
      (err ERR-ROUND-NOT-OPEN)))

(define-private (ensure-round-closed)
  (if (not (var-get round-open))
      (ok true)
      (err ERR-NOT-CLOSED)))

(define-private (ensure-not-drawn)
  (if (not (var-get drawn))
      (ok true)
      (err ERR-ALREADY-DRAWN)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public functions (mutating)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-public (set-ticket-price (price uint))
  (begin
    (try! (only-owner))
    (if (var-get round-open)
        (err ERR-ROUND-OPEN)
        (if (> price u0)
            (begin (var-set ticket-price price) (ok price))
            (err ERR-ZERO-PRICE)))))

(define-public (open-round)
  (begin
    (try! (only-owner))
    (if (var-get round-open)
        (err ERR-ROUND-OPEN)
        (if (> (var-get ticket-price) u0)
            (begin
              ;; prepare new round
              (var-set current-round (+ (var-get current-round) u1))
              (var-set round-open true)
              (var-set drawn false)
              (var-set winner none)
              (var-set ticket-count u0)
              (var-set pot u0)
              (var-set round-open-height u0)
              (ok (var-get current-round))
            )
            (err ERR-ZERO-PRICE)))))

(define-public (buy-ticket)
  (let
    (
      (price (var-get ticket-price))
(cp (as-contract tx-sender))
    )
    (if (var-get round-open)
        (if (> price u0)
(let ((transfer-result (stx-transfer? price tx-sender cp)))
              (match transfer-result
                ok-bool
                  (let
                    (
                      (id (var-get ticket-count))
                      (round (var-get current-round))
                    )
                    (begin
                      (map-set tickets {round: round, id: id} {buyer: tx-sender})
                      (var-set ticket-count (+ id u1))
                      (var-set pot (+ (var-get pot) price))
                      (ok id)
                    )
                  )
                err-code
                  (err ERR-WRONG-PRICE)))
            (err ERR-ZERO-PRICE))
        (err ERR-ROUND-NOT-OPEN))
  )
)

(define-public (close-round)
  (begin
    (try! (only-owner))
    (if (var-get round-open)
        (begin (var-set round-open false) (ok (var-get current-round)))
        (err ERR-ROUND-NOT-OPEN))))

(define-public (draw-winner)
  (let
    (
      (n (var-get ticket-count))
      (round (var-get current-round))
    )
    (if (not (var-get round-open))
        (if (not (var-get drawn))
            (if (> n u0)
                (let
                  (
                    (idx (mod (+ (var-get pot) (* n u13) (+ round u7)) n))
                    (t (unwrap-panic (map-get? tickets {round: round, id: (mod (+ (var-get pot) (* n u13) (+ round u7)) n)})))
                    (winner-principal (get buyer t))
                    (prize (var-get pot))
                    (cp (as-contract tx-sender))
                    (transfer-result (stx-transfer? prize cp winner-principal))
                  )
                  (match transfer-result
                    ok-bool
                      (begin
                        (var-set winner (some winner-principal))
                        (var-set drawn true)
                        (var-set pot u0)
                        (ok idx))
                    err-code (err ERR-WRONG-PRICE)))
                (err ERR-NO-TICKETS))
            (err ERR-ALREADY-DRAWN))
        (err ERR-NOT-CLOSED))
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Read-only interface
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-read-only (get-owner) (ok (var-get owner)))
(define-read-only (get-ticket-price) (ok (var-get ticket-price)))
(define-read-only (get-current-round) (ok (var-get current-round)))
(define-read-only (is-round-open) (ok (var-get round-open)))
(define-read-only (get-round-open-height) (ok (var-get round-open-height)))
(define-read-only (get-ticket-count) (ok (var-get ticket-count)))
(define-read-only (get-pot) (ok (var-get pot)))
(define-read-only (has-drawn) (ok (var-get drawn)))
(define-read-only (get-winner) (ok (var-get winner)))

(define-read-only (get-ticket-buyer (round uint) (id uint))
  (match (map-get? tickets {round: round, id: id})
    entry (ok (some (get buyer entry)))
    (ok none)
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Admin convenience
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-public (transfer-ownership (new-owner principal))
  (begin
    (try! (only-owner))
    (var-set owner new-owner)
    (ok true)))

(define-public (emergency-withdraw (amount uint) (recipient principal))
  (begin
    (try! (only-owner))
    (let ((cp (as-contract tx-sender))
          (transfer-result (stx-transfer? amount cp recipient)))
      (match transfer-result
        ok-bool (ok amount)
        err-code (err ERR-WRONG-PRICE)))))
