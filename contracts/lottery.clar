;; lottery.clar
;; NFT Lottery with tickets represented as NFTs (Clarity 3.0)

;; ------------------ ERRORS ------------------
(define-constant ERR-NOT-OWNER u100)
(define-constant ERR-LOTTERY-CLOSED u101)
(define-constant ERR-LOTTERY-OPEN u102)
(define-constant ERR-NO-TICKETS u103)
(define-constant ERR-ALREADY-DRAWN u104)
(define-constant ERR-MINT-FAILED u105)

;; ------------------ NFT ---------------------
(define-non-fungible-token lottery-ticket uint)

;; ------------------ STATE -------------------
(define-data-var contract-owner principal tx-sender)
(define-data-var lottery-open bool false)
(define-data-var start-block uint u0)
(define-data-var end-block uint u0)
(define-data-var next-ticket-id uint u1)
(define-data-var total-tickets uint u0)
(define-data-var winner-ticket-id (optional uint) none)

(define-map index->ticket {i: uint} {ticket: uint})
(define-map ticket-owner {ticket: uint} {owner: principal})

;; ------------------ HELPERS -----------------
(define-private (is-owner (p principal))
  (is-eq p (var-get contract-owner)))

(define-read-only (get-lottery-open) (var-get lottery-open))
(define-read-only (get-total-tickets) (var-get total-tickets))
(define-read-only (get-winner-ticket) (var-get winner-ticket-id))

(define-read-only (get-ticket-owner (ticket-id uint))
  (match (map-get? ticket-owner {ticket: ticket-id})
    entry (ok (get owner entry))
    (err ERR-NO-TICKETS)))

;; ------------------ ADMIN -------------------
(define-public (start-lottery (duration uint))
  (begin
    (asserts! (is-owner tx-sender) (err ERR-NOT-OWNER))
    (asserts! (not (var-get lottery-open)) (err ERR-LOTTERY-OPEN))
    (var-set lottery-open true)
    (var-set start-block stacks-block-height)
    (var-set end-block (+ stacks-block-height duration))
    (var-set total-tickets u0)
    (var-set winner-ticket-id none)
    (ok true)))

(define-public (close-lottery)
  (begin
    (asserts! (is-owner tx-sender) (err ERR-NOT-OWNER))
    (var-set lottery-open false)
    (ok true)))

;; ------------------ PARTICIPANTS ------------
(define-public (enter-lottery)
  (begin
    (asserts! (var-get lottery-open) (err ERR-LOTTERY-CLOSED))
    (let ((ticket-id (var-get next-ticket-id)))
      (unwrap! (nft-mint? lottery-ticket ticket-id tx-sender) (err ERR-MINT-FAILED))
      (map-set ticket-owner {ticket: ticket-id} {owner: tx-sender})
      (map-set index->ticket {i: (var-get total-tickets)} {ticket: ticket-id})
      (var-set next-ticket-id (+ ticket-id u1))
      (var-set total-tickets (+ (var-get total-tickets) u1))
      (ok ticket-id))))


;; ------------------ DRAW WINNER -------------
(define-public (draw-winner (seed uint))
  (begin
    (asserts! (is-owner tx-sender) (err ERR-NOT-OWNER))
    (asserts! (> (var-get total-tickets) u0) (err ERR-NO-TICKETS))
    (asserts! (is-none (var-get winner-ticket-id)) (err ERR-ALREADY-DRAWN))
    (let ((count (var-get total-tickets)))
      ;; "Randomness": (stacks-block-height + seed) mod count
      (let ((rand (mod (+ stacks-block-height seed) count)))
        (let ((ticket (get ticket (unwrap-panic (map-get? index->ticket {i: rand})))))
          (var-set winner-ticket-id (some ticket))
          (var-set lottery-open false)
          (ok ticket))))))


