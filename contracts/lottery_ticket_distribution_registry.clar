;; title: lottery_ticket_distribution_registry
;; version: 1.0.0
;; summary: Smart contract for Lottery Ticket Distribution Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-INVALID-TICKET (err u400))
(define-constant ERR-ALREADY-CLAIMED (err u409))
(define-constant ERR-DISTRIBUTION-CLOSED (err u410))

(define-data-var total-tickets-issued uint u0)
(define-data-var active-distribution-id uint u0)
(define-data-var distribution-closed bool false)

(define-map distributions
  { distribution-id: uint }
  {
    creator: principal,
    total-tickets: uint,
    claimed-count: uint,
    created-at: uint,
    status: (string-ascii 20)
  }
)

(define-map tickets
  { ticket-id: uint }
  {
    distribution-id: uint,
    owner: principal,
    claimed: bool,
    created-at: uint
  }
)

(define-map ticket-claims
  { ticket-id: uint }
  {
    claimant: principal,
    claimed-at: uint
  }
)

(define-read-only (get-distribution (distribution-id uint))
  (map-get? distributions { distribution-id: distribution-id })
)

(define-read-only (get-ticket (ticket-id uint))
  (map-get? tickets { ticket-id: ticket-id })
)

(define-read-only (get-total-issued-tickets)
  (var-get total-tickets-issued)
)

(define-public (create-distribution (total-tickets uint))
  (let ((new-dist-id (+ (var-get active-distribution-id) u1)))
    (if (is-eq tx-sender CONTRACT-OWNER)
      (begin
        (map-set distributions
          { distribution-id: new-dist-id }
          {
            creator: tx-sender,
            total-tickets: total-tickets,
            claimed-count: u0,
            created-at: burn-block-height,
            status: "active"
          }
        )
        (var-set active-distribution-id new-dist-id)
        (ok new-dist-id)
      )
      ERR-UNAUTHORIZED
    )
  )
)

(define-public (issue-tickets (distribution-id uint) (ticket-count uint) (recipient principal))
  (let ((dist (map-get? distributions { distribution-id: distribution-id })))
    (if (is-none dist)
      ERR-NOT-FOUND
      (if (is-eq tx-sender CONTRACT-OWNER)
        (let ((next-ticket-id (+ (var-get total-tickets-issued) u1)))
          (begin
            (map-set tickets
              { ticket-id: next-ticket-id }
              {
                distribution-id: distribution-id,
                owner: recipient,
                claimed: false,
                created-at: burn-block-height
              }
            )
            (var-set total-tickets-issued (+ (var-get total-tickets-issued) ticket-count))
            (ok next-ticket-id)
          )
        )
        ERR-UNAUTHORIZED
      )
    )
  )
)

(define-public (claim-ticket (ticket-id uint))
  (let ((ticket (map-get? tickets { ticket-id: ticket-id })))
    (if (is-none ticket)
      ERR-NOT-FOUND
      (let ((ticket-data (unwrap-panic ticket)))
        (if (get claimed ticket-data)
          ERR-ALREADY-CLAIMED
          (if (is-eq tx-sender (get owner ticket-data))
            (begin
              (map-set tickets
                { ticket-id: ticket-id }
                (merge ticket-data { claimed: true })
              )
              (map-set ticket-claims
                { ticket-id: ticket-id }
                {
                  claimant: tx-sender,
                  claimed-at: burn-block-height
                }
              )
              (ok true)
            )
            ERR-UNAUTHORIZED
          )
        )
      )
    )
  )
)

(define-public (close-distribution (distribution-id uint))
  (let ((dist (map-get? distributions { distribution-id: distribution-id })))
    (if (is-none dist)
      ERR-NOT-FOUND
      (if (is-eq tx-sender CONTRACT-OWNER)
        (begin
          (map-set distributions
            { distribution-id: distribution-id }
            (merge (unwrap-panic dist) { status: "closed" })
          )
          (var-set distribution-closed true)
          (ok true)
        )
        ERR-UNAUTHORIZED
      )
    )
  )
)
