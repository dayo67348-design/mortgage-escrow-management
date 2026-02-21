;; title: mortgage_escrow_management
;; version: 1.0.0
;; summary: Smart contract for Mortgage Escrow Management

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-UNAUTHORIZED (err u102))
(define-constant ERR-INSUFFICIENT-BALANCE (err u103))
(define-constant ERR-INVALID-AMOUNT (err u104))
(define-constant ERR-ESCROW-CLOSED (err u105))
(define-constant ERR-NOT-READY-FOR-RELEASE (err u106))
(define-constant ERR-INVALID-STATUS (err u107))

(define-data-var escrow-counter uint u0)
(define-data-var total-escrow-value uint u0)

(define-map escrow-accounts
  { escrow-id: uint }
  {
    borrower: principal,
    lender: principal,
    property-address: (string-ascii 256),
    escrow-amount: uint,
    status: (string-ascii 20),
    created-at: uint,
    release-conditions-met: bool,
    released-at: uint
  }
)

(define-map escrow-deposits
  { escrow-id: uint, depositor: principal }
  {
    amount: uint,
    deposit-date: uint
  }
)

(define-map escrow-releases
  { escrow-id: uint, recipient: principal }
  {
    amount: uint,
    release-date: uint,
    purpose: (string-ascii 128)
  }
)

(define-map agent-approvals
  { escrow-id: uint, agent: principal }
  {
    approval-granted: bool,
    approval-date: uint
  }
)

(define-read-only (get-escrow-details (escrow-id uint))
  (map-get? escrow-accounts { escrow-id: escrow-id })
)

(define-read-only (get-escrow-balance (escrow-id uint))
  (match (map-get? escrow-accounts { escrow-id: escrow-id })
    escrow (ok (get escrow-amount escrow))
    (err u404)
  )
)

(define-read-only (get-deposit-history (escrow-id uint) (depositor principal))
  (map-get? escrow-deposits { escrow-id: escrow-id, depositor: depositor })
)

(define-read-only (is-agent-approved (escrow-id uint) (agent principal))
  (match (map-get? agent-approvals { escrow-id: escrow-id, agent: agent })
    approval (ok (get approval-granted approval))
    (err u404)
  )
)

(define-read-only (get-total-escrow-value)
  (ok (var-get total-escrow-value))
)

(define-public (create-escrow (borrower principal) (lender principal) (property-address (string-ascii 256)) (initial-amount uint))
  (let ((new-escrow-id (+ (var-get escrow-counter) u1)))
    (if (> initial-amount u0)
      (begin
        (map-set escrow-accounts
          { escrow-id: new-escrow-id }
          {
            borrower: borrower,
            lender: lender,
            property-address: property-address,
            escrow-amount: initial-amount,
            status: "open",
            created-at: burn-block-height,
            release-conditions-met: false,
            released-at: u0
          }
        )
        (var-set escrow-counter new-escrow-id)
        (var-set total-escrow-value (+ (var-get total-escrow-value) initial-amount))
        (ok new-escrow-id)
      )
      ERR-INVALID-AMOUNT
    )
  )
)

(define-public (deposit-to-escrow (escrow-id uint) (amount uint))
  (let ((escrow (map-get? escrow-accounts { escrow-id: escrow-id })))
    (if (is-some escrow)
      (if (and (> amount u0) (is-eq (get status (unwrap-panic escrow)) "open"))
        (let ((current-amount (get escrow-amount (unwrap-panic escrow))))
          (map-set escrow-accounts
            { escrow-id: escrow-id }
            (merge (unwrap-panic escrow) { escrow-amount: (+ current-amount amount) })
          )
          (map-set escrow-deposits
            { escrow-id: escrow-id, depositor: tx-sender }
            {
              amount: amount,
              deposit-date: burn-block-height
            }
          )
          (var-set total-escrow-value (+ (var-get total-escrow-value) amount))
          (ok true)
        )
        ERR-INVALID-AMOUNT
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (approve-escrow-agent (escrow-id uint) (agent principal))
  (let ((escrow (map-get? escrow-accounts { escrow-id: escrow-id })))
    (if (is-some escrow)
      (if (or (is-eq tx-sender (get lender (unwrap-panic escrow))) (is-eq tx-sender CONTRACT-OWNER))
        (begin
          (map-set agent-approvals
            { escrow-id: escrow-id, agent: agent }
            {
              approval-granted: true,
              approval-date: burn-block-height
            }
          )
          (ok true)
        )
        ERR-UNAUTHORIZED
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (mark-conditions-met (escrow-id uint))
  (let ((escrow (map-get? escrow-accounts { escrow-id: escrow-id })))
    (if (is-some escrow)
      (if (or (is-eq tx-sender (get lender (unwrap-panic escrow))) (is-eq tx-sender CONTRACT-OWNER))
        (begin
          (map-set escrow-accounts
            { escrow-id: escrow-id }
            (merge (unwrap-panic escrow) { release-conditions-met: true })
          )
          (ok true)
        )
        ERR-UNAUTHORIZED
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (release-escrow-funds (escrow-id uint) (recipient principal) (amount uint) (purpose (string-ascii 128)))
  (let ((escrow (map-get? escrow-accounts { escrow-id: escrow-id })))
    (if (is-some escrow)
      (if (is-eq tx-sender CONTRACT-OWNER)
        (if (and (get release-conditions-met (unwrap-panic escrow)) (is-eq (get status (unwrap-panic escrow)) "open"))
          (if (<= amount (get escrow-amount (unwrap-panic escrow)))
            (let ((new-amount (- (get escrow-amount (unwrap-panic escrow)) amount)))
              (map-set escrow-accounts
                { escrow-id: escrow-id }
                (merge (unwrap-panic escrow) { escrow-amount: new-amount, status: (if (is-eq new-amount u0) "closed" "open"), released-at: burn-block-height })
              )
              (map-set escrow-releases
                { escrow-id: escrow-id, recipient: recipient }
                {
                  amount: amount,
                  release-date: burn-block-height,
                  purpose: purpose
                }
              )
              (var-set total-escrow-value (- (var-get total-escrow-value) amount))
              (ok true)
            )
            ERR-INSUFFICIENT-BALANCE
          )
          ERR-NOT-READY-FOR-RELEASE
        )
        ERR-UNAUTHORIZED
      )
      ERR-NOT-FOUND
    )
  )
)
