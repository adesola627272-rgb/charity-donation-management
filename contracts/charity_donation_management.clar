;; title: charity_donation_management
;; version: 1.0.0
;; summary: Smart contract for Charity Donation Management

(define-constant contract-owner tx-sender)
(define-constant err-not-authorized (err u100))
(define-constant err-charity-not-found (err u101))
(define-constant err-donation-not-found (err u102))
(define-constant err-insufficient-balance (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-already-exists (err u105))
(define-constant err-campaign-closed (err u106))

(define-data-var total-charities uint u0)
(define-data-var total-donations uint u0)
(define-data-var contract-balance uint u0)

(define-map charities
  { charity-id: uint }
  {
    name: (string-ascii 256),
    description: (string-ascii 512),
    owner: principal,
    total-raised: uint,
    created-at: uint,
    is-active: bool
  }
)

(define-map donations
  { donation-id: uint }
  {
    donor: principal,
    charity-id: uint,
    amount: uint,
    timestamp: uint,
    message: (string-ascii 256)
  }
)

(define-map donor-charities
  { donor: principal, charity-id: uint }
  { total-donated: uint, donation-count: uint }
)

(define-map charity-withdrawals
  { charity-id: uint }
  { withdrawn-amount: uint, last-withdrawal: uint }
)

(define-read-only (get-total-charities)
  (var-get total-charities)
)

(define-read-only (get-total-donations)
  (var-get total-donations)
)

(define-read-only (get-contract-balance)
  (var-get contract-balance)
)

(define-read-only (get-charity (charity-id uint))
  (map-get? charities { charity-id: charity-id })
)

(define-read-only (get-donation (donation-id uint))
  (map-get? donations { donation-id: donation-id })
)

(define-read-only (get-donor-charity-stats (donor principal) (charity-id uint))
  (map-get? donor-charities { donor: donor, charity-id: charity-id })
)

(define-read-only (get-charity-withdrawals (charity-id uint))
  (map-get? charity-withdrawals { charity-id: charity-id })
)

(define-public (register-charity (name (string-ascii 256)) (description (string-ascii 512)))
  (let (
    (charity-id (+ (var-get total-charities) u1))
    (current-block block-height)
  )
    (if (is-eq tx-sender contract-owner)
      (begin
        (map-insert charities
          { charity-id: charity-id }
          {
            name: name,
            description: description,
            owner: tx-sender,
            total-raised: u0,
            created-at: current-block,
            is-active: true
          }
        )
        (var-set total-charities charity-id)
        (ok charity-id)
      )
      err-not-authorized
    )
  )
)

(define-public (donate (charity-id uint) (amount uint) (message (string-ascii 256)))
  (let (
    (charity (map-get? charities { charity-id: charity-id }))
    (donation-id (+ (var-get total-donations) u1))
    (current-block block-height)
  )
    (if (is-none charity)
      err-charity-not-found
      (if (is-eq (get is-active (unwrap-panic charity)) false)
        err-campaign-closed
        (if (<= amount u0)
          err-invalid-amount
          (begin
            (map-insert donations
              { donation-id: donation-id }
              {
                donor: tx-sender,
                charity-id: charity-id,
                amount: amount,
                timestamp: current-block,
                message: message
              }
            )
            (map-set charities
              { charity-id: charity-id }
              (merge (unwrap-panic charity) { total-raised: (+ (get total-raised (unwrap-panic charity)) amount) })
            )
            (match (map-get? donor-charities { donor: tx-sender, charity-id: charity-id })
              existing-entry (map-set donor-charities
                { donor: tx-sender, charity-id: charity-id }
                { 
                  total-donated: (+ (get total-donated existing-entry) amount),
                  donation-count: (+ (get donation-count existing-entry) u1)
                }
              )
              (map-insert donor-charities
                { donor: tx-sender, charity-id: charity-id }
                { total-donated: amount, donation-count: u1 }
              )
            )
            (var-set total-donations donation-id)
            (var-set contract-balance (+ (var-get contract-balance) amount))
            (ok donation-id)
          )
        )
      )
    )
  )
)

(define-public (withdraw-funds (charity-id uint) (amount uint))
  (let (
    (charity (map-get? charities { charity-id: charity-id }))
    (current-balance (var-get contract-balance))
    (current-block block-height)
  )
    (if (is-none charity)
      err-charity-not-found
      (if (not (is-eq (get owner (unwrap-panic charity)) tx-sender))
        err-not-authorized
        (if (> amount (get total-raised (unwrap-panic charity)))
          err-insufficient-balance
          (begin
            (if (> amount current-balance)
              err-insufficient-balance
              (begin
                (match (map-get? charity-withdrawals { charity-id: charity-id })
                  existing-withdrawal (map-set charity-withdrawals
                    { charity-id: charity-id }
                    { 
                      withdrawn-amount: (+ (get withdrawn-amount existing-withdrawal) amount),
                      last-withdrawal: current-block
                    }
                  )
                  (map-insert charity-withdrawals
                    { charity-id: charity-id }
                    { withdrawn-amount: amount, last-withdrawal: current-block }
                  )
                )
                (var-set contract-balance (- current-balance amount))
                (ok amount)
              )
            )
          )
        )
      )
    )
  )
)

(define-public (deactivate-charity (charity-id uint))
  (let (
    (charity (map-get? charities { charity-id: charity-id }))
  )
    (if (is-none charity)
      err-charity-not-found
      (if (not (is-eq tx-sender contract-owner))
        err-not-authorized
        (begin
          (map-set charities
            { charity-id: charity-id }
            (merge (unwrap-panic charity) { is-active: false })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (get-charity-total-raised (charity-id uint))
  (let (
    (charity (map-get? charities { charity-id: charity-id }))
  )
    (if (is-none charity)
      err-charity-not-found
      (ok (get total-raised (unwrap-panic charity)))
    )
  )
)
