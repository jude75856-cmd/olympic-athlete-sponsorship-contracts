;; title: olympic_athlete_sponsorship_contracts
;; version: 1.0.0
;; summary: Smart contract for Olympic Athlete Sponsorship Contracts

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-CONTRACT-EXPIRED u410)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var contract-counter uint u0)
(define-data-var platform-fee uint u250)

(define-map athletes { athlete-id: principal } { name: (string-ascii 100), country: (string-ascii 50), active: bool, created-at: uint })

(define-map sponsorship-contracts { contract-id: uint } { athlete: principal, sponsor: principal, amount: uint, duration-blocks: uint, start-block: uint, status: (string-ascii 20), payment-schedule: uint })

(define-map sponsor-payments { contract-id: uint, payment-index: uint } { amount: uint, paid: bool, paid-at: uint })

(define-map athlete-earnings { athlete: principal } { total-earned: uint, total-contracts: uint, last-payment: uint })

(define-read-only (get-athlete-profile (athlete-id principal))
  (map-get? athletes { athlete-id: athlete-id })
)

(define-read-only (get-contract-details (contract-id uint))
  (map-get? sponsorship-contracts { contract-id: contract-id })
)

(define-read-only (get-athlete-earnings (athlete principal))
  (map-get? athlete-earnings { athlete: athlete })
)

(define-public (register-athlete (name (string-ascii 100)) (country (string-ascii 50)))
  (let ((caller tx-sender))
    (if (is-some (map-get? athletes { athlete-id: caller }))
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set athletes { athlete-id: caller } { name: name, country: country, active: true, created-at: burn-block-height })
        (ok true)
      )
    )
  )
)

(define-public (create-sponsorship-contract (athlete principal) (sponsor principal) (amount uint) (duration-blocks uint) (payment-schedule uint))
  (let ((contract-id (var-get contract-counter)) (caller tx-sender))
    (if (is-none (map-get? athletes { athlete-id: athlete }))
      (err ERR-NOT-FOUND)
      (if (or (is-eq amount u0) (is-eq duration-blocks u0))
        (err ERR-INVALID-AMOUNT)
        (begin
          (var-set contract-counter (+ contract-id u1))
          (map-set sponsorship-contracts { contract-id: contract-id } { athlete: athlete, sponsor: sponsor, amount: amount, duration-blocks: duration-blocks, start-block: burn-block-height, status: "active", payment-schedule: payment-schedule })
          (ok contract-id)
        )
      )
    )
  )
)

(define-public (process-sponsor-payment (contract-id uint) (payment-index uint))
  (let ((contract (map-get? sponsorship-contracts { contract-id: contract-id })) (caller tx-sender))
    (if (is-none contract)
      (err ERR-NOT-FOUND)
      (let ((contract-data (unwrap-panic contract)))
        (if (not (is-eq (get sponsor contract-data) caller))
          (err ERR-UNAUTHORIZED)
          (let ((payment-amount (/ (get amount contract-data) (get payment-schedule contract-data))) (fee (/ (* payment-amount (var-get platform-fee)) u10000)))
            (begin
              (map-set sponsor-payments { contract-id: contract-id, payment-index: payment-index } { amount: payment-amount, paid: true, paid-at: burn-block-height })
              (map-set athlete-earnings { athlete: (get athlete contract-data) } { total-earned: (+ (default-to u0 (get total-earned (map-get? athlete-earnings { athlete: (get athlete contract-data) }))) (- payment-amount fee)), total-contracts: (+ (default-to u0 (get total-contracts (map-get? athlete-earnings { athlete: (get athlete contract-data) }))) u1), last-payment: burn-block-height })
              (ok true)
            )
          )
        )
      )
    )
  )
)

(define-public (update-athlete-status (athlete principal) (active bool))
  (let ((caller tx-sender))
    (if (is-none (map-get? athletes { athlete-id: athlete }))
      (err ERR-NOT-FOUND)
      (begin
        (map-set athletes { athlete-id: athlete } (merge (unwrap-panic (map-get? athletes { athlete-id: athlete })) { active: active }))
        (ok true)
      )
    )
  )
)

(define-public (terminate-contract (contract-id uint))
  (let ((contract (map-get? sponsorship-contracts { contract-id: contract-id })) (caller tx-sender))
    (if (is-none contract)
      (err ERR-NOT-FOUND)
      (let ((contract-data (unwrap-panic contract)))
        (if (not (or (is-eq (get sponsor contract-data) caller) (is-eq (get athlete contract-data) caller)))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set sponsorship-contracts { contract-id: contract-id } (merge contract-data { status: "terminated" }))
            (ok true)
          )
        )
      )
    )
  )
)
