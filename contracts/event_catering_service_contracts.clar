;; title: event_catering_service_contracts
;; version: 1.0.0
;; summary: Smart contract for Event Catering Service Contracts

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-CONTRACT-EXISTS u409)
(define-constant ERR-INVALID-DATE u422)

(define-map catering-contracts
  { contract-id: uint }
  { client: principal, vendor: principal, event-date: uint, guest-count: uint, total-cost: uint, status: (string-ascii 20), created-at: uint }
)

(define-map vendor-profiles
  { vendor: principal }
  { name: (string-ascii 100), specialties: (string-ascii 200), rating: uint, total-contracts: uint }
)

(define-map contract-payments
  { contract-id: uint }
  { amount-paid: uint, amount-due: uint, payment-deadline: uint }
)

(define-data-var next-contract-id uint u1)
(define-data-var contract-count uint u0)

(define-public (register-vendor (name (string-ascii 100)) (specialties (string-ascii 200)))
  (begin
    (map-set vendor-profiles
      { vendor: tx-sender }
      { name: name, specialties: specialties, rating: u100, total-contracts: u0 }
    )
    (ok true)
  )
)

(define-public (create-catering-contract (client principal) (vendor principal) (event-date uint) (guest-count uint) (total-cost uint))
  (let ((contract-id (var-get next-contract-id)))
    (if (> event-date burn-block-height)
      (begin
        (map-set catering-contracts
          { contract-id: contract-id }
          { client: client, vendor: vendor, event-date: event-date, guest-count: guest-count, total-cost: total-cost, status: "pending", created-at: burn-block-height }
        )
        (map-set contract-payments
          { contract-id: contract-id }
          { amount-paid: u0, amount-due: total-cost, payment-deadline: (- event-date u604800) }
        )
        (var-set next-contract-id (+ contract-id u1))
        (var-set contract-count (+ (var-get contract-count) u1))
        (ok contract-id)
      )
      (err ERR-INVALID-DATE)
    )
  )
)

(define-public (make-payment (contract-id uint) (amount uint))
  (let ((payment (map-get? contract-payments { contract-id: contract-id })))
    (if (is-some payment)
      (let ((current-payment (unwrap-panic payment)))
        (if (> amount u0)
          (begin
            (map-set contract-payments
              { contract-id: contract-id }
              { amount-paid: (+ (get amount-paid current-payment) amount), amount-due: (if (>= amount (get amount-due current-payment)) u0 (- (get amount-due current-payment) amount)), payment-deadline: (get payment-deadline current-payment) }
            )
            (ok true)
          )
          (err ERR-INVALID-AMOUNT)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-contract-status (contract-id uint) (new-status (string-ascii 20)))
  (let ((contract (map-get? catering-contracts { contract-id: contract-id })))
    (if (is-some contract)
      (let ((current-contract (unwrap-panic contract)))
        (if (or (is-eq tx-sender (get client current-contract)) (is-eq tx-sender (get vendor current-contract)))
          (begin
            (map-set catering-contracts
              { contract-id: contract-id }
              { client: (get client current-contract), vendor: (get vendor current-contract), event-date: (get event-date current-contract), guest-count: (get guest-count current-contract), total-cost: (get total-cost current-contract), status: new-status, created-at: (get created-at current-contract) }
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-contract-details (contract-id uint))
  (map-get? catering-contracts { contract-id: contract-id })
)

(define-read-only (get-payment-status (contract-id uint))
  (map-get? contract-payments { contract-id: contract-id })
)

(define-read-only (get-vendor-profile (vendor principal))
  (map-get? vendor-profiles { vendor: vendor })
)
