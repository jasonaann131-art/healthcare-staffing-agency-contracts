;; title: healthcare_staffing_agency_contracts
;; version: 1.0.0
;; summary: Smart contract for Healthcare Staffing Agency Contracts

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-CONTRACT-EXISTS u409)
(define-constant ERR-EXPIRED u410)

(define-data-var contract-counter uint u0)
(define-data-var agency-owner principal tx-sender)

(define-map contracts
  { contract-id: uint }
  { healthcare-provider: principal, staffing-agency: principal, hourly-rate: uint, start-block: uint, end-block: uint, status: (string-ascii 16) }
)

(define-map assignments
  { assignment-id: uint }
  { contract-id: uint, nurse-address: principal, hours-worked: uint, payment-status: (string-ascii 16) }
)

(define-map provider-balances
  { provider: principal }
  { balance: uint }
)

(define-read-only (get-contract (contract-id uint))
  (map-get? contracts { contract-id: contract-id })
)

(define-read-only (get-assignment (assignment-id uint))
  (map-get? assignments { assignment-id: assignment-id })
)

(define-read-only (get-provider-balance (provider principal))
  (default-to u0 (get balance (map-get? provider-balances { provider: provider })))
)

(define-public (create-contract (provider principal) (agency principal) (hourly-rate uint) (duration-blocks uint))
  (begin
    (asserts! (> hourly-rate u0) (err ERR-INVALID-AMOUNT))
    (asserts! (is-eq tx-sender (var-get agency-owner)) (err ERR-UNAUTHORIZED))
    (let ((new-id (+ (var-get contract-counter) u1)))
      (map-set contracts
        { contract-id: new-id }
        { healthcare-provider: provider, staffing-agency: agency, hourly-rate: hourly-rate, start-block: burn-block-height, end-block: (+ burn-block-height duration-blocks), status: "active" }
      )
      (var-set contract-counter new-id)
      (ok new-id)
    )
  )
)

(define-public (log-work-hours (assignment-id uint) (hours uint) (contract-id uint))
  (begin
    (asserts! (> hours u0) (err ERR-INVALID-AMOUNT))
    (let ((contract-data (map-get? contracts { contract-id: contract-id })))
      (asserts! (is-some contract-data) (err ERR-NOT-FOUND))
      (asserts! (< burn-block-height (get end-block (unwrap! contract-data (err ERR-EXPIRED)))) (err ERR-EXPIRED))
      (map-set assignments
        { assignment-id: assignment-id }
        { contract-id: contract-id, nurse-address: tx-sender, hours-worked: hours, payment-status: "pending" }
      )
      (ok assignment-id)
    )
  )
)

(define-public (process-payment (assignment-id uint) (contract-id uint))
  (let ((assignment-data (map-get? assignments { assignment-id: assignment-id }))
        (contract-data (map-get? contracts { contract-id: contract-id })))
    (asserts! (is-some assignment-data) (err ERR-NOT-FOUND))
    (asserts! (is-some contract-data) (err ERR-NOT-FOUND))
    (let ((assignment (unwrap! assignment-data (err ERR-NOT-FOUND)))
          (contract (unwrap! contract-data (err ERR-NOT-FOUND)))
          (amount (/ (* (get hours-worked assignment) (get hourly-rate contract)) u1)))
      (asserts! (is-eq tx-sender (get staffing-agency contract)) (err ERR-UNAUTHORIZED))
      (map-set assignments
        { assignment-id: assignment-id }
        (merge assignment { payment-status: "paid" })
      )
      (map-set provider-balances
        { provider: (get healthcare-provider contract) }
        { balance: (+ (get-provider-balance (get healthcare-provider contract)) amount) }
      )
      (ok amount)
    )
  )
)

(define-public (terminate-contract (contract-id uint))
  (let ((contract-data (map-get? contracts { contract-id: contract-id })))
    (asserts! (is-some contract-data) (err ERR-NOT-FOUND))
    (asserts! (is-eq tx-sender (var-get agency-owner)) (err ERR-UNAUTHORIZED))
    (map-set contracts
      { contract-id: contract-id }
      (merge (unwrap! contract-data (err ERR-NOT-FOUND)) { status: "terminated" })
    )
    (ok true)
  )
)

(define-public (withdraw-balance)
  (let ((balance (get-provider-balance tx-sender)))
    (asserts! (> balance u0) (err ERR-INVALID-AMOUNT))
    (map-set provider-balances { provider: tx-sender } { balance: u0 })
    (ok balance)
  )
)
