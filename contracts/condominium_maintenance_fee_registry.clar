;; title: condominium_maintenance_fee_registry
;; version: 1.0.0
;; summary: Smart contract for Condominium Maintenance Fee Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-UNIT u422)

(define-map units
  {unit-id: uint}
  {owner: principal, fee-amount: uint, paid-amount: uint, last-paid: uint, active: bool}
)

(define-map fee-history
  {unit-id: uint, payment-index: uint}
  {amount: uint, paid-at: uint, paid-by: principal}
)

(define-data-var total-units uint u0)
(define-data-var next-payment-index uint u0)

(define-public (register-unit (unit-id uint) (owner principal) (monthly-fee uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (asserts! (> monthly-fee u0) (err ERR-INVALID-AMOUNT))
    (asserts! (is-none (map-get? units {unit-id: unit-id})) (err ERR-ALREADY-EXISTS))
    (map-set units
      {unit-id: unit-id}
      {owner: owner, fee-amount: monthly-fee, paid-amount: u0, last-paid: burn-block-height, active: true}
    )
    (var-set total-units (+ (var-get total-units) u1))
    (ok true)
  )
)

(define-public (record-payment (unit-id uint) (amount uint))
  (let ((unit-data (map-get? units {unit-id: unit-id})))
    (begin
      (asserts! (is-some unit-data) (err ERR-NOT-FOUND))
      (asserts! (> amount u0) (err ERR-INVALID-AMOUNT))
      (let ((unit (unwrap-panic unit-data)))
        (begin
          (asserts! (is-eq tx-sender (get owner unit)) (err ERR-UNAUTHORIZED))
          (map-set units
            {unit-id: unit-id}
            {owner: (get owner unit), fee-amount: (get fee-amount unit), paid-amount: (+ (get paid-amount unit) amount), last-paid: burn-block-height, active: (get active unit)}
          )
          (map-set fee-history
            {unit-id: unit-id, payment-index: (var-get next-payment-index)}
            {amount: amount, paid-at: burn-block-height, paid-by: tx-sender}
          )
          (var-set next-payment-index (+ (var-get next-payment-index) u1))
          (ok true)
        )
      )
    )
  )
)

(define-public (update-monthly-fee (unit-id uint) (new-fee uint))
  (let ((unit-data (map-get? units {unit-id: unit-id})))
    (begin
      (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
      (asserts! (is-some unit-data) (err ERR-NOT-FOUND))
      (asserts! (> new-fee u0) (err ERR-INVALID-AMOUNT))
      (let ((unit (unwrap-panic unit-data)))
        (begin
          (map-set units
            {unit-id: unit-id}
            {owner: (get owner unit), fee-amount: new-fee, paid-amount: (get paid-amount unit), last-paid: (get last-paid unit), active: (get active unit)}
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (deactivate-unit (unit-id uint))
  (let ((unit-data (map-get? units {unit-id: unit-id})))
    (begin
      (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
      (asserts! (is-some unit-data) (err ERR-NOT-FOUND))
      (let ((unit (unwrap-panic unit-data)))
        (begin
          (map-set units
            {unit-id: unit-id}
            {owner: (get owner unit), fee-amount: (get fee-amount unit), paid-amount: (get paid-amount unit), last-paid: (get last-paid unit), active: false}
          )
          (ok true)
        )
      )
    )
  )
)

(define-read-only (get-unit-info (unit-id uint))
  (map-get? units {unit-id: unit-id})
)

(define-read-only (get-outstanding-balance (unit-id uint))
  (let ((unit-data (map-get? units {unit-id: unit-id})))
    (if (is-some unit-data)
      (let ((unit (unwrap-panic unit-data)))
        (ok (- (get fee-amount unit) (get paid-amount unit)))
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-total-units)
  (ok (var-get total-units))
)
