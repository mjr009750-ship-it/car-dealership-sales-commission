;; title: car_dealership_sales_commission
;; version: 1.0.0
;; summary: Smart contract for Car Dealership Sales Commission

;; Error codes
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INSUFFICIENT-BALANCE u503)

;; Data structures
(define-map salespersons
  { id: uint }
  {
    name: (string-ascii 100),
    commission-rate: uint,
    total-sales: uint,
    total-commission: uint,
    active: bool,
    created-at: uint
  }
)

(define-map sales
  { sale-id: uint }
  {
    salesperson-id: uint,
    vehicle-price: uint,
    commission-amount: uint,
    sale-date: uint,
    buyer: principal
  }
)

(define-map commission-pool
  { salesperson-id: uint }
  {
    amount: uint,
    withdrawable: bool
  }
)

;; Data variables
(define-data-var next-salesperson-id uint u1)
(define-data-var next-sale-id uint u1)
(define-data-var owner principal tx-sender)

;; Register a new salesperson
(define-public (register-salesperson (name (string-ascii 100)) (commission-rate uint))
  (let ((sp-id (var-get next-salesperson-id)))
    (if (> commission-rate u100)
      (err ERR-INVALID-AMOUNT)
      (begin
        (map-set salespersons
          { id: sp-id }
          {
            name: name,
            commission-rate: commission-rate,
            total-sales: u0,
            total-commission: u0,
            active: true,
            created-at: burn-block-height
          }
        )
        (map-set commission-pool
          { salesperson-id: sp-id }
          { amount: u0, withdrawable: false }
        )
        (var-set next-salesperson-id (+ sp-id u1))
        (ok sp-id)
      )
    )
  )
)

;; Record a vehicle sale
(define-public (record-sale (salesperson-id uint) (vehicle-price uint) (buyer principal))
  (match (map-get? salespersons { id: salesperson-id })
    salesperson
    (if (not (get active salesperson))
      (err ERR-UNAUTHORIZED)
      (let (
        (commission (/ (* vehicle-price (get commission-rate salesperson)) u100))
        (sale-id (var-get next-sale-id))
        (current-balance (match (map-get? commission-pool { salesperson-id: salesperson-id })
          balance (get amount balance)
          u0
        ))
      )
        (map-set sales
          { sale-id: sale-id }
          {
            salesperson-id: salesperson-id,
            vehicle-price: vehicle-price,
            commission-amount: commission,
            sale-date: burn-block-height,
            buyer: buyer
          }
        )
        (map-set salespersons
          { id: salesperson-id }
          (merge salesperson {
            total-sales: (+ (get total-sales salesperson) vehicle-price),
            total-commission: (+ (get total-commission salesperson) commission)
          })
        )
        (map-set commission-pool
          { salesperson-id: salesperson-id }
          { amount: (+ current-balance commission), withdrawable: true }
        )
        (var-set next-sale-id (+ sale-id u1))
        (ok sale-id)
      )
    )
    (err ERR-NOT-FOUND)
  )
)

;; Get salesperson details
(define-read-only (get-salesperson (id uint))
  (map-get? salespersons { id: id })
)

;; Get sale details
(define-read-only (get-sale (sale-id uint))
  (map-get? sales { sale-id: sale-id })
)

;; Get commission balance for salesperson
(define-read-only (get-commission-balance (salesperson-id uint))
  (match (map-get? commission-pool { salesperson-id: salesperson-id })
    balance (ok (get amount balance))
    (err ERR-NOT-FOUND)
  )
)

;; Deactivate salesperson
(define-public (deactivate-salesperson (id uint))
  (if (not (is-eq tx-sender (var-get owner)))
    (err ERR-UNAUTHORIZED)
    (match (map-get? salespersons { id: id })
      salesperson
      (begin
        (map-set salespersons
          { id: id }
          (merge salesperson { active: false })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

;; Withdraw commission
(define-public (withdraw-commission (salesperson-id uint))
  (match (map-get? commission-pool { salesperson-id: salesperson-id })
    balance
    (if (and (> (get amount balance) u0) (get withdrawable balance))
      (begin
        (map-set commission-pool
          { salesperson-id: salesperson-id }
          { amount: u0, withdrawable: false }
        )
        (ok (get amount balance))
      )
      (err ERR-INSUFFICIENT-BALANCE)
    )
    (err ERR-NOT-FOUND)
  )
)
