;; title: fabric_store_franchise_registry
;; version: 1.0.0
;; summary: Smart contract for Fabric Store Franchise Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)
(define-constant OWNER tx-sender)

(define-data-var franchise-counter uint u0)
(define-data-var total-revenue uint u0)

(define-map franchises
  { franchise-id: uint }
  {
    owner: principal,
    store-name: (string-ascii 100),
    location: (string-ascii 100),
    fabric-types: (string-ascii 200),
    annual-revenue: uint,
    active: bool,
    registration-block: uint
  }
)

(define-map franchise-operators
  { franchise-id: uint }
  {
    operator: principal,
    appointment-block: uint
  }
)

(define-map inventory-stock
  { franchise-id: uint }
  {
    total-items: uint,
    last-updated: uint
  }
)

(define-public (register-franchise (store-name (string-ascii 100)) (location (string-ascii 100)) (fabric-types (string-ascii 200)))
  (let ((new-id (+ (var-get franchise-counter) u1)))
    (map-set franchises
      { franchise-id: new-id }
      {
        owner: tx-sender,
        store-name: store-name,
        location: location,
        fabric-types: fabric-types,
        annual-revenue: u0,
        active: true,
        registration-block: burn-block-height
      }
    )
    (var-set franchise-counter new-id)
    (ok new-id)
  )
)

(define-public (appoint-operator (franchise-id uint) (operator principal))
  (let ((franchise (map-get? franchises { franchise-id: franchise-id })))
    (if (is-none franchise)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap-panic franchise)) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set franchise-operators
            { franchise-id: franchise-id }
            {
              operator: operator,
              appointment-block: burn-block-height
            }
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (update-revenue (franchise-id uint) (new-revenue uint))
  (let ((franchise (map-get? franchises { franchise-id: franchise-id })))
    (if (is-none franchise)
      (err ERR-NOT-FOUND)
      (let ((f (unwrap-panic franchise)))
        (if (not (is-eq (get owner f) tx-sender))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set franchises
              { franchise-id: franchise-id }
              (merge f { annual-revenue: new-revenue })
            )
            (var-set total-revenue (+ (var-get total-revenue) new-revenue))
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (update-inventory (franchise-id uint) (item-count uint))
  (let ((franchise (map-get? franchises { franchise-id: franchise-id })))
    (if (is-none franchise)
      (err ERR-NOT-FOUND)
      (begin
        (map-set inventory-stock
          { franchise-id: franchise-id }
          {
            total-items: item-count,
            last-updated: burn-block-height
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (deactivate-franchise (franchise-id uint))
  (let ((franchise (map-get? franchises { franchise-id: franchise-id })))
    (if (is-none franchise)
      (err ERR-NOT-FOUND)
      (let ((f (unwrap-panic franchise)))
        (if (not (is-eq (get owner f) tx-sender))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set franchises
              { franchise-id: franchise-id }
              (merge f { active: false })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-read-only (get-franchise-info (franchise-id uint))
  (map-get? franchises { franchise-id: franchise-id })
)

(define-read-only (get-operator (franchise-id uint))
  (map-get? franchise-operators { franchise-id: franchise-id })
)

(define-read-only (get-inventory (franchise-id uint))
  (map-get? inventory-stock { franchise-id: franchise-id })
)
