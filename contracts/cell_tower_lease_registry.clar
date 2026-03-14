;; title: cell_tower_lease_registry
;; version: 1.0.0
;; summary: Smart contract for Cell Tower Lease Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-TERM u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-LEASE-EXPIRED u410)

(define-data-var tower-counter uint u0)
(define-data-var total-revenue uint u0)

(define-map towers
  { tower-id: uint }
  {
    owner: principal,
    location: (string-ascii 100),
    created-at: uint,
    active: bool
  }
)

(define-map leases
  { lease-id: uint }
  {
    tower-id: uint,
    tenant: principal,
    monthly-rate: uint,
    lease-term-months: uint,
    start-block: uint,
    end-block: uint,
    active: bool
  }
)

(define-map lease-counter
  { tower-id: uint }
  { count: uint }
)

(define-read-only (get-tower (tower-id uint))
  (map-get? towers { tower-id: tower-id })
)

(define-read-only (get-lease (lease-id uint))
  (map-get? leases { lease-id: lease-id })
)

(define-read-only (get-total-revenue)
  (ok (var-get total-revenue))
)

(define-public (register-tower (location (string-ascii 100)))
  (let
    (
      (new-tower-id (+ (var-get tower-counter) u1))
    )
    (map-set towers
      { tower-id: new-tower-id }
      {
        owner: tx-sender,
        location: location,
        created-at: burn-block-height,
        active: true
      }
    )
    (var-set tower-counter new-tower-id)
    (ok new-tower-id)
  )
)

(define-public (create-lease (tower-id uint) (tenant principal) (monthly-rate uint) (term-months uint))
  (let
    (
      (tower (map-get? towers { tower-id: tower-id }))
      (lease-id (+ tower-id u1000))
    )
    (if (is-none tower)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap! tower (err ERR-NOT-FOUND))) tx-sender))
        (err ERR-UNAUTHORIZED)
        (if (> term-months u0)
          (begin
            (map-set leases
              { lease-id: lease-id }
              {
                tower-id: tower-id,
                tenant: tenant,
                monthly-rate: monthly-rate,
                lease-term-months: term-months,
                start-block: burn-block-height,
                end-block: (+ burn-block-height (* term-months u2400)),
                active: true
              }
            )
            (ok lease-id)
          )
          (err ERR-INVALID-TERM)
        )
      )
    )
  )
)

(define-public (collect-lease-payment (lease-id uint))
  (let
    (
      (lease (map-get? leases { lease-id: lease-id }))
    )
    (if (is-none lease)
      (err ERR-NOT-FOUND)
      (let
        (
          (lease-data (unwrap! lease (err ERR-NOT-FOUND)))
          (tower-data (unwrap! (map-get? towers { tower-id: (get tower-id lease-data) }) (err ERR-NOT-FOUND)))
        )
        (if (>= burn-block-height (get end-block lease-data))
          (err ERR-LEASE-EXPIRED)
          (begin
            (var-set total-revenue (+ (var-get total-revenue) (get monthly-rate lease-data)))
            (ok (get monthly-rate lease-data))
          )
        )
      )
    )
  )
)

(define-public (terminate-lease (lease-id uint))
  (let
    (
      (lease (map-get? leases { lease-id: lease-id }))
    )
    (if (is-none lease)
      (err ERR-NOT-FOUND)
      (let
        (
          (lease-data (unwrap! lease (err ERR-NOT-FOUND)))
          (tower-data (unwrap! (map-get? towers { tower-id: (get tower-id lease-data) }) (err ERR-NOT-FOUND)))
        )
        (if (not (is-eq (get owner tower-data) tx-sender))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set leases
              { lease-id: lease-id }
              (merge lease-data { active: false })
            )
            (ok true)
          )
        )
      )
    )
  )
)
