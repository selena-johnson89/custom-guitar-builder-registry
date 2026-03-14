;; title: custom_guitar_builder_registry
;; version: 1.0.0
;; summary: Smart contract for Custom Guitar Builder Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-map builders
  { builder-id: principal }
  {
    name: (string-ascii 100),
    specialty: (string-ascii 50),
    experience-years: uint,
    rating: uint,
    total-builds: uint,
    created-at: uint,
    active: bool
  }
)

(define-map build-orders
  { order-id: uint }
  {
    builder: principal,
    customer: principal,
    model-name: (string-ascii 100),
    wood-type: (string-ascii 50),
    price-stx: uint,
    status: (string-ascii 20),
    created-at: uint,
    completed-at: uint
  }
)

(define-data-var order-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-public (register-builder (name (string-ascii 100)) (specialty (string-ascii 50)) (experience-years uint))
  (let ((builder-principal tx-sender))
    (if (is-some (map-get? builders { builder-id: builder-principal }))
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set builders
          { builder-id: builder-principal }
          {
            name: name,
            specialty: specialty,
            experience-years: experience-years,
            rating: u0,
            total-builds: u0,
            created-at: burn-block-height,
            active: true
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (update-builder-rating (builder principal) (new-rating uint))
  (let ((builder-data (map-get? builders { builder-id: builder })))
    (if (is-none builder-data)
      (err ERR-NOT-FOUND)
      (if (> new-rating u100)
        (err ERR-INVALID-INPUT)
        (begin
          (map-set builders
            { builder-id: builder }
            (merge (unwrap-panic builder-data) { rating: new-rating })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (create-build-order (builder principal) (model-name (string-ascii 100)) (wood-type (string-ascii 50)) (price-stx uint))
  (let (
    (order-id (var-get order-counter))
    (builder-data (map-get? builders { builder-id: builder }))
  )
    (if (is-none builder-data)
      (err ERR-NOT-FOUND)
      (begin
        (map-set build-orders
          { order-id: order-id }
          {
            builder: builder,
            customer: tx-sender,
            model-name: model-name,
            wood-type: wood-type,
            price-stx: price-stx,
            status: "pending",
            created-at: burn-block-height,
            completed-at: u0
          }
        )
        (var-set order-counter (+ order-id u1))
        (ok order-id)
      )
    )
  )
)

(define-public (complete-build-order (order-id uint))
  (let ((order-data (map-get? build-orders { order-id: order-id })))
    (if (is-none order-data)
      (err ERR-NOT-FOUND)
      (let ((order (unwrap-panic order-data)))
        (if (not (is-eq (get builder order) tx-sender))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set build-orders
              { order-id: order-id }
              (merge order {
                status: "completed",
                completed-at: burn-block-height
              })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (deactivate-builder (builder principal))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (let ((builder-data (map-get? builders { builder-id: builder })))
      (if (is-none builder-data)
        (err ERR-NOT-FOUND)
        (begin
          (map-set builders
            { builder-id: builder }
            (merge (unwrap-panic builder-data) { active: false })
          )
          (ok true)
        )
      )
    )
  )
)

(define-read-only (get-builder-info (builder principal))
  (map-get? builders { builder-id: builder })
)

(define-read-only (get-build-order (order-id uint))
  (map-get? build-orders { order-id: order-id })
)

(define-read-only (get-order-counter)
  (ok (var-get order-counter))
)
