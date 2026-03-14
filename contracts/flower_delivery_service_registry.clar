;; title: flower_delivery_service_registry
;; version: 1.0.0
;; summary: Smart contract for Flower Delivery Service Registry

(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-ALREADY-REGISTERED (err u409))
(define-constant ERR-INVALID-INPUT (err u400))

(define-data-var service-counter uint u0)

(define-map services
  { service-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    service-area: (string-ascii 100),
    contact-phone: (string-ascii 20),
    rating: uint,
    active: bool,
    created-at: uint,
    delivery-fee: uint
  }
)

(define-map service-owners
  { owner: principal }
  { service-id: uint }
)

(define-map delivery-orders
  { order-id: uint }
  {
    service-id: uint,
    customer: principal,
    delivery-address: (string-ascii 200),
    order-date: uint,
    status: (string-ascii 20),
    price: uint
  }
)

(define-data-var order-counter uint u0)

(define-private (is-service-owner (service-id uint) (caller principal))
  (match (map-get? services { service-id: service-id })
    service (is-eq (get owner service) caller)
    false
  )
)

(define-public (register-service
  (name (string-ascii 100))
  (service-area (string-ascii 100))
  (contact-phone (string-ascii 20))
  (delivery-fee uint)
)
  (let ((new-id (var-get service-counter)))
    (if (is-some (map-get? service-owners { owner: tx-sender }))
      ERR-ALREADY-REGISTERED
      (begin
        (map-set services
          { service-id: new-id }
          {
            owner: tx-sender,
            name: name,
            service-area: service-area,
            contact-phone: contact-phone,
            rating: u0,
            active: true,
            created-at: burn-block-height,
            delivery-fee: delivery-fee
          }
        )
        (map-set service-owners { owner: tx-sender } { service-id: new-id })
        (var-set service-counter (+ new-id u1))
        (ok new-id)
      )
    )
  )
)

(define-public (place-order
  (service-id uint)
  (delivery-address (string-ascii 200))
  (price uint)
)
  (let ((new-order-id (var-get order-counter)))
    (match (map-get? services { service-id: service-id })
      service
      (if (get active service)
        (begin
          (map-set delivery-orders
            { order-id: new-order-id }
            {
              service-id: service-id,
              customer: tx-sender,
              delivery-address: delivery-address,
              order-date: burn-block-height,
              status: "pending",
              price: price
            }
          )
          (var-set order-counter (+ new-order-id u1))
          (ok new-order-id)
        )
        ERR-INVALID-INPUT
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (update-order-status
  (order-id uint)
  (new-status (string-ascii 20))
)
  (match (map-get? delivery-orders { order-id: order-id })
    order
    (if (is-service-owner (get service-id order) tx-sender)
      (begin
        (map-set delivery-orders
          { order-id: order-id }
          (merge order { status: new-status })
        )
        (ok true)
      )
      ERR-UNAUTHORIZED
    )
    ERR-NOT-FOUND
  )
)

(define-public (update-service-rating
  (service-id uint)
  (new-rating uint)
)
  (if (> new-rating u5)
    ERR-INVALID-INPUT
    (match (map-get? services { service-id: service-id })
      service
      (begin
        (map-set services
          { service-id: service-id }
          (merge service { rating: new-rating })
        )
        (ok true)
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (deactivate-service (service-id uint))
  (if (is-service-owner service-id tx-sender)
    (match (map-get? services { service-id: service-id })
      service
      (begin
        (map-set services
          { service-id: service-id }
          (merge service { active: false })
        )
        (ok true)
      )
      ERR-NOT-FOUND
    )
    ERR-UNAUTHORIZED
  )
)

(define-read-only (get-service (service-id uint))
  (map-get? services { service-id: service-id })
)

(define-read-only (get-order (order-id uint))
  (map-get? delivery-orders { order-id: order-id })
)

(define-read-only (get-service-by-owner (owner principal))
  (map-get? service-owners { owner: owner })
)
