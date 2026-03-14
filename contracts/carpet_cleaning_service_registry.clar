;; title: carpet_cleaning_service_registry
;; version: 1.0.0
;; summary: Smart contract for Carpet Cleaning Service Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-SERVICE-INACTIVE u503)

(define-data-var service-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map services
  { service-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    phone: (string-ascii 20),
    address: (string-ascii 200),
    hourly-rate: uint,
    is-active: bool,
    created-at: uint,
    rating: uint
  }
)

(define-map service-bookings
  { booking-id: uint }
  {
    service-id: uint,
    customer: principal,
    booking-date: uint,
    status: (string-ascii 20),
    amount: uint
  }
)

(define-map customer-reviews
  { service-id: principal }
  {
    total-reviews: uint,
    average-rating: uint,
    last-review-at: uint
  }
)

(define-read-only (get-service (service-id uint))
  (map-get? services { service-id: service-id })
)

(define-read-only (get-service-rating (service-id uint))
  (let ((service (map-get? services { service-id: service-id })))
    (if (is-some service)
      (ok (get rating (unwrap-panic service)))
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-total-services)
  (ok (var-get service-counter))
)

(define-public (register-service
  (name (string-ascii 100))
  (phone (string-ascii 20))
  (address (string-ascii 200))
  (hourly-rate uint)
)
  (let ((new-id (+ (var-get service-counter) u1)))
    (if (> (len name) u0)
      (begin
        (map-set services
          { service-id: new-id }
          {
            owner: tx-sender,
            name: name,
            phone: phone,
            address: address,
            hourly-rate: hourly-rate,
            is-active: true,
            created-at: burn-block-height,
            rating: u0
          }
        )
        (var-set service-counter new-id)
        (ok new-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (update-service-rating (service-id uint) (rating uint))
  (let ((service (map-get? services { service-id: service-id })))
    (if (is-some service)
      (if (<= rating u5)
        (begin
          (map-set services
            { service-id: service-id }
            (merge (unwrap-panic service) { rating: rating })
          )
          (ok true)
        )
        (err ERR-INVALID-INPUT)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-service (service-id uint))
  (let ((service (map-get? services { service-id: service-id })))
    (if (is-some service)
      (if (is-eq tx-sender (get owner (unwrap-panic service)))
        (begin
          (map-set services
            { service-id: service-id }
            (merge (unwrap-panic service) { is-active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (book-service (service-id uint) (booking-date uint) (amount uint))
  (let ((service (map-get? services { service-id: service-id })))
    (if (is-some service)
      (if (get is-active (unwrap-panic service))
        (let ((booking-id (+ (var-get service-counter) u1)))
          (map-set service-bookings
            { booking-id: booking-id }
            {
              service-id: service-id,
              customer: tx-sender,
              booking-date: booking-date,
              status: "pending",
              amount: amount
            }
          )
          (ok booking-id)
        )
        (err ERR-SERVICE-INACTIVE)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
