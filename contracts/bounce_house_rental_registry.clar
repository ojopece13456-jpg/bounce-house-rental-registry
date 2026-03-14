;; title: bounce_house_rental_registry
;; version: 1.0.0
;; summary: Smart contract for Bounce House Rental Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-RENTAL u400)
(define-constant ERR-NOT-AVAILABLE u422)

(define-data-var contract-owner principal tx-sender)
(define-data-var rental-counter uint u0)

(define-map bounce-houses
  { id: uint }
  { owner: principal, name: (string-ascii 50), location: (string-ascii 100), price-per-day: uint, available: bool, created-at: uint }
)

(define-map rentals
  { id: uint }
  { house-id: uint, renter: principal, start-block: uint, end-block: uint, total-cost: uint, status: (string-ascii 20) }
)

(define-map house-reviews
  { house-id: uint, renter: principal }
  { rating: uint, review: (string-ascii 200) }
)

(define-read-only (get-bounce-house (house-id uint))
  (map-get? bounce-houses { id: house-id })
)

(define-read-only (get-rental (rental-id uint))
  (map-get? rentals { id: rental-id })
)

(define-read-only (get-house-review (house-id uint) (renter principal))
  (map-get? house-reviews { house-id: house-id, renter: renter })
)

(define-public (register-bounce-house (name (string-ascii 50)) (location (string-ascii 100)) (price-per-day uint))
  (let ((new-id (+ (var-get rental-counter) u1)))
    (map-set bounce-houses
      { id: new-id }
      { owner: tx-sender, name: name, location: location, price-per-day: price-per-day, available: true, created-at: burn-block-height }
    )
    (var-set rental-counter new-id)
    (ok new-id)
  )
)

(define-public (rent-bounce-house (house-id uint) (duration-blocks uint))
  (match (map-get? bounce-houses { id: house-id })
    ok-house
    (let ((rental-id (+ (var-get rental-counter) u1))
          (total-cost (* (get price-per-day ok-house) duration-blocks)))
      (if (get available ok-house)
        (begin
          (map-set rentals
            { id: rental-id }
            { house-id: house-id, renter: tx-sender, start-block: burn-block-height, end-block: (+ burn-block-height duration-blocks), total-cost: total-cost, status: "active" }
          )
          (var-set rental-counter rental-id)
          (ok rental-id)
        )
        (err ERR-NOT-AVAILABLE)
      )
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (mark-house-available (house-id uint) (available bool))
  (match (map-get? bounce-houses { id: house-id })
    ok-house
    (if (is-eq (get owner ok-house) tx-sender)
      (begin
        (map-set bounce-houses
          { id: house-id }
          (merge ok-house { available: available })
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (submit-review (house-id uint) (rating uint) (review (string-ascii 200)))
  (if (and (>= rating u1) (<= rating u5))
    (begin
      (map-set house-reviews
        { house-id: house-id, renter: tx-sender }
        { rating: rating, review: review }
      )
      (ok true)
    )
    (err ERR-INVALID-RENTAL)
  )
)

(define-public (complete-rental (rental-id uint))
  (match (map-get? rentals { id: rental-id })
    ok-rental
    (if (is-eq (get renter ok-rental) tx-sender)
      (begin
        (map-set rentals
          { id: rental-id }
          (merge ok-rental { status: "completed" })
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)
