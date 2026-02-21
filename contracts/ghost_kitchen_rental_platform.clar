;; title: ghost_kitchen_rental_platform
;; version: 1.0.0
;; summary: Smart contract for Ghost Kitchen Rental Platform

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-RENTAL u400)
(define-constant ERR-ALREADY-BOOKED u409)
(define-constant ERR-INSUFFICIENT-FUNDS u402)

(define-map kitchens { kitchen-id: uint } { 
  owner: principal,
  name: (string-ascii 100),
  hourly-rate: uint,
  location: (string-ascii 200),
  available: bool,
  created-at: uint
})

(define-map rentals { rental-id: uint } {
  kitchen-id: uint,
  renter: principal,
  start-block: uint,
  duration-hours: uint,
  total-cost: uint,
  status: (string-ascii 20)
})

(define-map bookings { kitchen-id: uint } {
  booked-until: uint,
  renter: principal
})

(define-data-var kitchen-counter uint u0)
(define-data-var rental-counter uint u0)

(define-public (register-kitchen (name (string-ascii 100)) (location (string-ascii 200)) (hourly-rate uint))
  (let ((kitchen-id (var-get kitchen-counter)))
    (begin
      (map-set kitchens { kitchen-id: kitchen-id } {
        owner: tx-sender,
        name: name,
        hourly-rate: hourly-rate,
        location: location,
        available: true,
        created-at: burn-block-height
      })
      (var-set kitchen-counter (+ kitchen-id u1))
      (ok kitchen-id)
    )
  )
)

(define-public (book-kitchen (kitchen-id uint) (duration-hours uint))
  (let (
    (kitchen (map-get? kitchens { kitchen-id: kitchen-id }))
    (cost (if (is-some kitchen) (* (get hourly-rate (unwrap-panic kitchen)) duration-hours) u0))
  )
    (if (is-none kitchen)
      (err ERR-NOT-FOUND)
      (if (and (is-some (map-get? bookings { kitchen-id: kitchen-id })) 
               (> (get booked-until (unwrap-panic (map-get? bookings { kitchen-id: kitchen-id }))) burn-block-height))
        (err ERR-ALREADY-BOOKED)
        (begin
          (try! (stx-transfer? cost tx-sender (get owner (unwrap-panic kitchen))))
          (map-set bookings { kitchen-id: kitchen-id } {
            booked-until: (+ burn-block-height (* duration-hours u10)),
            renter: tx-sender
          })
          (let ((rental-id (var-get rental-counter)))
            (begin
              (map-set rentals { rental-id: rental-id } {
                kitchen-id: kitchen-id,
                renter: tx-sender,
                start-block: burn-block-height,
                duration-hours: duration-hours,
                total-cost: cost,
                status: "active"
              })
              (var-set rental-counter (+ rental-id u1))
              (ok rental-id)
            )
          )
        )
      )
    )
  )
)

(define-public (complete-rental (rental-id uint))
  (let ((rental (map-get? rentals { rental-id: rental-id })))
    (if (is-none rental)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender (get renter (unwrap-panic rental))))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set rentals { rental-id: rental-id } (merge (unwrap-panic rental) { status: "completed" }))
          (ok true)
        )
      )
    )
  )
)

(define-public (update-kitchen-availability (kitchen-id uint) (available bool))
  (let ((kitchen (map-get? kitchens { kitchen-id: kitchen-id })))
    (if (is-none kitchen)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender (get owner (unwrap-panic kitchen))))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set kitchens { kitchen-id: kitchen-id } (merge (unwrap-panic kitchen) { available: available }))
          (ok true)
        )
      )
    )
  )
)

(define-read-only (get-kitchen (kitchen-id uint))
  (map-get? kitchens { kitchen-id: kitchen-id })
)

(define-read-only (get-rental (rental-id uint))
  (map-get? rentals { rental-id: rental-id })
)

(define-read-only (get-kitchen-booking (kitchen-id uint))
  (map-get? bookings { kitchen-id: kitchen-id })
)
