;; title: marina_boat_slip_reservation
;; version: 1.0.0
;; summary: Smart contract for Marina Boat Slip Reservation

(define-constant ERR-SLIP-NOT-FOUND u404)
(define-constant ERR-SLIP-OCCUPIED u409)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-DATES u400)
(define-constant ERR-PAYMENT-FAILED u500)
(define-constant CONTRACT-OWNER tx-sender)

(define-map slips
  { slip-id: uint }
  {
    owner: principal,
    size: (string-ascii 10),
    price-per-day: uint,
    available: bool,
    reserved-until: uint
  }
)

(define-map reservations
  { reservation-id: uint }
  {
    slip-id: uint,
    tenant: principal,
    check-in: uint,
    check-out: uint,
    total-cost: uint,
    status: (string-ascii 10)
  }
)

(define-data-var next-slip-id uint u1)
(define-data-var next-reservation-id uint u1)
(define-data-var total-revenue uint u0)

(define-public (create-slip (size (string-ascii 10)) (price-per-day uint))
  (let ((slip-id (var-get next-slip-id)))
    (map-set slips
      { slip-id: slip-id }
      {
        owner: tx-sender,
        size: size,
        price-per-day: price-per-day,
        available: true,
        reserved-until: u0
      }
    )
    (var-set next-slip-id (+ slip-id u1))
    (ok slip-id)
  )
)

(define-public (reserve-slip (slip-id uint) (days uint))
  (let (
    (slip (map-get? slips { slip-id: slip-id }))
    (reservation-id (var-get next-reservation-id))
    (check-in block-height)
    (check-out (+ block-height (* days u144)))
  )
    (match slip
      slip-data
      (if (get available slip-data)
        (let ((cost (* (get price-per-day slip-data) days)))
          (map-set slips
            { slip-id: slip-id }
            (merge slip-data { available: false, reserved-until: check-out })
          )
          (map-set reservations
            { reservation-id: reservation-id }
            {
              slip-id: slip-id,
              tenant: tx-sender,
              check-in: check-in,
              check-out: check-out,
              total-cost: cost,
              status: "active"
            }
          )
          (var-set next-reservation-id (+ reservation-id u1))
          (var-set total-revenue (+ (var-get total-revenue) cost))
          (ok reservation-id)
        )
        (err ERR-SLIP-OCCUPIED)
      )
      (err ERR-SLIP-NOT-FOUND)
    )
  )
)

(define-public (release-slip (slip-id uint))
  (let ((slip (map-get? slips { slip-id: slip-id })))
    (match slip
      slip-data
      (if (is-eq (get owner slip-data) tx-sender)
        (begin
          (map-set slips
            { slip-id: slip-id }
            (merge slip-data { available: true, reserved-until: u0 })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-SLIP-NOT-FOUND)
    )
  )
)

(define-public (cancel-reservation (reservation-id uint))
  (let ((reservation (map-get? reservations { reservation-id: reservation-id })))
    (match reservation
      res-data
      (if (is-eq (get tenant res-data) tx-sender)
        (begin
          (map-set reservations
            { reservation-id: reservation-id }
            (merge res-data { status: "cancelled" })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-SLIP-NOT-FOUND)
    )
  )
)

(define-read-only (get-slip-info (slip-id uint))
  (map-get? slips { slip-id: slip-id })
)

(define-read-only (get-reservation-info (reservation-id uint))
  (map-get? reservations { reservation-id: reservation-id })
)

(define-read-only (get-total-revenue)
  (var-get total-revenue)
)
