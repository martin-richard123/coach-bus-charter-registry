;; title: coach_bus_charter_registry
;; version: 1.0.0
;; summary: Smart contract for Coach Bus Charter Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-DATE u400)
(define-constant ERR-ALREADY-BOOKED u409)
(define-constant ERR-INSUFFICIENT-SEATS u410)

(define-data-var next-charter-id uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map charters
  { charter-id: uint }
  {
    operator: principal,
    bus-name: (string-ascii 64),
    total-seats: uint,
    booked-seats: uint,
    departure-date: uint,
    origin: (string-ascii 64),
    destination: (string-ascii 64),
    price-per-seat: uint,
    created-at: uint,
    status: (string-ascii 20)
  }
)

(define-map bookings
  { charter-id: uint, passenger: principal }
  {
    seats-booked: uint,
    booking-date: uint,
    total-cost: uint
  }
)

(define-map operators
  { operator: principal }
  {
    company-name: (string-ascii 64),
    verified: bool,
    registration-date: uint
  }
)

(define-public (register-operator (company-name (string-ascii 64)))
  (begin
    (map-set operators
      { operator: tx-sender }
      {
        company-name: company-name,
        verified: false,
        registration-date: burn-block-height
      }
    )
    (ok true)
  )
)

(define-public (create-charter
  (bus-name (string-ascii 64))
  (total-seats uint)
  (departure-date uint)
  (origin (string-ascii 64))
  (destination (string-ascii 64))
  (price-per-seat uint)
)
  (let
    ((charter-id (var-get next-charter-id)))
    (asserts! (> departure-date burn-block-height) (err ERR-INVALID-DATE))
    (asserts! (is-some (map-get? operators { operator: tx-sender })) (err ERR-UNAUTHORIZED))
    (map-set charters
      { charter-id: charter-id }
      {
        operator: tx-sender,
        bus-name: bus-name,
        total-seats: total-seats,
        booked-seats: u0,
        departure-date: departure-date,
        origin: origin,
        destination: destination,
        price-per-seat: price-per-seat,
        created-at: burn-block-height,
        status: "active"
      }
    )
    (var-set next-charter-id (+ charter-id u1))
    (ok charter-id)
  )
)

(define-public (book-seats (charter-id uint) (num-seats uint))
  (let
    ((charter (map-get? charters { charter-id: charter-id }))
     (total-cost (* num-seats (get price-per-seat (unwrap! charter (err ERR-NOT-FOUND)))))
    )
    (asserts! (is-some charter) (err ERR-NOT-FOUND))
    (asserts! 
      (<= (+ (get booked-seats (unwrap! charter (err ERR-NOT-FOUND))) num-seats) 
          (get total-seats (unwrap! charter (err ERR-NOT-FOUND))))
      (err ERR-INSUFFICIENT-SEATS)
    )
    (asserts! 
      (is-none (map-get? bookings { charter-id: charter-id, passenger: tx-sender }))
      (err ERR-ALREADY-BOOKED)
    )
    (map-set bookings
      { charter-id: charter-id, passenger: tx-sender }
      {
        seats-booked: num-seats,
        booking-date: burn-block-height,
        total-cost: total-cost
      }
    )
    (map-set charters
      { charter-id: charter-id }
      (merge (unwrap! charter (err ERR-NOT-FOUND))
        { booked-seats: (+ (get booked-seats (unwrap! charter (err ERR-NOT-FOUND))) num-seats) }
      )
    )
    (ok total-cost)
  )
)

(define-read-only (get-charter (charter-id uint))
  (map-get? charters { charter-id: charter-id })
)

(define-read-only (get-booking (charter-id uint) (passenger principal))
  (map-get? bookings { charter-id: charter-id, passenger: passenger })
)

(define-read-only (get-available-seats (charter-id uint))
  (let
    ((charter (map-get? charters { charter-id: charter-id })))
    (if (is-some charter)
      (ok (- (get total-seats (unwrap! charter (err ERR-NOT-FOUND)))
             (get booked-seats (unwrap! charter (err ERR-NOT-FOUND)))))
      (err ERR-NOT-FOUND)
    )
  )
)
