(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-booked (err u103))
(define-constant err-invalid-time (err u104))
(define-constant err-equipment-offline (err u105))
(define-constant err-booking-expired (err u106))

(define-constant err-review-exists (err u107))
(define-constant err-cannot-self-review (err u108))
(define-constant err-invalid-rating (err u109))
(define-constant err-booking-not-completed (err u110))

(define-data-var next-equipment-id uint u1)
(define-data-var next-booking-id uint u1)

(define-map equipment
  uint
  {
    name: (string-ascii 50),
    description: (string-ascii 200),
    hourly-rate: uint,
    is-active: bool,
    owner: principal
  }
)

(define-map bookings
  uint
  {
    equipment-id: uint,
    user: principal,
    start-time: uint,
    end-time: uint,
    total-cost: uint,
    is-active: bool
  }
)

(define-map user-access-tokens
  principal
  uint
)


(define-public (register-equipment (name (string-ascii 50)) (description (string-ascii 200)) (hourly-rate uint))
  (let
    (
      (equipment-id (var-get next-equipment-id))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set equipment equipment-id {
      name: name,
      description: description,
      hourly-rate: hourly-rate,
      is-active: true,
      owner: tx-sender
    })
    (var-set next-equipment-id (+ equipment-id u1))
    (ok equipment-id)
  )
)

(define-public (book-equipment (equipment-id uint) (start-hour uint) (duration uint))
  (let
    (
      (booking-id (var-get next-booking-id))
      (equipment-data (unwrap! (map-get? equipment equipment-id) err-not-found))
      (end-hour (+ start-hour duration))
      (total-cost (* (get hourly-rate equipment-data) duration))
    )
    (asserts! (get is-active equipment-data) err-equipment-offline)
    (asserts! (< start-hour u24) err-invalid-time)
    (asserts! (< end-hour u25) err-invalid-time)
    (asserts! (> duration u0) err-invalid-time)
    
    (try! (stx-transfer? total-cost tx-sender (get owner equipment-data)))
    
    (map-set bookings booking-id {
      equipment-id: equipment-id,
      user: tx-sender,
      start-time: start-hour,
      end-time: end-hour,
      total-cost: total-cost,
      is-active: true
    })
    
    (map-set user-access-tokens tx-sender booking-id)
    (var-set next-booking-id (+ booking-id u1))
    (ok booking-id)
  )
)

(define-public (cancel-booking (booking-id uint))
  (let
    (
      (booking-data (unwrap! (map-get? bookings booking-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get user booking-data)) err-unauthorized)
    (asserts! (get is-active booking-data) err-not-found)
    
    (map-set bookings booking-id (merge booking-data { is-active: false }))
    (ok true)
  )
)

(define-public (toggle-equipment-status (equipment-id uint))
  (let
    (
      (equipment-data (unwrap! (map-get? equipment equipment-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set equipment equipment-id (merge equipment-data { is-active: (not (get is-active equipment-data)) }))
    (ok true)
  )
)

(define-public (update-equipment-rate (equipment-id uint) (new-rate uint))
  (let
    (
      (equipment-data (unwrap! (map-get? equipment equipment-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set equipment equipment-id (merge equipment-data { hourly-rate: new-rate }))
    (ok true)
  )
)


(define-read-only (get-equipment (equipment-id uint))
  (map-get? equipment equipment-id)
)

(define-read-only (get-booking (booking-id uint))
  (map-get? bookings booking-id)
)

(define-read-only (get-user-access-token (user principal))
  (map-get? user-access-tokens user)
)

(define-read-only (get-total-equipment)
  (- (var-get next-equipment-id) u1)
)

(define-read-only (get-total-bookings)
  (- (var-get next-booking-id) u1)
)

(define-read-only (is-equipment-available-at (equipment-id uint) (hour uint))
  (ok true)
)


(define-map equipment-reviews
  { equipment-id: uint, reviewer: principal }
  {
    booking-id: uint,
    rating: uint,
    review-text: (string-ascii 300),
    timestamp: uint
  }
)

(define-map equipment-stats
  uint
  {
    total-ratings: uint,
    rating-sum: uint,
    review-count: uint
  }
)

(define-public (submit-review (equipment-id uint) (booking-id uint) (rating uint) (review-text (string-ascii 300)))
  (let
    (
      (booking-data (unwrap! (map-get? bookings booking-id) err-not-found))
      (equipment-data (unwrap! (map-get? equipment equipment-id) err-not-found))
      (review-key { equipment-id: equipment-id, reviewer: tx-sender })
      (current-stats (default-to { total-ratings: u0, rating-sum: u0, review-count: u0 } 
                                 (map-get? equipment-stats equipment-id)))
    )
    (asserts! (is-eq (get user booking-data) tx-sender) err-unauthorized)
    (asserts! (is-eq (get equipment-id booking-data) equipment-id) err-not-found)
    (asserts! (not (is-eq tx-sender (get owner equipment-data))) err-cannot-self-review)
    (asserts! (and (>= rating u1) (<= rating u5)) err-invalid-rating)
    (asserts! (is-none (map-get? equipment-reviews review-key)) err-review-exists)
    
    (map-set equipment-reviews review-key {
      booking-id: booking-id,
      rating: rating,
      review-text: review-text,
      timestamp: stacks-block-height
    })
    
    (map-set equipment-stats equipment-id {
      total-ratings: (+ (get total-ratings current-stats) rating),
      rating-sum: (+ (get rating-sum current-stats) rating),
      review-count: (+ (get review-count current-stats) u1)
    })
    
    (ok true)
  )
)

(define-read-only (get-equipment-review (equipment-id uint) (reviewer principal))
  (map-get? equipment-reviews { equipment-id: equipment-id, reviewer: reviewer })
)

(define-read-only (get-equipment-rating (equipment-id uint))
  (let
    (
      (stats (map-get? equipment-stats equipment-id))
    )
    (match stats
      some-stats (if (> (get review-count some-stats) u0)
                    (ok (/ (get total-ratings some-stats) (get review-count some-stats)))
                    (ok u0))
      (ok u0)
    )
  )
)

(define-read-only (get-equipment-stats (equipment-id uint))
  (default-to { total-ratings: u0, rating-sum: u0, review-count: u0 } 
              (map-get? equipment-stats equipment-id))
)
