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

(define-constant milestone-bronze u100)
(define-constant milestone-silver u500)
(define-constant milestone-gold u1500)
(define-constant milestone-platinum u5000)
(define-constant err-insufficient-points (err u200))
(define-constant err-invalid-discount (err u201))

(define-constant err-maintenance-conflict (err u300))
(define-constant err-warranty-expired (err u301))
(define-constant err-invalid-maintenance (err u302))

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


(define-map equipment-analytics
  uint
  {
    total-bookings: uint,
    completed-bookings: uint,
    total-hours-booked: uint,
    total-revenue: uint,
    peak-hour: uint,
    peak-hour-bookings: uint
  }
)

(define-map hourly-usage-stats
  { equipment-id: uint, hour: uint }
  uint
)

(define-map user-reputation
  principal
  {
    total-bookings: uint,
    completed-bookings: uint,
    cancelled-bookings: uint,
    reputation-score: uint
  }
)

(define-public (record-booking-completion (booking-id uint))
  (let
    (
      (booking-data (unwrap! (map-get? bookings booking-id) err-not-found))
      (equipment-id (get equipment-id booking-data))
      (user-principal (get user booking-data))
      (duration (- (get end-time booking-data) (get start-time booking-data)))
      (start-hour (get start-time booking-data))
      (current-analytics (default-to 
        { total-bookings: u0, completed-bookings: u0, total-hours-booked: u0, 
          total-revenue: u0, peak-hour: u0, peak-hour-bookings: u0 }
        (map-get? equipment-analytics equipment-id)))
      (hourly-key { equipment-id: equipment-id, hour: start-hour })
      (current-hourly (default-to u0 (map-get? hourly-usage-stats hourly-key)))
      (user-rep (default-to 
        { total-bookings: u0, completed-bookings: u0, cancelled-bookings: u0, reputation-score: u100 }
        (map-get? user-reputation user-principal)))
    )
    (asserts! (is-eq tx-sender (get user booking-data)) err-unauthorized)
    (asserts! (get is-active booking-data) err-booking-expired)
    
    (map-set equipment-analytics equipment-id {
      total-bookings: (get total-bookings current-analytics),
      completed-bookings: (+ (get completed-bookings current-analytics) u1),
      total-hours-booked: (+ (get total-hours-booked current-analytics) duration),
      total-revenue: (+ (get total-revenue current-analytics) (get total-cost booking-data)),
      peak-hour: (if (> (+ current-hourly u1) (get peak-hour-bookings current-analytics))
                   start-hour
                   (get peak-hour current-analytics)),
      peak-hour-bookings: (if (> (+ current-hourly u1) (get peak-hour-bookings current-analytics))
                           (+ current-hourly u1)
                           (get peak-hour-bookings current-analytics))
    })
    
    (map-set hourly-usage-stats hourly-key (+ current-hourly u1))
    
    (let
      (
        (new-completed (+ (get completed-bookings user-rep) u1))
        (new-total (get total-bookings user-rep))
        (new-score (if (> new-total u0) 
                     (/ (* new-completed u100) new-total) 
                     u100))
      )
      (map-set user-reputation user-principal {
        total-bookings: new-total,
        completed-bookings: new-completed,
        cancelled-bookings: (get cancelled-bookings user-rep),
        reputation-score: new-score
      })
    )
    
    (ok true)
  )
)

(define-public (update-user-stats-on-booking (equipment-id uint) (booking-id uint))
  (let
    (
      (booking-data (unwrap! (map-get? bookings booking-id) err-not-found))
      (user-principal (get user booking-data))
      (current-analytics (default-to 
        { total-bookings: u0, completed-bookings: u0, total-hours-booked: u0, 
          total-revenue: u0, peak-hour: u0, peak-hour-bookings: u0 }
        (map-get? equipment-analytics equipment-id)))
      (user-rep (default-to 
        { total-bookings: u0, completed-bookings: u0, cancelled-bookings: u0, reputation-score: u100 }
        (map-get? user-reputation user-principal)))
    )
    (map-set equipment-analytics equipment-id 
      (merge current-analytics { total-bookings: (+ (get total-bookings current-analytics) u1) }))
    
    (let
      (
        (new-total (+ (get total-bookings user-rep) u1))
        (new-completed (get completed-bookings user-rep))
        (new-score (if (> new-total u0) 
                     (/ (* new-completed u100) new-total) 
                     u100))
      )
      (map-set user-reputation user-principal {
        total-bookings: new-total,
        completed-bookings: new-completed,
        cancelled-bookings: (get cancelled-bookings user-rep),
        reputation-score: new-score
      })
    )
    (ok true)
  )
)

(define-read-only (get-equipment-analytics (equipment-id uint))
  (default-to 
    { total-bookings: u0, completed-bookings: u0, total-hours-booked: u0, 
      total-revenue: u0, peak-hour: u0, peak-hour-bookings: u0 }
    (map-get? equipment-analytics equipment-id))
)

(define-read-only (get-user-reputation (user principal))
  (default-to 
    { total-bookings: u0, completed-bookings: u0, cancelled-bookings: u0, reputation-score: u100 }
    (map-get? user-reputation user))
)

(define-read-only (get-hourly-usage (equipment-id uint) (hour uint))
  (default-to u0 (map-get? hourly-usage-stats { equipment-id: equipment-id, hour: hour }))
)

(define-read-only (get-equipment-utilization-rate (equipment-id uint))
  (let
    (
      (analytics (get-equipment-analytics equipment-id))
    )
    (if (> (get total-bookings analytics) u0)
      (/ (* (get completed-bookings analytics) u100) (get total-bookings analytics))
      u0)
  )
)

(define-map user-loyalty-points
  principal
  {
    total-points: uint,
    lifetime-points: uint,
    tier-level: uint,
    last-reward-block: uint
  }
)

(define-map tier-benefits
  uint
  {
    discount-percentage: uint,
    bonus-multiplier: uint
  }
)

(map-set tier-benefits u0 { discount-percentage: u0, bonus-multiplier: u1 })
(map-set tier-benefits u1 { discount-percentage: u5, bonus-multiplier: u2 })
(map-set tier-benefits u2 { discount-percentage: u10, bonus-multiplier: u3 })
(map-set tier-benefits u3 { discount-percentage: u15, bonus-multiplier: u4 })
(map-set tier-benefits u4 { discount-percentage: u25, bonus-multiplier: u5 })

(define-public (earn-loyalty-points (base-points uint))
  (let
    (
      (current-data (default-to 
        { total-points: u0, lifetime-points: u0, tier-level: u0, last-reward-block: u0 }
        (map-get? user-loyalty-points tx-sender)))
      (current-tier (get tier-level current-data))
      (tier-data (unwrap! (map-get? tier-benefits current-tier) err-not-found))
      (bonus-points (* base-points (get bonus-multiplier tier-data)))
      (new-total (+ (get total-points current-data) bonus-points))
      (new-lifetime (+ (get lifetime-points current-data) bonus-points))
      (new-tier (if (>= new-lifetime milestone-platinum) u4
                  (if (>= new-lifetime milestone-gold) u3
                    (if (>= new-lifetime milestone-silver) u2
                      (if (>= new-lifetime milestone-bronze) u1 u0)))))
    )
    (map-set user-loyalty-points tx-sender {
      total-points: new-total,
      lifetime-points: new-lifetime,
      tier-level: new-tier,
      last-reward-block: stacks-block-height
    })
    (ok new-total)
  )
)

(define-public (claim-tier-discount (equipment-id uint) (booking-hours uint))
  (let
    (
      (user-data (unwrap! (map-get? user-loyalty-points tx-sender) err-not-found))
      (equipment-data (unwrap! (map-get? equipment equipment-id) err-not-found))
      (tier-data (unwrap! (map-get? tier-benefits (get tier-level user-data)) err-not-found))
      (base-cost (* (get hourly-rate equipment-data) booking-hours))
      (discount-amount (/ (* base-cost (get discount-percentage tier-data)) u100))
      (final-cost (- base-cost discount-amount))
    )
    (asserts! (> (get tier-level user-data) u0) err-invalid-discount)
    (ok { original-cost: base-cost, discounted-cost: final-cost, savings: discount-amount })
  )
)

(define-read-only (get-user-loyalty-tier (user principal))
  (default-to 
    { total-points: u0, lifetime-points: u0, tier-level: u0, last-reward-block: u0 }
    (map-get? user-loyalty-points user))
)

(define-read-only (get-tier-benefits-info (tier uint))
  (map-get? tier-benefits tier)
)

(define-read-only (calculate-next-milestone (user principal))
  (let
    (
      (user-data (get-user-loyalty-tier user))
      (lifetime (get lifetime-points user-data))
    )
    (if (< lifetime milestone-bronze)
      (ok { next-tier: u1, points-needed: (- milestone-bronze lifetime) })
      (if (< lifetime milestone-silver)
        (ok { next-tier: u2, points-needed: (- milestone-silver lifetime) })
        (if (< lifetime milestone-gold)
          (ok { next-tier: u3, points-needed: (- milestone-gold lifetime) })
          (if (< lifetime milestone-platinum)
            (ok { next-tier: u4, points-needed: (- milestone-platinum lifetime) })
            (ok { next-tier: u4, points-needed: u0 })))))
  )
)

(define-map equipment-maintenance
  { equipment-id: uint, maintenance-id: uint }
  {
    service-type: (string-ascii 100),
    service-date: uint,
    cost: uint,
    technician: principal,
    notes: (string-ascii 200),
    next-service-due: uint
  }
)

(define-map equipment-warranty
  uint
  {
    warranty-start: uint,
    warranty-end: uint,
    warranty-provider: (string-ascii 100),
    coverage-amount: uint,
    is-active: bool
  }
)

(define-map maintenance-windows
  { equipment-id: uint, window-start: uint }
  {
    window-end: uint,
    reason: (string-ascii 150)
  }
)

(define-map equipment-service-counter
  uint
  uint
)

(define-public (log-maintenance (equipment-id uint) (service-type (string-ascii 100)) 
                                (cost uint) (notes (string-ascii 200)) (next-due uint))
  (let
    (
      (equipment-data (unwrap! (map-get? equipment equipment-id) err-not-found))
      (service-count (default-to u0 (map-get? equipment-service-counter equipment-id)))
    )
    (asserts! (is-eq tx-sender (get owner equipment-data)) err-unauthorized)
    (map-set equipment-maintenance 
      { equipment-id: equipment-id, maintenance-id: service-count }
      {
        service-type: service-type,
        service-date: stacks-block-height,
        cost: cost,
        technician: tx-sender,
        notes: notes,
        next-service-due: next-due
      })
    (map-set equipment-service-counter equipment-id (+ service-count u1))
    (ok service-count)
  )
)

(define-public (register-warranty (equipment-id uint) (duration uint) 
                                  (provider (string-ascii 100)) (coverage uint))
  (let
    (
      (equipment-data (unwrap! (map-get? equipment equipment-id) err-not-found))
      (start-block stacks-block-height)
      (end-block (+ start-block duration))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set equipment-warranty equipment-id {
      warranty-start: start-block,
      warranty-end: end-block,
      warranty-provider: provider,
      coverage-amount: coverage,
      is-active: true
    })
    (ok true)
  )
)

(define-read-only (get-maintenance-record (equipment-id uint) (maintenance-id uint))
  (map-get? equipment-maintenance { equipment-id: equipment-id, maintenance-id: maintenance-id })
)

(define-read-only (get-warranty-info (equipment-id uint))
  (map-get? equipment-warranty equipment-id)
)

(define-read-only (is-warranty-valid (equipment-id uint))
  (match (map-get? equipment-warranty equipment-id)
    warranty-data (and (get is-active warranty-data) 
                      (< stacks-block-height (get warranty-end warranty-data)))
    false)
)

(define-read-only (get-total-maintenance-cost (equipment-id uint))
  (ok u0)
)