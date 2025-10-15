;; Ride Matching System Contract
;; Handles driver-passenger matching, dynamic pricing, payments, and safety protocols

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-state (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-ride-not-available (err u104))
(define-constant err-already-matched (err u105))
(define-constant min-ride-fee u1000000) ;; 1 STX minimum
(define-constant base-surge-multiplier u100) ;; 1.0x base multiplier

;; Data Variables
(define-data-var next-ride-id uint u1)
(define-data-var platform-fee-percentage uint u5) ;; 5% platform fee
(define-data-var emergency-contact principal contract-owner)

;; Data Maps
(define-map rides uint {
  driver: principal,
  passenger: (optional principal),
  pickup-location: {lat: int, lng: int},
  destination: {lat: int, lng: int},
  fare: uint,
  status: (string-ascii 20),
  created-at: uint,
  completed-at: (optional uint),
  rating: (optional uint)
})

(define-map driver-profiles principal {
  name: (string-ascii 50),
  vehicle-info: (string-ascii 100),
  rating: uint,
  total-rides: uint,
  is-active: bool,
  last-location: {lat: int, lng: int}
})

(define-map passenger-profiles principal {
  name: (string-ascii 50),
  rating: uint,
  total-rides: uint
})

(define-map ride-payments uint {
  amount: uint,
  driver-payout: uint,
  platform-fee: uint,
  is-paid: bool
})

(define-map driver-earnings principal {
  total-earned: uint,
  pending-withdrawal: uint
})

;; Public Functions

;; Register as a driver
(define-public (register-driver (name (string-ascii 50)) (vehicle-info (string-ascii 100)))
  (begin
    (asserts! (is-none (map-get? driver-profiles tx-sender)) err-already-matched)
    (map-set driver-profiles tx-sender {
      name: name,
      vehicle-info: vehicle-info,
      rating: u500, ;; Starting rating of 5.0
      total-rides: u0,
      is-active: true,
      last-location: {lat: 0, lng: 0}
    })
    (ok true)
  )
)

;; Register as a passenger
(define-public (register-passenger (name (string-ascii 50)))
  (begin
    (asserts! (is-none (map-get? passenger-profiles tx-sender)) err-already-matched)
    (map-set passenger-profiles tx-sender {
      name: name,
      rating: u500, ;; Starting rating of 5.0
      total-rides: u0
    })
    (ok true)
  )
)

;; Driver creates a ride offer
(define-public (create-ride-offer 
  (pickup-lat int) 
  (pickup-lng int)
  (dest-lat int)
  (dest-lng int)
  (fare uint))
  (let 
    (
      (ride-id (var-get next-ride-id))
      (driver-profile (unwrap! (map-get? driver-profiles tx-sender) err-not-found))
    )
    (asserts! (get is-active driver-profile) err-unauthorized)
    (asserts! (>= fare min-ride-fee) err-insufficient-funds)
    
    (map-set rides ride-id {
      driver: tx-sender,
      passenger: none,
      pickup-location: {lat: pickup-lat, lng: pickup-lng},
      destination: {lat: dest-lat, lng: dest-lng},
      fare: fare,
      status: "available",
      created-at: stacks-block-height,
      completed-at: none,
      rating: none
    })
    
    (var-set next-ride-id (+ ride-id u1))
    (ok ride-id)
  )
)

;; Passenger books a ride
(define-public (book-ride (ride-id uint))
  (let 
    (
      (ride (unwrap! (map-get? rides ride-id) err-not-found))
      (passenger-profile (unwrap! (map-get? passenger-profiles tx-sender) err-not-found))
    )
    (asserts! (is-eq (get status ride) "available") err-ride-not-available)
    (asserts! (is-none (get passenger ride)) err-already-matched)
    
    ;; Transfer fare to contract
    (try! (stx-transfer? (get fare ride) tx-sender (as-contract tx-sender)))
    
    ;; Update ride with passenger
    (map-set rides ride-id (merge ride {
      passenger: (some tx-sender),
      status: "booked"
    }))
    
    ;; Record payment details
    (let 
      (
        (platform-fee (/ (* (get fare ride) (var-get platform-fee-percentage)) u100))
        (driver-payout (- (get fare ride) platform-fee))
      )
      (map-set ride-payments ride-id {
        amount: (get fare ride),
        driver-payout: driver-payout,
        platform-fee: platform-fee,
        is-paid: false
      })
    )
    
    (ok true)
  )
)

;; Driver starts the ride
(define-public (start-ride (ride-id uint))
  (let 
    (
      (ride (unwrap! (map-get? rides ride-id) err-not-found))
    )
    (asserts! (is-eq (get driver ride) tx-sender) err-unauthorized)
    (asserts! (is-eq (get status ride) "booked") err-invalid-state)
    
    (map-set rides ride-id (merge ride {
      status: "in-progress"
    }))
    
    (ok true)
  )
)

;; Complete the ride and process payment
(define-public (complete-ride (ride-id uint))
  (let 
    (
      (ride (unwrap! (map-get? rides ride-id) err-not-found))
      (payment (unwrap! (map-get? ride-payments ride-id) err-not-found))
    )
    (asserts! (is-eq (get driver ride) tx-sender) err-unauthorized)
    (asserts! (is-eq (get status ride) "in-progress") err-invalid-state)
    
    ;; Pay driver
    (try! (as-contract (stx-transfer? (get driver-payout payment) tx-sender (get driver ride))))
    
    ;; Update ride status
    (map-set rides ride-id (merge ride {
      status: "completed",
      completed-at: (some stacks-block-height)
    }))
    
    ;; Update payment status
    (map-set ride-payments ride-id (merge payment {
      is-paid: true
    }))
    
    ;; Update driver stats
    (let 
      (
        (driver-profile (unwrap! (map-get? driver-profiles (get driver ride)) err-not-found))
        (current-earnings (default-to {total-earned: u0, pending-withdrawal: u0} 
                          (map-get? driver-earnings (get driver ride))))
      )
      (map-set driver-profiles (get driver ride) (merge driver-profile {
        total-rides: (+ (get total-rides driver-profile) u1)
      }))
      
      (map-set driver-earnings (get driver ride) (merge current-earnings {
        total-earned: (+ (get total-earned current-earnings) (get driver-payout payment))
      }))
    )
    
    (ok true)
  )
)

;; Rate a completed ride
(define-public (rate-ride (ride-id uint) (rating uint))
  (let 
    (
      (ride (unwrap! (map-get? rides ride-id) err-not-found))
    )
    (asserts! (or (is-eq (get driver ride) tx-sender) 
                  (is-eq (unwrap-panic (get passenger ride)) tx-sender)) err-unauthorized)
    (asserts! (is-eq (get status ride) "completed") err-invalid-state)
    (asserts! (and (<= rating u500) (>= rating u100)) err-invalid-state)
    
    (map-set rides ride-id (merge ride {
      rating: (some rating)
    }))
    
    (ok true)
  )
)

;; Update driver location
(define-public (update-driver-location (lat int) (lng int))
  (let 
    (
      (driver-profile (unwrap! (map-get? driver-profiles tx-sender) err-not-found))
    )
    (map-set driver-profiles tx-sender (merge driver-profile {
      last-location: {lat: lat, lng: lng}
    }))
    (ok true)
  )
)

;; Toggle driver availability
(define-public (toggle-driver-status)
  (let 
    (
      (driver-profile (unwrap! (map-get? driver-profiles tx-sender) err-not-found))
    )
    (map-set driver-profiles tx-sender (merge driver-profile {
      is-active: (not (get is-active driver-profile))
    }))
    (ok (not (get is-active driver-profile)))
  )
)

;; Read Only Functions

(define-read-only (get-ride (ride-id uint))
  (map-get? rides ride-id)
)

(define-read-only (get-driver-profile (driver principal))
  (map-get? driver-profiles driver)
)

(define-read-only (get-passenger-profile (passenger principal))
  (map-get? passenger-profiles passenger)
)

(define-read-only (get-ride-payment (ride-id uint))
  (map-get? ride-payments ride-id)
)

(define-read-only (get-driver-earnings (driver principal))
  (default-to {total-earned: u0, pending-withdrawal: u0} (map-get? driver-earnings driver))
)

(define-read-only (calculate-surge-pricing (base-fare uint) (demand-level uint))
  (let 
    (
      (surge-multiplier (+ base-surge-multiplier (* demand-level u10)))
    )
    (/ (* base-fare surge-multiplier) u100)
  )
)

(define-read-only (get-platform-stats)
  {
    next-ride-id: (var-get next-ride-id),
    platform-fee-percentage: (var-get platform-fee-percentage),
    min-ride-fee: min-ride-fee
  }
)

