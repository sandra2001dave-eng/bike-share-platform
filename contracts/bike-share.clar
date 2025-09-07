
;; title: bike-share
;; version: 1.0.0
;; summary: Urban bike sharing platform with station management and usage tracking
;; description: Smart contract for managing bike sharing systems with stations, bikes, user accounts, rentals, and maintenance

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_BIKE_UNAVAILABLE (err u103))
(define-constant ERR_STATION_FULL (err u104))
(define-constant ERR_INSUFFICIENT_BALANCE (err u105))
(define-constant ERR_INVALID_STATUS (err u106))
(define-constant ERR_ALREADY_EXISTS (err u107))
(define-constant ERR_MAINTENANCE_REQUIRED (err u108))

;; Rental rates in microSTX
(define-constant RENTAL_RATE_PER_HOUR u1000000) ;; 1 STX per hour
(define-constant DEPOSIT_AMOUNT u5000000) ;; 5 STX deposit

;; data vars
(define-data-var next-station-id uint u1)
(define-data-var next-bike-id uint u1)
(define-data-var next-rental-id uint u1)
(define-data-var total-revenue uint u0)

;; data maps
;; Station management
(define-map stations
  { station-id: uint }
  {
    name: (string-ascii 50),
    location: (string-ascii 100),
    capacity: uint,
    available-bikes: uint,
    status: (string-ascii 10), ;; "active" or "inactive"
    created-at: uint
  }
)

;; Bike tracking
(define-map bikes
  { bike-id: uint }
  {
    station-id: (optional uint),
    status: (string-ascii 15), ;; "available", "rented", "maintenance"
    battery-level: uint, ;; 0-100 for e-bikes
    last-maintenance: uint,
    total-rides: uint,
    created-at: uint
  }
)

;; User accounts
(define-map users
  { user: principal }
  {
    balance: uint,
    total-rides: uint,
    membership-status: (string-ascii 10), ;; "basic", "premium"
    joined-at: uint
  }
)

;; Active rentals
(define-map rentals
  { rental-id: uint }
  {
    user: principal,
    bike-id: uint,
    start-station-id: uint,
    start-time: uint,
    end-station-id: (optional uint),
    end-time: (optional uint),
    cost: uint,
    deposit-paid: uint,
    status: (string-ascii 10) ;; "active", "completed"
  }
)

;; Maintenance records
(define-map maintenance-records
  { bike-id: uint, timestamp: uint }
  {
    maintenance-type: (string-ascii 20),
    description: (string-ascii 200),
    cost: uint,
    performed-by: principal
  }
)

;; public functions

;; Station management
(define-public (create-station (name (string-ascii 50)) (location (string-ascii 100)) (capacity uint))
  (let
    ((station-id (var-get next-station-id)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (> capacity u0) ERR_INVALID_AMOUNT)
    (map-set stations
      { station-id: station-id }
      {
        name: name,
        location: location,
        capacity: capacity,
        available-bikes: u0,
        status: "active",
        created-at: stacks-block-height
      }
    )
    (var-set next-station-id (+ station-id u1))
    (ok station-id)
  )
)

;; Add bike to system
(define-public (add-bike (station-id uint) (battery-level uint))
  (let
    ((bike-id (var-get next-bike-id))
     (station (unwrap! (map-get? stations { station-id: station-id }) ERR_NOT_FOUND)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (<= battery-level u100) ERR_INVALID_AMOUNT)
    (asserts! (< (get available-bikes station) (get capacity station)) ERR_STATION_FULL)
    (map-set bikes
      { bike-id: bike-id }
      {
        station-id: (some station-id),
        status: "available",
        battery-level: battery-level,
        last-maintenance: stacks-block-height,
        total-rides: u0,
        created-at: stacks-block-height
      }
    )
    (map-set stations
      { station-id: station-id }
      (merge station { available-bikes: (+ (get available-bikes station) u1) })
    )
    (var-set next-bike-id (+ bike-id u1))
    (ok bike-id)
  )
)

;; User registration and account management
(define-public (register-user (membership (string-ascii 10)))
  (let
    ((existing-user (map-get? users { user: tx-sender })))
    (asserts! (is-none existing-user) ERR_ALREADY_EXISTS)
    (asserts! (or (is-eq membership "basic") (is-eq membership "premium")) ERR_INVALID_STATUS)
    (map-set users
      { user: tx-sender }
      {
        balance: u0,
        total-rides: u0,
        membership-status: membership,
        joined-at: stacks-block-height
      }
    )
    (ok true)
  )
)

;; Add funds to user account
(define-public (add-funds (amount uint))
  (let
    ((user-data (unwrap! (map-get? users { user: tx-sender }) ERR_NOT_FOUND)))
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set users
      { user: tx-sender }
      (merge user-data { balance: (+ (get balance user-data) amount) })
    )
    (ok true)
  )
)

;; Rent a bike
(define-public (rent-bike (bike-id uint))
  (let
    ((bike (unwrap! (map-get? bikes { bike-id: bike-id }) ERR_NOT_FOUND))
     (user-data (unwrap! (map-get? users { user: tx-sender }) ERR_NOT_FOUND))
     (rental-id (var-get next-rental-id))
     (station-id (unwrap! (get station-id bike) ERR_BIKE_UNAVAILABLE)))
    (asserts! (is-eq (get status bike) "available") ERR_BIKE_UNAVAILABLE)
    (asserts! (>= (get balance user-data) DEPOSIT_AMOUNT) ERR_INSUFFICIENT_BALANCE)
    (asserts! (> (get battery-level bike) u10) ERR_MAINTENANCE_REQUIRED)
    
    ;; Update bike status
    (map-set bikes
      { bike-id: bike-id }
      (merge bike {
        station-id: none,
        status: "rented",
        total-rides: (+ (get total-rides bike) u1)
      })
    )
    
    ;; Update station availability
    (let ((station (unwrap! (map-get? stations { station-id: station-id }) ERR_NOT_FOUND)))
      (map-set stations
        { station-id: station-id }
        (merge station { available-bikes: (- (get available-bikes station) u1) })
      )
    )
    
    ;; Deduct deposit from user balance
    (map-set users
      { user: tx-sender }
      (merge user-data { balance: (- (get balance user-data) DEPOSIT_AMOUNT) })
    )
    
    ;; Create rental record
    (map-set rentals
      { rental-id: rental-id }
      {
        user: tx-sender,
        bike-id: bike-id,
        start-station-id: station-id,
        start-time: stacks-block-height,
        end-station-id: none,
        end-time: none,
        cost: u0,
        deposit-paid: DEPOSIT_AMOUNT,
        status: "active"
      }
    )
    
    (var-set next-rental-id (+ rental-id u1))
    (ok rental-id)
  )
)

;; Return a bike
(define-public (return-bike (rental-id uint) (end-station-id uint))
  (let
    ((rental (unwrap! (map-get? rentals { rental-id: rental-id }) ERR_NOT_FOUND))
     (bike-id (get bike-id rental))
     (bike (unwrap! (map-get? bikes { bike-id: bike-id }) ERR_NOT_FOUND))
     (station (unwrap! (map-get? stations { station-id: end-station-id }) ERR_NOT_FOUND))
     (user-data (unwrap! (map-get? users { user: tx-sender }) ERR_NOT_FOUND))
     (ride-duration (- stacks-block-height (get start-time rental)))
     (rental-cost (/ (* ride-duration RENTAL_RATE_PER_HOUR) u144))) ;; 144 blocks approx 1 hour
    
    (asserts! (is-eq (get user rental) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status rental) "active") ERR_INVALID_STATUS)
    (asserts! (< (get available-bikes station) (get capacity station)) ERR_STATION_FULL)
    
    ;; Update bike status and location
    (map-set bikes
      { bike-id: bike-id }
      (merge bike {
        station-id: (some end-station-id),
        status: "available"
      })
    )
    
    ;; Update station availability
    (map-set stations
      { station-id: end-station-id }
      (merge station { available-bikes: (+ (get available-bikes station) u1) })
    )
    
    ;; Process payment and refund deposit
    (let ((total-cost (if (<= rental-cost (get deposit-paid rental)) rental-cost (get deposit-paid rental)))
          (refund (- (get deposit-paid rental) total-cost)))
      (map-set users
        { user: tx-sender }
        (merge user-data {
          balance: (+ (get balance user-data) refund),
          total-rides: (+ (get total-rides user-data) u1)
        })
      )
      
      ;; Update rental record
      (map-set rentals
        { rental-id: rental-id }
        (merge rental {
          end-station-id: (some end-station-id),
          end-time: (some stacks-block-height),
          cost: total-cost,
          status: "completed"
        })
      )
      
      ;; Add to total revenue
      (var-set total-revenue (+ (var-get total-revenue) total-cost))
      (ok { cost: total-cost, refund: refund })
    )
  )
)

;; Schedule maintenance
(define-public (schedule-maintenance (bike-id uint) (maintenance-type (string-ascii 20)) (description (string-ascii 200)) (cost uint))
  (let
    ((bike (unwrap! (map-get? bikes { bike-id: bike-id }) ERR_NOT_FOUND)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status bike) "available") ERR_INVALID_STATUS)
    
    ;; Update bike status
    (map-set bikes
      { bike-id: bike-id }
      (merge bike {
        status: "maintenance",
        last-maintenance: stacks-block-height
      })
    )
    
    ;; Record maintenance
    (map-set maintenance-records
      { bike-id: bike-id, timestamp: stacks-block-height }
      {
        maintenance-type: maintenance-type,
        description: description,
        cost: cost,
        performed-by: tx-sender
      }
    )
    (ok true)
  )
)

;; Complete maintenance
(define-public (complete-maintenance (bike-id uint))
  (let
    ((bike (unwrap! (map-get? bikes { bike-id: bike-id }) ERR_NOT_FOUND)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status bike) "maintenance") ERR_INVALID_STATUS)
    
    (map-set bikes
      { bike-id: bike-id }
      (merge bike { status: "available" })
    )
    (ok true)
  )
)

;; read only functions

;; Get station info
(define-read-only (get-station (station-id uint))
  (map-get? stations { station-id: station-id })
)

;; Get bike info
(define-read-only (get-bike (bike-id uint))
  (map-get? bikes { bike-id: bike-id })
)

;; Get user info
(define-read-only (get-user (user principal))
  (map-get? users { user: user })
)

;; Get rental info
(define-read-only (get-rental (rental-id uint))
  (map-get? rentals { rental-id: rental-id })
)

;; Get system stats
(define-read-only (get-system-stats)
  {
    total-stations: (- (var-get next-station-id) u1),
    total-bikes: (- (var-get next-bike-id) u1),
    total-rentals: (- (var-get next-rental-id) u1),
    total-revenue: (var-get total-revenue)
  }
)

;; Get available bikes at station
(define-read-only (get-available-bikes-at-station (station-id uint))
  (match (map-get? stations { station-id: station-id })
    station (ok (get available-bikes station))
    ERR_NOT_FOUND
  )
)

