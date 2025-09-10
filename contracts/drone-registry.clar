;; drone-registry
;; Smart contract for managing drone registration, capabilities, status, and location tracking
;; in a decentralized drone delivery coordination system

;; constants
;;
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u300))
(define-constant ERR-DRONE-NOT-FOUND (err u301))
(define-constant ERR-DRONE-EXISTS (err u302))
(define-constant ERR-INVALID-STATUS (err u303))
(define-constant ERR-INVALID-CAPACITY (err u304))
(define-constant ERR-INVALID-LOCATION (err u305))
(define-constant ERR-MAINTENANCE-REQUIRED (err u306))

;; Drone status constants
(define-constant STATUS-OFFLINE u0)
(define-constant STATUS-AVAILABLE u1)
(define-constant STATUS-ASSIGNED u2)
(define-constant STATUS-IN-TRANSIT u3)
(define-constant STATUS-MAINTENANCE u4)
(define-constant STATUS-SUSPENDED u5)

;; Drone capability flags
(define-constant CAP-STANDARD-DELIVERY u1)
(define-constant CAP-FRAGILE-ITEMS u2)
(define-constant CAP-TEMPERATURE-CONTROLLED u4)
(define-constant CAP-HAZARDOUS-MATERIALS u8)
(define-constant CAP-HEAVY-LIFT u16)

;; data vars
;;
(define-data-var drone-counter uint u0)
(define-data-var heartbeat-timeout uint u144) ;; ~24 hours in blocks
(define-data-var maintenance-threshold uint u100) ;; flight hours before maintenance

;; data maps
;;
(define-map drones
    { drone-id: uint }
    {
        owner: principal,
        operator: principal,
        drone-model: (string-ascii 50),
        serial-number: (string-ascii 50),
        registration-date: uint,
        status: uint,
        capabilities: uint,
        max-payload-kg: uint,
        max-range-km: uint,
        battery-level: uint,
        flight-hours: uint,
        total-deliveries: uint,
        success-rate: uint,
        last-maintenance: uint,
        is-active: bool
    }
)

(define-map drone-locations
    { drone-id: uint }
    {
        latitude: int,
        longitude: int,
        altitude: uint,
        heading: uint,
        speed: uint,
        timestamp: uint,
        accuracy: uint
    }
)

(define-map drone-ratings
    { drone-id: uint }
    {
        total-ratings: uint,
        rating-sum: uint,
        average-rating: uint,
        reliability-score: uint
    }
)

(define-map operator-drones
    { operator: principal }
    { drone-ids: (list 20 uint) }
)

(define-map drone-assignments
    { drone-id: uint }
    {
        delivery-id: (optional uint),
        assignment-time: (optional uint),
        estimated-completion: (optional uint)
    }
)

(define-map drone-maintenance-log
    { drone-id: uint, maintenance-id: uint }
    {
        maintenance-type: (string-ascii 50),
        performed-by: principal,
        maintenance-date: uint,
        parts-replaced: (string-ascii 200),
        cost: uint,
        next-maintenance-due: uint
    }
)

;; public functions
;;
(define-public (register-drone
    (drone-model (string-ascii 50))
    (serial-number (string-ascii 50))
    (capabilities uint)
    (max-payload-kg uint)
    (max-range-km uint)
)
    (let
        (
            (new-drone-id (+ (var-get drone-counter) u1))
        )
        (asserts! (> (len drone-model) u0) ERR-INVALID-STATUS)
        (asserts! (> (len serial-number) u0) ERR-INVALID-STATUS)
        (asserts! (> max-payload-kg u0) ERR-INVALID-CAPACITY)
        (asserts! (> max-range-km u0) ERR-INVALID-CAPACITY)
        (asserts! (<= capabilities u31) ERR-INVALID-STATUS) ;; Max 5 capability flags
        
        (map-set drones
            { drone-id: new-drone-id }
            {
                owner: tx-sender,
                operator: tx-sender,
                drone-model: drone-model,
                serial-number: serial-number,
                registration-date: block-height,
                status: STATUS-OFFLINE,
                capabilities: capabilities,
                max-payload-kg: max-payload-kg,
                max-range-km: max-range-km,
                battery-level: u100,
                flight-hours: u0,
                total-deliveries: u0,
                success-rate: u100,
                last-maintenance: block-height,
                is-active: true
            }
        )
        
        ;; Initialize ratings
        (map-set drone-ratings
            { drone-id: new-drone-id }
            {
                total-ratings: u0,
                rating-sum: u0,
                average-rating: u0,
                reliability-score: u100
            }
        )
        
        ;; Add to operator's drone list
        (let ((current-drones (default-to (list) (get drone-ids (map-get? operator-drones { operator: tx-sender })))))
            (map-set operator-drones
                { operator: tx-sender }
                { drone-ids: (unwrap! (as-max-len? (append current-drones new-drone-id) u20) ERR-INVALID-STATUS) }
            )
        )
        
        (var-set drone-counter new-drone-id)
        (ok new-drone-id)
    )
)

(define-public (update-drone-status
    (drone-id uint)
    (new-status uint)
)
    (let
        (
            (drone-data (unwrap! (map-get? drones { drone-id: drone-id }) ERR-DRONE-NOT-FOUND))
        )
        (asserts! (or (is-eq tx-sender (get owner drone-data)) (is-eq tx-sender (get operator drone-data))) ERR-NOT-AUTHORIZED)
        (asserts! (<= new-status STATUS-SUSPENDED) ERR-INVALID-STATUS)
        
        (map-set drones
            { drone-id: drone-id }
            (merge drone-data { status: new-status })
        )
        
        (ok true)
    )
)

(define-public (update-location
    (drone-id uint)
    (latitude int)
    (longitude int)
    (altitude uint)
    (heading uint)
    (speed uint)
    (accuracy uint)
)
    (let
        (
            (drone-data (unwrap! (map-get? drones { drone-id: drone-id }) ERR-DRONE-NOT-FOUND))
        )
        (asserts! (or (is-eq tx-sender (get owner drone-data)) (is-eq tx-sender (get operator drone-data))) ERR-NOT-AUTHORIZED)
        (asserts! (get is-active drone-data) ERR-DRONE-NOT-FOUND)
        (asserts! (<= heading u360) ERR-INVALID-LOCATION)
        (asserts! (<= altitude u10000) ERR-INVALID-LOCATION) ;; Max 10km altitude
        
        (map-set drone-locations
            { drone-id: drone-id }
            {
                latitude: latitude,
                longitude: longitude,
                altitude: altitude,
                heading: heading,
                speed: speed,
                timestamp: block-height,
                accuracy: accuracy
            }
        )
        
        (ok true)
    )
)

(define-public (assign-delivery
    (drone-id uint)
    (delivery-id uint)
    (estimated-completion uint)
)
    (let
        (
            (drone-data (unwrap! (map-get? drones { drone-id: drone-id }) ERR-DRONE-NOT-FOUND))
        )
        (asserts! (is-eq (get status drone-data) STATUS-AVAILABLE) ERR-INVALID-STATUS)
        (asserts! (get is-active drone-data) ERR-DRONE-NOT-FOUND)
        (asserts! (> estimated-completion block-height) ERR-INVALID-STATUS)
        
        ;; Update drone status to assigned
        (map-set drones
            { drone-id: drone-id }
            (merge drone-data { status: STATUS-ASSIGNED })
        )
        
        ;; Record assignment
        (map-set drone-assignments
            { drone-id: drone-id }
            {
                delivery-id: (some delivery-id),
                assignment-time: (some block-height),
                estimated-completion: (some estimated-completion)
            }
        )
        
        (ok true)
    )
)

(define-public (complete-delivery
    (drone-id uint)
    (success bool)
    (flight-time-hours uint)
)
    (let
        (
            (drone-data (unwrap! (map-get? drones { drone-id: drone-id }) ERR-DRONE-NOT-FOUND))
            (new-flight-hours (+ (get flight-hours drone-data) flight-time-hours))
            (new-total-deliveries (+ (get total-deliveries drone-data) u1))
            (new-success-count (if success (+ (get total-deliveries drone-data) u1) (get total-deliveries drone-data)))
            (new-success-rate (if (> new-total-deliveries u0) (/ (* new-success-count u100) new-total-deliveries) u100))
        )
        (asserts! (or (is-eq tx-sender (get owner drone-data)) (is-eq tx-sender (get operator drone-data))) ERR-NOT-AUTHORIZED)
        
        ;; Update drone statistics
        (map-set drones
            { drone-id: drone-id }
            (merge drone-data {
                status: STATUS-AVAILABLE,
                flight-hours: new-flight-hours,
                total-deliveries: new-total-deliveries,
                success-rate: new-success-rate
            })
        )
        
        ;; Clear assignment
        (map-set drone-assignments
            { drone-id: drone-id }
            {
                delivery-id: none,
                assignment-time: none,
                estimated-completion: none
            }
        )
        
        (ok true)
    )
)

(define-public (rate-drone
    (drone-id uint)
    (rating uint)
)
    (let
        (
            (drone-data (unwrap! (map-get? drones { drone-id: drone-id }) ERR-DRONE-NOT-FOUND))
            (rating-data (unwrap! (map-get? drone-ratings { drone-id: drone-id }) ERR-DRONE-NOT-FOUND))
            (new-total-ratings (+ (get total-ratings rating-data) u1))
            (new-rating-sum (+ (get rating-sum rating-data) rating))
            (new-average (/ new-rating-sum new-total-ratings))
        )
        (asserts! (and (>= rating u1) (<= rating u5)) ERR-INVALID-STATUS)
        
        (map-set drone-ratings
            { drone-id: drone-id }
            {
                total-ratings: new-total-ratings,
                rating-sum: new-rating-sum,
                average-rating: new-average,
                reliability-score: (if (> (+ new-average (* (get success-rate drone-data) u2) u10) u100) u100 (+ new-average (* (get success-rate drone-data) u2) u10))
            }
        )
        
        (ok true)
    )
)

(define-public (deactivate-drone (drone-id uint))
    (let
        (
            (drone-data (unwrap! (map-get? drones { drone-id: drone-id }) ERR-DRONE-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (get owner drone-data)) ERR-NOT-AUTHORIZED)
        
        (map-set drones
            { drone-id: drone-id }
            (merge drone-data {
                status: STATUS-OFFLINE,
                is-active: false
            })
        )
        
        (ok true)
    )
)

;; read only functions
;;
(define-read-only (get-drone-info (drone-id uint))
    (map-get? drones { drone-id: drone-id })
)

(define-read-only (get-drone-location (drone-id uint))
    (map-get? drone-locations { drone-id: drone-id })
)

(define-read-only (get-drone-rating (drone-id uint))
    (map-get? drone-ratings { drone-id: drone-id })
)

(define-read-only (get-drones-by-operator (operator principal))
    (get drone-ids (map-get? operator-drones { operator: operator }))
)

(define-read-only (get-drone-assignment (drone-id uint))
    (map-get? drone-assignments { drone-id: drone-id })
)

(define-read-only (get-total-drones)
    (var-get drone-counter)
)

(define-read-only (is-drone-available (drone-id uint))
    (match (map-get? drones { drone-id: drone-id })
        drone-data (and (is-eq (get status drone-data) STATUS-AVAILABLE)
                       (get is-active drone-data)
                       (< (get flight-hours drone-data) (var-get maintenance-threshold)))
        false
    )
)

(define-read-only (check-maintenance-due (drone-id uint))
    (match (map-get? drones { drone-id: drone-id })
        drone-data (>= (get flight-hours drone-data) (var-get maintenance-threshold))
        false
    )
)

;; private functions
;;
(define-private (calculate-reliability-score (success-rate uint) (average-rating uint))
    (/ (+ (* success-rate u3) (* average-rating u20) u50) u4)
)
