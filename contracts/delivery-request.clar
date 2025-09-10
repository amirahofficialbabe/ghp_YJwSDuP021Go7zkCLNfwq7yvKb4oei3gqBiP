;; delivery-request
;; Smart contract for managing delivery requests, bids, assignments, and completion
;; in a decentralized drone delivery coordination system

;; constants
;;
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u400))
(define-constant ERR-REQUEST-NOT-FOUND (err u401))
(define-constant ERR-REQUEST-EXISTS (err u402))
(define-constant ERR-INVALID-STATUS (err u403))
(define-constant ERR-INVALID-BID (err u404))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u405))
(define-constant ERR-REQUEST-EXPIRED (err u406))
(define-constant ERR-ALREADY-ASSIGNED (err u407))

;; Delivery status constants
(define-constant STATUS-PENDING u1)
(define-constant STATUS-BIDDING u2)
(define-constant STATUS-ASSIGNED u3)
(define-constant STATUS-PICKED-UP u4)
(define-constant STATUS-IN-TRANSIT u5)
(define-constant STATUS-DELIVERED u6)
(define-constant STATUS-CANCELLED u7)
(define-constant STATUS-FAILED u8)

;; Priority levels
(define-constant PRIORITY-STANDARD u1)
(define-constant PRIORITY-EXPRESS u2)
(define-constant PRIORITY-URGENT u3)
(define-constant PRIORITY-EMERGENCY u4)

;; data vars
;;
(define-data-var request-counter uint u0)
(define-data-var bid-counter uint u0)
(define-data-var platform-fee-percentage uint u5) ;; 5% platform fee
(define-data-var min-bid-duration uint u6) ;; ~1 hour minimum bidding

;; data maps
;;
(define-map delivery-requests
    { request-id: uint }
    {
        requester: principal,
        pickup-address: (string-ascii 200),
        delivery-address: (string-ascii 200),
        pickup-latitude: int,
        pickup-longitude: int,
        delivery-latitude: int,
        delivery-longitude: int,
        item-description: (string-ascii 500),
        item-weight-kg: uint,
        item-dimensions: (string-ascii 100),
        special-requirements: (string-ascii 200),
        priority: uint,
        requested-delivery-time: uint,
        max-payment: uint,
        status: uint,
        created-at: uint,
        bidding-deadline: uint,
        assigned-drone: (optional uint),
        final-payment: (optional uint)
    }
)

(define-map delivery-bids
    { request-id: uint, bid-id: uint }
    {
        drone-id: uint,
        operator: principal,
        bid-amount: uint,
        estimated-pickup-time: uint,
        estimated-delivery-time: uint,
        bid-timestamp: uint,
        message: (string-ascii 200),
        is-active: bool
    }
)

(define-map request-bids
    { request-id: uint }
    { bid-ids: (list 20 uint) }
)

(define-map delivery-progress
    { request-id: uint }
    {
        pickup-confirmed: bool,
        pickup-timestamp: (optional uint),
        in-transit-timestamp: (optional uint),
        delivery-confirmed: bool,
        delivery-timestamp: (optional uint),
        proof-of-delivery: (string-ascii 100),
        recipient-signature: (string-ascii 100)
    }
)

(define-map requester-requests
    { requester: principal }
    { request-ids: (list 50 uint) }
)

(define-map delivery-ratings
    { request-id: uint }
    {
        drone-rating: (optional uint),
        service-rating: (optional uint),
        requester-rating: (optional uint),
        drone-feedback: (string-ascii 300),
        requester-feedback: (string-ascii 300),
        rated-at: (optional uint)
    }
)

(define-map payments
    { request-id: uint }
    {
        total-amount: uint,
        platform-fee: uint,
        operator-payment: uint,
        escrow-released: bool,
        refund-amount: uint,
        payment-timestamp: uint
    }
)

;; public functions
;;
(define-public (create-delivery-request
    (pickup-address (string-ascii 200))
    (delivery-address (string-ascii 200))
    (pickup-latitude int)
    (pickup-longitude int)
    (delivery-latitude int)
    (delivery-longitude int)
    (item-description (string-ascii 500))
    (item-weight-kg uint)
    (item-dimensions (string-ascii 100))
    (special-requirements (string-ascii 200))
    (priority uint)
    (requested-delivery-time uint)
    (max-payment uint)
    (bidding-duration uint)
)
    (let
        (
            (new-request-id (+ (var-get request-counter) u1))
            (bidding-deadline (+ block-height bidding-duration))
        )
        (asserts! (> (len pickup-address) u0) ERR-INVALID-STATUS)
        (asserts! (> (len delivery-address) u0) ERR-INVALID-STATUS)
        (asserts! (> (len item-description) u0) ERR-INVALID-STATUS)
        (asserts! (> item-weight-kg u0) ERR-INVALID-STATUS)
        (asserts! (> max-payment u0) ERR-INSUFFICIENT-PAYMENT)
        (asserts! (and (>= priority PRIORITY-STANDARD) (<= priority PRIORITY-EMERGENCY)) ERR-INVALID-STATUS)
        (asserts! (> requested-delivery-time block-height) ERR-REQUEST-EXPIRED)
        (asserts! (>= bidding-duration (var-get min-bid-duration)) ERR-INVALID-BID)
        
        (map-set delivery-requests
            { request-id: new-request-id }
            {
                requester: tx-sender,
                pickup-address: pickup-address,
                delivery-address: delivery-address,
                pickup-latitude: pickup-latitude,
                pickup-longitude: pickup-longitude,
                delivery-latitude: delivery-latitude,
                delivery-longitude: delivery-longitude,
                item-description: item-description,
                item-weight-kg: item-weight-kg,
                item-dimensions: item-dimensions,
                special-requirements: special-requirements,
                priority: priority,
                requested-delivery-time: requested-delivery-time,
                max-payment: max-payment,
                status: STATUS-BIDDING,
                created-at: block-height,
                bidding-deadline: bidding-deadline,
                assigned-drone: none,
                final-payment: none
            }
        )
        
        ;; Initialize progress tracking
        (map-set delivery-progress
            { request-id: new-request-id }
            {
                pickup-confirmed: false,
                pickup-timestamp: none,
                in-transit-timestamp: none,
                delivery-confirmed: false,
                delivery-timestamp: none,
                proof-of-delivery: "",
                recipient-signature: ""
            }
        )
        
        ;; Add to requester's request list
        (let ((current-requests (default-to (list) (get request-ids (map-get? requester-requests { requester: tx-sender })))))
            (map-set requester-requests
                { requester: tx-sender }
                { request-ids: (unwrap! (as-max-len? (append current-requests new-request-id) u50) ERR-INVALID-STATUS) }
            )
        )
        
        (var-set request-counter new-request-id)
        (ok new-request-id)
    )
)

(define-public (place-bid
    (request-id uint)
    (drone-id uint)
    (bid-amount uint)
    (estimated-pickup-time uint)
    (estimated-delivery-time uint)
    (message (string-ascii 200))
)
    (let
        (
            (request-data (unwrap! (map-get? delivery-requests { request-id: request-id }) ERR-REQUEST-NOT-FOUND))
            (new-bid-id (+ (var-get bid-counter) u1))
        )
        (asserts! (is-eq (get status request-data) STATUS-BIDDING) ERR-INVALID-STATUS)
        (asserts! (< block-height (get bidding-deadline request-data)) ERR-REQUEST-EXPIRED)
        (asserts! (<= bid-amount (get max-payment request-data)) ERR-INVALID-BID)
        (asserts! (> estimated-pickup-time block-height) ERR-INVALID-BID)
        (asserts! (> estimated-delivery-time estimated-pickup-time) ERR-INVALID-BID)
        (asserts! (<= estimated-delivery-time (get requested-delivery-time request-data)) ERR-INVALID-BID)
        
        (map-set delivery-bids
            { request-id: request-id, bid-id: new-bid-id }
            {
                drone-id: drone-id,
                operator: tx-sender,
                bid-amount: bid-amount,
                estimated-pickup-time: estimated-pickup-time,
                estimated-delivery-time: estimated-delivery-time,
                bid-timestamp: block-height,
                message: message,
                is-active: true
            }
        )
        
        ;; Add bid to request's bid list
        (let ((current-bids (default-to (list) (get bid-ids (map-get? request-bids { request-id: request-id })))))
            (map-set request-bids
                { request-id: request-id }
                { bid-ids: (unwrap! (as-max-len? (append current-bids new-bid-id) u20) ERR-INVALID-BID) }
            )
        )
        
        (var-set bid-counter new-bid-id)
        (ok new-bid-id)
    )
)

(define-public (accept-bid
    (request-id uint)
    (bid-id uint)
)
    (let
        (
            (request-data (unwrap! (map-get? delivery-requests { request-id: request-id }) ERR-REQUEST-NOT-FOUND))
            (bid-data (unwrap! (map-get? delivery-bids { request-id: request-id, bid-id: bid-id }) ERR-REQUEST-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (get requester request-data)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status request-data) STATUS-BIDDING) ERR-INVALID-STATUS)
        (asserts! (get is-active bid-data) ERR-INVALID-BID)
        
        ;; Update request status and assign drone
        (map-set delivery-requests
            { request-id: request-id }
            (merge request-data {
                status: STATUS-ASSIGNED,
                assigned-drone: (some (get drone-id bid-data)),
                final-payment: (some (get bid-amount bid-data))
            })
        )
        
        ;; Initialize payment escrow
        (let ((platform-fee (/ (* (get bid-amount bid-data) (var-get platform-fee-percentage)) u100)))
            (map-set payments
                { request-id: request-id }
                {
                    total-amount: (get bid-amount bid-data),
                    platform-fee: platform-fee,
                    operator-payment: (- (get bid-amount bid-data) platform-fee),
                    escrow-released: false,
                    refund-amount: u0,
                    payment-timestamp: block-height
                }
            )
        )
        
        (ok true)
    )
)

(define-public (confirm-pickup
    (request-id uint)
    (pickup-proof (string-ascii 100))
)
    (let
        (
            (request-data (unwrap! (map-get? delivery-requests { request-id: request-id }) ERR-REQUEST-NOT-FOUND))
            (progress-data (unwrap! (map-get? delivery-progress { request-id: request-id }) ERR-REQUEST-NOT-FOUND))
        )
        (asserts! (is-eq (get status request-data) STATUS-ASSIGNED) ERR-INVALID-STATUS)
        
        ;; Update request and progress
        (map-set delivery-requests
            { request-id: request-id }
            (merge request-data { status: STATUS-PICKED-UP })
        )
        
        (map-set delivery-progress
            { request-id: request-id }
            (merge progress-data {
                pickup-confirmed: true,
                pickup-timestamp: (some block-height),
                proof-of-delivery: pickup-proof
            })
        )
        
        (ok true)
    )
)

(define-public (update-transit-status
    (request-id uint)
)
    (let
        (
            (request-data (unwrap! (map-get? delivery-requests { request-id: request-id }) ERR-REQUEST-NOT-FOUND))
            (progress-data (unwrap! (map-get? delivery-progress { request-id: request-id }) ERR-REQUEST-NOT-FOUND))
        )
        (asserts! (is-eq (get status request-data) STATUS-PICKED-UP) ERR-INVALID-STATUS)
        
        ;; Update to in-transit status
        (map-set delivery-requests
            { request-id: request-id }
            (merge request-data { status: STATUS-IN-TRANSIT })
        )
        
        (map-set delivery-progress
            { request-id: request-id }
            (merge progress-data {
                in-transit-timestamp: (some block-height)
            })
        )
        
        (ok true)
    )
)

(define-public (confirm-delivery
    (request-id uint)
    (delivery-proof (string-ascii 100))
    (recipient-signature (string-ascii 100))
)
    (let
        (
            (request-data (unwrap! (map-get? delivery-requests { request-id: request-id }) ERR-REQUEST-NOT-FOUND))
            (progress-data (unwrap! (map-get? delivery-progress { request-id: request-id }) ERR-REQUEST-NOT-FOUND))
            (payment-data (unwrap! (map-get? payments { request-id: request-id }) ERR-REQUEST-NOT-FOUND))
        )
        (asserts! (is-eq (get status request-data) STATUS-IN-TRANSIT) ERR-INVALID-STATUS)
        (asserts! (> (len delivery-proof) u0) ERR-INVALID-STATUS)
        
        ;; Update delivery status
        (map-set delivery-requests
            { request-id: request-id }
            (merge request-data { status: STATUS-DELIVERED })
        )
        
        (map-set delivery-progress
            { request-id: request-id }
            (merge progress-data {
                delivery-confirmed: true,
                delivery-timestamp: (some block-height),
                proof-of-delivery: delivery-proof,
                recipient-signature: recipient-signature
            })
        )
        
        ;; Release escrow payment
        (map-set payments
            { request-id: request-id }
            (merge payment-data { escrow-released: true })
        )
        
        (ok true)
    )
)

(define-public (rate-delivery
    (request-id uint)
    (drone-rating uint)
    (service-rating uint)
    (feedback (string-ascii 300))
)
    (let
        (
            (request-data (unwrap! (map-get? delivery-requests { request-id: request-id }) ERR-REQUEST-NOT-FOUND))
        )
        (asserts! (or (is-eq tx-sender (get requester request-data)) (is-eq (get status request-data) STATUS-DELIVERED)) ERR-NOT-AUTHORIZED)
        (asserts! (and (>= drone-rating u1) (<= drone-rating u5)) ERR-INVALID-STATUS)
        (asserts! (and (>= service-rating u1) (<= service-rating u5)) ERR-INVALID-STATUS)
        
        (map-set delivery-ratings
            { request-id: request-id }
            {
                drone-rating: (some drone-rating),
                service-rating: (some service-rating),
                requester-rating: none,
                drone-feedback: feedback,
                requester-feedback: "",
                rated-at: (some block-height)
            }
        )
        
        (ok true)
    )
)

(define-public (cancel-request (request-id uint))
    (let
        (
            (request-data (unwrap! (map-get? delivery-requests { request-id: request-id }) ERR-REQUEST-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (get requester request-data)) ERR-NOT-AUTHORIZED)
        (asserts! (< (get status request-data) STATUS-PICKED-UP) ERR-INVALID-STATUS)
        
        (map-set delivery-requests
            { request-id: request-id }
            (merge request-data { status: STATUS-CANCELLED })
        )
        
        (ok true)
    )
)

;; read only functions
;;
(define-read-only (get-delivery-request (request-id uint))
    (map-get? delivery-requests { request-id: request-id })
)

(define-read-only (get-delivery-bid (request-id uint) (bid-id uint))
    (map-get? delivery-bids { request-id: request-id, bid-id: bid-id })
)

(define-read-only (get-request-bids (request-id uint))
    (get bid-ids (map-get? request-bids { request-id: request-id }))
)

(define-read-only (get-delivery-progress (request-id uint))
    (map-get? delivery-progress { request-id: request-id })
)

(define-read-only (get-requests-by-requester (requester principal))
    (get request-ids (map-get? requester-requests { requester: requester }))
)

(define-read-only (get-delivery-rating (request-id uint))
    (map-get? delivery-ratings { request-id: request-id })
)

(define-read-only (get-payment-info (request-id uint))
    (map-get? payments { request-id: request-id })
)

(define-read-only (get-total-requests)
    (var-get request-counter)
)

(define-read-only (get-total-bids)
    (var-get bid-counter)
)

(define-read-only (is-request-active (request-id uint))
    (match (map-get? delivery-requests { request-id: request-id })
        request-data (< (get status request-data) STATUS-DELIVERED)
        false
    )
)

;; private functions
;;
(define-private (calculate-platform-fee (amount uint))
    (/ (* amount (var-get platform-fee-percentage)) u100)
)
