;; AgroFlow - Agro-Logistics Token System
;; A smart contract system for coordinating rural delivery fleets through tokenized logistics management

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-insufficient-capacity (err u104))
(define-constant err-already-exists (err u105))
(define-constant err-invalid-rating (err u106))
(define-constant err-delivery-not-completed (err u107))
(define-constant err-driver-not-available (err u108))
(define-constant err-invalid-amount (err u109))

;; Token constants
(define-constant base-delivery-reward u100)
(define-constant capacity-multiplier u10)
(define-constant rating-bonus u20)
(define-constant min-rating u1)
(define-constant max-rating u5)

;; Data Variables
(define-data-var next-driver-id uint u1)
(define-data-var next-delivery-id uint u1)
(define-data-var total-drivers uint u0)
(define-data-var total-deliveries uint u0)
(define-data-var total-tokens-distributed uint u0)

;; Driver Status Enum
(define-constant driver-status-inactive u0)
(define-constant driver-status-available u1)
(define-constant driver-status-busy u2)
(define-constant driver-status-suspended u3)

;; Delivery Status Enum
(define-constant delivery-status-pending u0)
(define-constant delivery-status-assigned u1)
(define-constant delivery-status-in-transit u2)
(define-constant delivery-status-delivered u3)
(define-constant delivery-status-cancelled u4)

;; Driver Data Structure
(define-map drivers
    { driver-id: uint }
    {
        owner: principal,
        name: (string-ascii 64),
        vehicle-capacity: uint,
        service-area: (string-ascii 128),
        status: uint,
        total-deliveries: uint,
        successful-deliveries: uint,
        total-rating: uint,
        rating-count: uint,
        tokens-earned: uint,
        created-at: uint
    }
)

;; Driver Principal to ID mapping
(define-map driver-principals principal uint)

;; Delivery Request Data Structure
(define-map delivery-requests
    { delivery-id: uint }
    {
        customer: principal,
        pickup-location: (string-ascii 128),
        delivery-location: (string-ascii 128),
        item-description: (string-ascii 256),
        weight: uint,
        requested-capacity: uint,
        reward-amount: uint,
        status: uint,
        assigned-driver: (optional uint),
        created-at: uint,
        completed-at: (optional uint)
    }
)

;; Delivery Assignment Tracking
(define-map delivery-assignments
    { delivery-id: uint }
    {
        driver-id: uint,
        assigned-at: uint,
        pickup-time: (optional uint),
        delivery-time: (optional uint)
    }
)

;; Driver Ratings
(define-map driver-delivery-ratings
    { delivery-id: uint, rater: principal }
    {
        rating: uint,
        comment: (string-ascii 256),
        rated-at: uint
    }
)

;; Driver token balances
(define-map driver-token-balances principal uint)

;; Public Functions

;; Register a new driver
(define-public (register-driver (name (string-ascii 64)) (vehicle-capacity uint) (service-area (string-ascii 128)))
    (let
        (
            (driver-id (var-get next-driver-id))
            (caller tx-sender)
        )
        (asserts! (is-none (map-get? driver-principals caller)) err-already-exists)
        (asserts! (> vehicle-capacity u0) err-invalid-amount)
        
        ;; Create driver record
        (map-set drivers
            { driver-id: driver-id }
            {
                owner: caller,
                name: name,
                vehicle-capacity: vehicle-capacity,
                service-area: service-area,
                status: driver-status-available,
                total-deliveries: u0,
                successful-deliveries: u0,
                total-rating: u0,
                rating-count: u0,
                tokens-earned: u0,
                created-at: stacks-block-height
            }
        )
        
        ;; Map principal to driver ID
        (map-set driver-principals caller driver-id)
        
        ;; Initialize token balance
        (map-set driver-token-balances caller u0)
        
        ;; Update counters
        (var-set next-driver-id (+ driver-id u1))
        (var-set total-drivers (+ (var-get total-drivers) u1))
        
        (ok driver-id)
    )
)

;; Update driver status
(define-public (update-driver-status (new-status uint))
    (let
        (
            (caller tx-sender)
            (driver-id-result (map-get? driver-principals caller))
        )
        (asserts! (is-some driver-id-result) err-not-found)
        (let
            (
                (driver-id (unwrap! driver-id-result err-not-found))
                (driver-data (unwrap! (map-get? drivers { driver-id: driver-id }) err-not-found))
            )
            (asserts! (<= new-status driver-status-suspended) err-invalid-status)
            
            (map-set drivers
                { driver-id: driver-id }
                (merge driver-data { status: new-status })
            )
            (ok true)
        )
    )
)

;; Create a delivery request
(define-public (create-delivery-request 
    (pickup-location (string-ascii 128))
    (delivery-location (string-ascii 128))
    (item-description (string-ascii 256))
    (weight uint)
    (requested-capacity uint)
    (reward-amount uint)
)
    (let
        (
            (delivery-id (var-get next-delivery-id))
            (caller tx-sender)
        )
        (asserts! (> requested-capacity u0) err-invalid-amount)
        (asserts! (> reward-amount u0) err-invalid-amount)
        
        (map-set delivery-requests
            { delivery-id: delivery-id }
            {
                customer: caller,
                pickup-location: pickup-location,
                delivery-location: delivery-location,
                item-description: item-description,
                weight: weight,
                requested-capacity: requested-capacity,
                reward-amount: reward-amount,
                status: delivery-status-pending,
                assigned-driver: none,
                created-at: stacks-block-height,
                completed-at: none
            }
        )
        
        (var-set next-delivery-id (+ delivery-id u1))
        (var-set total-deliveries (+ (var-get total-deliveries) u1))
        
        (ok delivery-id)
    )
)

;; Assign delivery to driver (driver accepts delivery)
(define-public (accept-delivery (delivery-id uint))
    (let
        (
            (caller tx-sender)
            (driver-id-result (map-get? driver-principals caller))
        )
        (asserts! (is-some driver-id-result) err-unauthorized)
        (let
            (
                (driver-id (unwrap! driver-id-result err-unauthorized))
                (driver-data (unwrap! (map-get? drivers { driver-id: driver-id }) err-not-found))
                (delivery-data (unwrap! (map-get? delivery-requests { delivery-id: delivery-id }) err-not-found))
            )
            ;; Check driver is available and has sufficient capacity
            (asserts! (is-eq (get status driver-data) driver-status-available) err-driver-not-available)
            (asserts! (is-eq (get status delivery-data) delivery-status-pending) err-invalid-status)
            (asserts! (>= (get vehicle-capacity driver-data) (get requested-capacity delivery-data)) err-insufficient-capacity)
            
            ;; Update delivery status and assign driver
            (map-set delivery-requests
                { delivery-id: delivery-id }
                (merge delivery-data { 
                    status: delivery-status-assigned,
                    assigned-driver: (some driver-id)
                })
            )
            
            ;; Create delivery assignment record
            (map-set delivery-assignments
                { delivery-id: delivery-id }
                {
                    driver-id: driver-id,
                    assigned-at: stacks-block-height,
                    pickup-time: none,
                    delivery-time: none
                }
            )
            
            ;; Update driver status to busy
            (map-set drivers
                { driver-id: driver-id }
                (merge driver-data { status: driver-status-busy })
            )
            
            (ok true)
        )
    )
)

;; Update delivery status (pickup, in-transit, delivered)
(define-public (update-delivery-status (delivery-id uint) (new-status uint))
    (let
        (
            (caller tx-sender)
            (driver-id-result (map-get? driver-principals caller))
        )
        (asserts! (is-some driver-id-result) err-unauthorized)
        (let
            (
                (driver-id (unwrap! driver-id-result err-unauthorized))
                (delivery-data (unwrap! (map-get? delivery-requests { delivery-id: delivery-id }) err-not-found))
                (assignment-data (unwrap! (map-get? delivery-assignments { delivery-id: delivery-id }) err-not-found))
            )
            ;; Verify driver is assigned to this delivery
            (asserts! (is-eq (get driver-id assignment-data) driver-id) err-unauthorized)
            (asserts! (<= new-status delivery-status-cancelled) err-invalid-status)
            
            ;; Update delivery status
            (map-set delivery-requests
                { delivery-id: delivery-id }
                (merge delivery-data { 
                    status: new-status,
                    completed-at: (if (is-eq new-status delivery-status-delivered) 
                                    (some stacks-block-height) 
                                    (get completed-at delivery-data))
                })
            )
            
            ;; Update assignment timestamps
            (if (is-eq new-status delivery-status-in-transit)
                (map-set delivery-assignments
                    { delivery-id: delivery-id }
                    (merge assignment-data { pickup-time: (some stacks-block-height) })
                )
                (if (is-eq new-status delivery-status-delivered)
                    (map-set delivery-assignments
                        { delivery-id: delivery-id }
                        (merge assignment-data { delivery-time: (some stacks-block-height) })
                    )
                    true
                )
            )
            
            ;; If delivery completed, update driver status and distribute tokens
            (if (is-eq new-status delivery-status-delivered)
                (begin
                    (try! (complete-delivery-internal driver-id delivery-id))
                    (ok true)
                )
                (ok true)
            )
        )
    )
)

;; Rate a driver after delivery completion
(define-public (rate-driver (delivery-id uint) (rating uint) (comment (string-ascii 256)))
    (let
        (
            (caller tx-sender)
            (delivery-data (unwrap! (map-get? delivery-requests { delivery-id: delivery-id }) err-not-found))
            (assignment-data (unwrap! (map-get? delivery-assignments { delivery-id: delivery-id }) err-not-found))
        )
        (asserts! (is-eq (get customer delivery-data) caller) err-unauthorized)
        (asserts! (is-eq (get status delivery-data) delivery-status-delivered) err-delivery-not-completed)
        (asserts! (and (>= rating min-rating) (<= rating max-rating)) err-invalid-rating)
        
        (let
            (
                (driver-id (get driver-id assignment-data))
                (existing-rating (map-get? driver-delivery-ratings { delivery-id: delivery-id, rater: caller }))
            )
            (asserts! (is-none existing-rating) err-already-exists)
            
            ;; Record the rating
            (map-set driver-delivery-ratings
                { delivery-id: delivery-id, rater: caller }
                {
                    rating: rating,
                    comment: comment,
                    rated-at: stacks-block-height
                }
            )
            
            ;; Update driver rating stats
            (try! (update-driver-rating-internal driver-id rating))
            (ok true)
        )
    )
)

;; Private Functions

;; Complete delivery and distribute rewards
(define-private (complete-delivery-internal (driver-id uint) (delivery-id uint))
    (let
        (
            (driver-data (unwrap! (map-get? drivers { driver-id: driver-id }) err-not-found))
            (delivery-data (unwrap! (map-get? delivery-requests { delivery-id: delivery-id }) err-not-found))
            (driver-principal (get owner driver-data))
            (base-reward (get reward-amount delivery-data))
            (capacity-bonus (* (get requested-capacity delivery-data) capacity-multiplier))
            (current-rating (if (> (get rating-count driver-data) u0) 
                              (/ (get total-rating driver-data) (get rating-count driver-data))
                              u0))
            (rating-reward (if (> current-rating u3) rating-bonus u0))
            (total-reward (+ base-reward capacity-bonus rating-reward))
            (current-balance (default-to u0 (map-get? driver-token-balances driver-principal)))
        )
        ;; Update driver statistics
        (map-set drivers
            { driver-id: driver-id }
            (merge driver-data {
                status: driver-status-available,
                total-deliveries: (+ (get total-deliveries driver-data) u1),
                successful-deliveries: (+ (get successful-deliveries driver-data) u1),
                tokens-earned: (+ (get tokens-earned driver-data) total-reward)
            })
        )
        
        ;; Update driver token balance
        (map-set driver-token-balances driver-principal (+ current-balance total-reward))
        
        ;; Update global stats
        (var-set total-tokens-distributed (+ (var-get total-tokens-distributed) total-reward))
        
        (ok total-reward)
    )
)

;; Update driver rating statistics
(define-private (update-driver-rating-internal (driver-id uint) (new-rating uint))
    (let
        (
            (driver-data (unwrap! (map-get? drivers { driver-id: driver-id }) err-not-found))
            (new-total-rating (+ (get total-rating driver-data) new-rating))
            (new-rating-count (+ (get rating-count driver-data) u1))
        )
        (map-set drivers
            { driver-id: driver-id }
            (merge driver-data {
                total-rating: new-total-rating,
                rating-count: new-rating-count
            })
        )
        (ok true)
    )
)

;; Read-Only Functions

;; Get driver information by principal
(define-read-only (get-driver-by-principal (driver-principal principal))
    (let
        (
            (driver-id-result (map-get? driver-principals driver-principal))
        )
        (if (is-some driver-id-result)
            (map-get? drivers { driver-id: (unwrap-panic driver-id-result) })
            none
        )
    )
)

;; Get driver information by ID
(define-read-only (get-driver (driver-id uint))
    (map-get? drivers { driver-id: driver-id })
)

;; Get delivery request information
(define-read-only (get-delivery-request (delivery-id uint))
    (map-get? delivery-requests { delivery-id: delivery-id })
)

;; Get delivery assignment information
(define-read-only (get-delivery-assignment (delivery-id uint))
    (map-get? delivery-assignments { delivery-id: delivery-id })
)

;; Get driver rating for specific delivery
(define-read-only (get-delivery-rating (delivery-id uint) (rater principal))
    (map-get? driver-delivery-ratings { delivery-id: delivery-id, rater: rater })
)

;; Get driver token balance
(define-read-only (get-driver-token-balance (driver-principal principal))
    (default-to u0 (map-get? driver-token-balances driver-principal))
)

;; Get driver average rating
(define-read-only (get-driver-average-rating (driver-id uint))
    (let
        (
            (driver-data (map-get? drivers { driver-id: driver-id }))
        )
        (if (is-some driver-data)
            (let
                (
                    (data (unwrap-panic driver-data))
                    (total-rating (get total-rating data))
                    (rating-count (get rating-count data))
                )
                (if (> rating-count u0)
                    (some (/ total-rating rating-count))
                    none
                )
            )
            none
        )
    )
)

;; Get contract statistics
(define-read-only (get-contract-stats)
    {
        total-drivers: (var-get total-drivers),
        total-deliveries: (var-get total-deliveries),
        total-tokens-distributed: (var-get total-tokens-distributed),
        next-driver-id: (var-get next-driver-id),
        next-delivery-id: (var-get next-delivery-id)
    }
)

