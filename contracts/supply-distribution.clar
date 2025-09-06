
;; title: Medical Supply Emergency Distribution
;; version: 1.0.0
;; summary: Healthcare supply chain system with emergency stockpile management and critical shortage alerting
;; description: Manages medical supply inventory, emergency distribution, and provides real-time shortage alerts during health crises

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_SUPPLY_NOT_FOUND (err u101))
(define-constant ERR_INSUFFICIENT_STOCK (err u102))
(define-constant ERR_INVALID_QUANTITY (err u103))
(define-constant ERR_FACILITY_NOT_REGISTERED (err u104))
(define-constant ERR_EMERGENCY_ACTIVE (err u105))
(define-constant CRITICAL_THRESHOLD u10)
(define-constant EMERGENCY_THRESHOLD u5)

;; data vars
(define-data-var emergency-declared bool false)
(define-data-var next-supply-id uint u1)
(define-data-var next-facility-id uint u1)
(define-data-var total-facilities uint u0)

;; data maps
(define-map medical-supplies
    { supply-id: uint }
    {
        name: (string-ascii 50),
        current-stock: uint,
        min-threshold: uint,
        unit: (string-ascii 20),
        expiry-date: uint,
        supplier: principal
    }
)

(define-map healthcare-facilities
    { facility-id: uint }
    {
        name: (string-ascii 100),
        location: (string-ascii 100),
        capacity: uint,
        contact: principal,
        is-emergency-facility: bool
    }
)

(define-map supply-allocations
    { facility-id: uint, supply-id: uint }
    { allocated-quantity: uint, allocation-date: uint }
)

(define-map facility-requests
    { facility-id: uint, supply-id: uint }
    { requested-quantity: uint, request-date: uint, status: (string-ascii 20) }
)

;; public functions

;; Register a new healthcare facility
(define-public (register-facility (name (string-ascii 100)) (location (string-ascii 100)) (capacity uint) (is-emergency bool))
    (let ((facility-id (var-get next-facility-id)))
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (> capacity u0) ERR_INVALID_QUANTITY)
        (map-set healthcare-facilities 
            { facility-id: facility-id }
            {
                name: name,
                location: location,
                capacity: capacity,
                contact: tx-sender,
                is-emergency-facility: is-emergency
            }
        )
        (var-set next-facility-id (+ facility-id u1))
        (var-set total-facilities (+ (var-get total-facilities) u1))
        (ok facility-id)
    )
)

;; Add medical supply to inventory
(define-public (add-supply (name (string-ascii 50)) (initial-stock uint) (min-threshold uint) (unit (string-ascii 20)) (expiry-date uint))
    (let ((supply-id (var-get next-supply-id)))
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (> initial-stock u0) ERR_INVALID_QUANTITY)
        (asserts! (> min-threshold u0) ERR_INVALID_QUANTITY)
        (map-set medical-supplies
            { supply-id: supply-id }
            {
                name: name,
                current-stock: initial-stock,
                min-threshold: min-threshold,
                unit: unit,
                expiry-date: expiry-date,
                supplier: tx-sender
            }
        )
        (var-set next-supply-id (+ supply-id u1))
        (ok supply-id)
    )
)

;; Update supply stock levels
(define-public (update-stock (supply-id uint) (new-stock uint))
    (let ((supply (unwrap! (map-get? medical-supplies { supply-id: supply-id }) ERR_SUPPLY_NOT_FOUND)))
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (map-set medical-supplies
            { supply-id: supply-id }
            (merge supply { current-stock: new-stock })
        )
        ;; Check if emergency declaration needed
        (if (< new-stock EMERGENCY_THRESHOLD)
            (var-set emergency-declared true)
            true
        )
        (ok true)
    )
)

;; Request supplies for a facility
(define-public (request-supplies (facility-id uint) (supply-id uint) (quantity uint))
    (let (
        (facility (unwrap! (map-get? healthcare-facilities { facility-id: facility-id }) ERR_FACILITY_NOT_REGISTERED))
        (supply (unwrap! (map-get? medical-supplies { supply-id: supply-id }) ERR_SUPPLY_NOT_FOUND))
    )
        (asserts! (> quantity u0) ERR_INVALID_QUANTITY)
        (map-set facility-requests
            { facility-id: facility-id, supply-id: supply-id }
            {
                requested-quantity: quantity,
                request-date: stacks-block-height,
                status: "pending"
            }
        )
        (ok true)
    )
)

;; Distribute supplies to a facility
(define-public (distribute-supplies (facility-id uint) (supply-id uint) (quantity uint))
    (let (
        (facility (unwrap! (map-get? healthcare-facilities { facility-id: facility-id }) ERR_FACILITY_NOT_REGISTERED))
        (supply (unwrap! (map-get? medical-supplies { supply-id: supply-id }) ERR_SUPPLY_NOT_FOUND))
        (current-stock (get current-stock supply))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (> quantity u0) ERR_INVALID_QUANTITY)
        (asserts! (>= current-stock quantity) ERR_INSUFFICIENT_STOCK)
        
        ;; Update supply stock
        (map-set medical-supplies
            { supply-id: supply-id }
            (merge supply { current-stock: (- current-stock quantity) })
        )
        
        ;; Record allocation
        (map-set supply-allocations
            { facility-id: facility-id, supply-id: supply-id }
            {
                allocated-quantity: quantity,
                allocation-date: stacks-block-height
            }
        )
        
        ;; Update request status if exists
        (match (map-get? facility-requests { facility-id: facility-id, supply-id: supply-id })
            request (map-set facility-requests
                { facility-id: facility-id, supply-id: supply-id }
                (merge request { status: "fulfilled" })
            )
            true
        )
        
        (ok true)
    )
)

;; Declare emergency status
(define-public (declare-emergency)
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (var-set emergency-declared true)
        (ok true)
    )
)

;; Clear emergency status
(define-public (clear-emergency)
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (var-set emergency-declared false)
        (ok true)
    )
)

;; read only functions

;; Get supply information
(define-read-only (get-supply (supply-id uint))
    (map-get? medical-supplies { supply-id: supply-id })
)

;; Get facility information
(define-read-only (get-facility (facility-id uint))
    (map-get? healthcare-facilities { facility-id: facility-id })
)

;; Check if supply is critically low
(define-read-only (is-supply-critical (supply-id uint))
    (match (map-get? medical-supplies { supply-id: supply-id })
        supply (< (get current-stock supply) CRITICAL_THRESHOLD)
        false
    )
)

;; Check if supply is at emergency level
(define-read-only (is-supply-emergency (supply-id uint))
    (match (map-get? medical-supplies { supply-id: supply-id })
        supply (< (get current-stock supply) EMERGENCY_THRESHOLD)
        false
    )
)

;; Get allocation for facility and supply
(define-read-only (get-allocation (facility-id uint) (supply-id uint))
    (map-get? supply-allocations { facility-id: facility-id, supply-id: supply-id })
)

;; Get request status
(define-read-only (get-request (facility-id uint) (supply-id uint))
    (map-get? facility-requests { facility-id: facility-id, supply-id: supply-id })
)

;; Check emergency status
(define-read-only (is-emergency-declared)
    (var-get emergency-declared)
)

;; Get total number of facilities
(define-read-only (get-total-facilities)
    (var-get total-facilities)
)

;; Get current supply ID counter
(define-read-only (get-next-supply-id)
    (var-get next-supply-id)
)

;; Get current facility ID counter
(define-read-only (get-next-facility-id)
    (var-get next-facility-id)
)
