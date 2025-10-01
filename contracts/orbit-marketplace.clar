;; title: orbit-marketplace
;; version: 1.0.0
;; summary: Satellite imagery and data marketplace with blockchain verification
;; description: Coordinate satellite data collection requests, manage data quality verification, handle micropayments for satellite imagery, track data licensing and usage rights, and ensure data authenticity

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_SATELLITE_NOT_FOUND (err u101))
(define-constant ERR_DATA_NOT_FOUND (err u102))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u103))
(define-constant ERR_INVALID_COORDINATES (err u104))
(define-constant ERR_EXPIRED_DATA (err u105))
(define-constant ERR_ALREADY_PURCHASED (err u106))

(define-constant MIN_DATA_PRICE u10)
(define-constant PLATFORM_FEE_PERCENT u5)
(define-constant DATA_EXPIRY_BLOCKS u2880) ;; ~48 hours
(define-constant MAX_RESOLUTION u100) ;; 100cm ground sample distance

;; data vars
(define-data-var total-satellites uint u0)
(define-data-var total-data-products uint u0)
(define-data-var total-sales uint u0)
(define-data-var platform-revenue uint u0)
(define-data-var next-satellite-id uint u1)
(define-data-var next-data-id uint u1)

;; data maps
(define-map satellites
    { satellite-id: uint }
    {
        operator: principal,
        satellite-name: (string-ascii 50),
        satellite-type: (string-ascii 20),
        capabilities: (string-ascii 100),
        orbit-altitude: uint,
        is-operational: bool,
        registration-time: uint,
        total-data-products: uint,
        reputation-score: uint
    }
)

(define-map data-products
    { data-id: uint }
    {
        satellite-id: uint,
        data-type: (string-ascii 20),
        capture-time: uint,
        latitude: int,
        longitude: int,
        resolution: uint,
        file-hash: (string-ascii 64),
        price: uint,
        is-available: bool,
        quality-score: uint,
        license-type: (string-ascii 20)
    }
)

(define-map data-requests
    { request-id: uint }
    {
        requester: principal,
        target-lat: int,
        target-lng: int,
        requested-resolution: uint,
        max-price: uint,
        urgency-level: uint,
        request-time: uint,
        fulfilled: bool
    }
)

(define-map data-purchases
    { data-id: uint, buyer: principal }
    {
        purchase-time: uint,
        price-paid: uint,
        license-expires: uint,
        access-granted: bool
    }
)

(define-map operator-earnings
    { operator: principal }
    {
        total-earnings: uint,
        pending-payments: uint,
        data-products-sold: uint,
        average-rating: uint
    }
)

;; public functions

;; Register a new satellite
(define-public (register-satellite (satellite-name (string-ascii 50)) (satellite-type (string-ascii 20)) (capabilities (string-ascii 100)) (orbit-altitude uint))
    (let
        (
            (satellite-id (var-get next-satellite-id))
        )
        (asserts! (> orbit-altitude u100) ERR_UNAUTHORIZED) ;; Minimum 100km altitude
        
        ;; Register satellite
        (map-set satellites
            { satellite-id: satellite-id }
            {
                operator: tx-sender,
                satellite-name: satellite-name,
                satellite-type: satellite-type,
                capabilities: capabilities,
                orbit-altitude: orbit-altitude,
                is-operational: true,
                registration-time: stacks-block-height,
                total-data-products: u0,
                reputation-score: u100
            }
        )
        
        ;; Initialize operator earnings
        (map-set operator-earnings
            { operator: tx-sender }
            {
                total-earnings: u0,
                pending-payments: u0,
                data-products-sold: u0,
                average-rating: u100
            }
        )
        
        ;; Update global counters
        (var-set total-satellites (+ (var-get total-satellites) u1))
        (var-set next-satellite-id (+ satellite-id u1))
        
        (ok satellite-id)
    )
)

;; Upload satellite data product
(define-public (upload-data-product (satellite-id uint) (data-type (string-ascii 20)) (latitude int) (longitude int) (resolution uint) (file-hash (string-ascii 64)) (price uint) (license-type (string-ascii 20)))
    (let
        (
            (satellite (unwrap! (map-get? satellites { satellite-id: satellite-id }) ERR_SATELLITE_NOT_FOUND))
            (data-id (var-get next-data-id))
            (quality-score (calculate-data-quality resolution latitude longitude))
        )
        (asserts! (is-eq (get operator satellite) tx-sender) ERR_UNAUTHORIZED)
        (asserts! (get is-operational satellite) ERR_UNAUTHORIZED)
        (asserts! (>= price MIN_DATA_PRICE) ERR_INSUFFICIENT_PAYMENT)
        (asserts! (and (>= latitude -900000) (<= latitude 900000)) ERR_INVALID_COORDINATES)
        (asserts! (and (>= longitude -1800000) (<= longitude 1800000)) ERR_INVALID_COORDINATES)
        
        ;; Create data product
        (map-set data-products
            { data-id: data-id }
            {
                satellite-id: satellite-id,
                data-type: data-type,
                capture-time: stacks-block-height,
                latitude: latitude,
                longitude: longitude,
                resolution: resolution,
                file-hash: file-hash,
                price: price,
                is-available: true,
                quality-score: quality-score,
                license-type: license-type
            }
        )
        
        ;; Update satellite statistics
        (map-set satellites
            { satellite-id: satellite-id }
            (merge satellite {
                total-data-products: (+ (get total-data-products satellite) u1)
            })
        )
        
        ;; Update global counters
        (var-set total-data-products (+ (var-get total-data-products) u1))
        (var-set next-data-id (+ data-id u1))
        
        (ok data-id)
    )
)

;; Purchase data product
(define-public (purchase-data (data-id uint))
    (let
        (
            (data-product (unwrap! (map-get? data-products { data-id: data-id }) ERR_DATA_NOT_FOUND))
            (satellite (unwrap! (map-get? satellites { satellite-id: (get satellite-id data-product) }) ERR_SATELLITE_NOT_FOUND))
            (operator (get operator satellite))
            (price (get price data-product))
            (platform-fee (/ (* price PLATFORM_FEE_PERCENT) u100))
            (operator-payment (- price platform-fee))
            (operator-earnings-data (default-to {
                total-earnings: u0,
                pending-payments: u0,
                data-products-sold: u0,
                average-rating: u100
            } (map-get? operator-earnings { operator: operator })))
        )
        (asserts! (get is-available data-product) ERR_DATA_NOT_FOUND)
        (asserts! (< (- stacks-block-height (get capture-time data-product)) DATA_EXPIRY_BLOCKS) ERR_EXPIRED_DATA)
        (asserts! (is-none (map-get? data-purchases { data-id: data-id, buyer: tx-sender })) ERR_ALREADY_PURCHASED)
        
        ;; Record purchase
        (map-set data-purchases
            { data-id: data-id, buyer: tx-sender }
            {
                purchase-time: stacks-block-height,
                price-paid: price,
                license-expires: (+ stacks-block-height DATA_EXPIRY_BLOCKS),
                access-granted: true
            }
        )
        
        ;; Update operator earnings
        (map-set operator-earnings
            { operator: operator }
            (merge operator-earnings-data {
                total-earnings: (+ (get total-earnings operator-earnings-data) operator-payment),
                pending-payments: (+ (get pending-payments operator-earnings-data) operator-payment),
                data-products-sold: (+ (get data-products-sold operator-earnings-data) u1)
            })
        )
        
        ;; Update platform revenue
        (var-set platform-revenue (+ (var-get platform-revenue) platform-fee))
        (var-set total-sales (+ (var-get total-sales) u1))
        
        (ok true)
    )
)

;; Create data request
(define-public (create-data-request (target-lat int) (target-lng int) (requested-resolution uint) (max-price uint) (urgency-level uint))
    (let
        (
            (request-id (var-get total-sales)) ;; Use sales counter as request ID
        )
        (asserts! (and (>= target-lat -900000) (<= target-lat 900000)) ERR_INVALID_COORDINATES)
        (asserts! (and (>= target-lng -1800000) (<= target-lng 1800000)) ERR_INVALID_COORDINATES)
        (asserts! (> max-price MIN_DATA_PRICE) ERR_INSUFFICIENT_PAYMENT)
        
        ;; Create request
        (map-set data-requests
            { request-id: request-id }
            {
                requester: tx-sender,
                target-lat: target-lat,
                target-lng: target-lng,
                requested-resolution: requested-resolution,
                max-price: max-price,
                urgency-level: urgency-level,
                request-time: stacks-block-height,
                fulfilled: false
            }
        )
        
        (ok request-id)
    )
)

;; Claim operator earnings
(define-public (claim-earnings)
    (let
        (
            (earnings-data (unwrap! (map-get? operator-earnings { operator: tx-sender }) ERR_UNAUTHORIZED))
            (pending (get pending-payments earnings-data))
        )
        (asserts! (> pending u0) ERR_INSUFFICIENT_PAYMENT)
        
        ;; Reset pending payments
        (map-set operator-earnings
            { operator: tx-sender }
            (merge earnings-data { pending-payments: u0 })
        )
        
        (ok pending)
    )
)

;; Update satellite operational status
(define-public (update-satellite-status (satellite-id uint) (is-operational bool))
    (let
        (
            (satellite (unwrap! (map-get? satellites { satellite-id: satellite-id }) ERR_SATELLITE_NOT_FOUND))
        )
        (asserts! (is-eq (get operator satellite) tx-sender) ERR_UNAUTHORIZED)
        
        (map-set satellites
            { satellite-id: satellite-id }
            (merge satellite { is-operational: is-operational })
        )
        
        (ok true)
    )
)

;; read only functions

;; Get satellite information
(define-read-only (get-satellite (satellite-id uint))
    (map-get? satellites { satellite-id: satellite-id })
)

;; Get data product information
(define-read-only (get-data-product (data-id uint))
    (map-get? data-products { data-id: data-id })
)

;; Get purchase information
(define-read-only (get-purchase-info (data-id uint) (buyer principal))
    (map-get? data-purchases { data-id: data-id, buyer: buyer })
)

;; Get operator earnings
(define-read-only (get-operator-earnings (operator principal))
    (map-get? operator-earnings { operator: operator })
)

;; Get platform statistics
(define-read-only (get-platform-stats)
    {
        total-satellites: (var-get total-satellites),
        total-data-products: (var-get total-data-products),
        total-sales: (var-get total-sales),
        platform-revenue: (var-get platform-revenue)
    }
)

;; Check if data is available
(define-read-only (is-data-available (data-id uint))
    (match (map-get? data-products { data-id: data-id })
        data-product (and (get is-available data-product) 
                         (< (- stacks-block-height (get capture-time data-product)) DATA_EXPIRY_BLOCKS))
        false
    )
)

;; Get data request
(define-read-only (get-data-request (request-id uint))
    (map-get? data-requests { request-id: request-id })
)

;; private functions

;; Calculate data quality based on resolution and location accuracy
(define-private (calculate-data-quality (resolution uint) (lat int) (lng int))
    (let
        (
            (resolution-score (if (<= resolution u10) u100 (- u100 (/ resolution u2))))
            (location-valid (and (and (>= lat -900000) (<= lat 900000))
                               (and (>= lng -1800000) (<= lng 1800000))))
            (location-score (if location-valid u100 u50))
        )
        (/ (+ resolution-score location-score) u2)
    )
)
