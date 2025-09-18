;; Logistics Tracking Oracle Contract
;; Real-time tracking of shipments and supply chain bottlenecks

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-invalid-shipment (err u101))
(define-constant err-shipment-not-found (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-unauthorized-carrier (err u104))
(define-constant err-invalid-location (err u105))
(define-constant err-shipment-already-delivered (err u106))
(define-constant err-invalid-delay-threshold (err u107))
(define-constant err-insufficient-funds (err u108))

;; Data Variables
(define-data-var next-shipment-id uint u1)
(define-data-var system-enabled bool true)
(define-data-var base-tracking-fee uint u1000000) ;; 1 STX in microSTX
(define-data-var delay-threshold-minutes uint u120) ;; 2 hours default

;; Data Maps
(define-map shipments
  { shipment-id: uint }
  {
    carrier: principal,
    origin: (string-ascii 100),
    destination: (string-ascii 100),
    expected-delivery: uint,
    actual-delivery: (optional uint),
    status: (string-ascii 20),
    current-location: (string-ascii 100),
    delay-minutes: uint,
    tracking-fee: uint,
    created-at: uint,
    last-updated: uint
  }
)

(define-map authorized-carriers
  { carrier: principal }
  {
    name: (string-ascii 50),
    is-active: bool,
    total-shipments: uint,
    on-time-percentage: uint,
    registered-at: uint
  }
)

(define-map location-updates
  { shipment-id: uint, update-id: uint }
  {
    location: (string-ascii 100),
    timestamp: uint,
    updated-by: principal,
    delay-minutes: uint,
    notes: (optional (string-ascii 200))
  }
)

(define-map shipment-update-counter
  { shipment-id: uint }
  { count: uint }
)

(define-map port-congestion
  { port-code: (string-ascii 10) }
  {
    congestion-level: uint, ;; 1-5 scale
    average-delay-hours: uint,
    last-updated: uint,
    active-vessels: uint
  }
)

(define-map carrier-performance
  { carrier: principal, month: uint }
  {
    total-shipments: uint,
    delayed-shipments: uint,
    average-delay-minutes: uint,
    performance-score: uint
  }
)

;; Authorization Functions
(define-public (register-carrier (carrier principal) (name (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set authorized-carriers
      { carrier: carrier }
      {
        name: name,
        is-active: true,
        total-shipments: u0,
        on-time-percentage: u100,
        registered-at: stacks-block-height
      }
    ))
  )
)

(define-public (deactivate-carrier (carrier principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (match (map-get? authorized-carriers { carrier: carrier })
      carrier-data (ok (map-set authorized-carriers
        { carrier: carrier }
        (merge carrier-data { is-active: false })
      ))
      err-unauthorized-carrier
    )
  )
)

;; Shipment Management Functions
(define-public (create-shipment 
    (carrier principal)
    (origin (string-ascii 100))
    (destination (string-ascii 100))
    (expected-delivery uint)
  )
  (let
    (
      (shipment-id (var-get next-shipment-id))
      (tracking-fee (var-get base-tracking-fee))
    )
    (asserts! (var-get system-enabled) (err u109))
    (asserts! (is-carrier-authorized carrier) err-unauthorized-carrier)
    (asserts! (> expected-delivery stacks-block-height) (err u110))
    
    ;; Transfer tracking fee from sender
    (try! (stx-transfer? tracking-fee tx-sender contract-owner))
    
    (map-set shipments
      { shipment-id: shipment-id }
      {
        carrier: carrier,
        origin: origin,
        destination: destination,
        expected-delivery: expected-delivery,
        actual-delivery: none,
        status: "created",
        current-location: origin,
        delay-minutes: u0,
        tracking-fee: tracking-fee,
        created-at: stacks-block-height,
        last-updated: stacks-block-height
      }
    )
    
    (map-set shipment-update-counter
      { shipment-id: shipment-id }
      { count: u0 }
    )
    
    (var-set next-shipment-id (+ shipment-id u1))
    (ok shipment-id)
  )
)

(define-public (update-shipment-location
    (shipment-id uint)
    (new-location (string-ascii 100))
    (delay-minutes uint)
    (notes (optional (string-ascii 200)))
  )
  (let
    (
      (shipment (unwrap! (map-get? shipments { shipment-id: shipment-id }) err-shipment-not-found))
      (update-count (default-to { count: u0 } (map-get? shipment-update-counter { shipment-id: shipment-id })))
      (next-update-id (+ (get count update-count) u1))
    )
    (asserts! (var-get system-enabled) (err u109))
    (asserts! (is-eq tx-sender (get carrier shipment)) err-unauthorized-carrier)
    (asserts! (not (is-eq (get status shipment) "delivered")) err-shipment-already-delivered)
    
    ;; Update shipment with new location and delay
    (map-set shipments
      { shipment-id: shipment-id }
      (merge shipment {
        current-location: new-location,
        delay-minutes: delay-minutes,
        last-updated: stacks-block-height,
        status: (if (> delay-minutes (var-get delay-threshold-minutes)) "delayed" "in-transit")
      })
    )
    
    ;; Record location update
    (map-set location-updates
      { shipment-id: shipment-id, update-id: next-update-id }
      {
        location: new-location,
        timestamp: stacks-block-height,
        updated-by: tx-sender,
        delay-minutes: delay-minutes,
        notes: notes
      }
    )
    
    ;; Update counter
    (map-set shipment-update-counter
      { shipment-id: shipment-id }
      { count: next-update-id }
    )
    
    (ok true)
  )
)

(define-public (complete-delivery (shipment-id uint))
  (let
    (
      (shipment (unwrap! (map-get? shipments { shipment-id: shipment-id }) err-shipment-not-found))
    )
    (asserts! (var-get system-enabled) (err u109))
    (asserts! (is-eq tx-sender (get carrier shipment)) err-unauthorized-carrier)
    (asserts! (not (is-eq (get status shipment) "delivered")) err-shipment-already-delivered)
    
    ;; Update shipment as delivered
    (map-set shipments
      { shipment-id: shipment-id }
      (merge shipment {
        status: "delivered",
        actual-delivery: (some stacks-block-height),
        current-location: (get destination shipment),
        last-updated: stacks-block-height
      })
    )
    
    ;; Update carrier statistics
    (update-carrier-stats (get carrier shipment) (get delay-minutes shipment))
    
    (ok true)
  )
)

;; Port and Performance Monitoring
(define-public (update-port-congestion
    (port-code (string-ascii 10))
    (congestion-level uint)
    (average-delay-hours uint)
    (active-vessels uint)
  )
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= congestion-level u5) (err u111))
    
    (map-set port-congestion
      { port-code: port-code }
      {
        congestion-level: congestion-level,
        average-delay-hours: average-delay-hours,
        last-updated: stacks-block-height,
        active-vessels: active-vessels
      }
    )
    
    (ok true)
  )
)

;; System Configuration
(define-public (set-delay-threshold (minutes uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> minutes u0) err-invalid-delay-threshold)
    (var-set delay-threshold-minutes minutes)
    (ok true)
  )
)

(define-public (set-tracking-fee (fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set base-tracking-fee fee)
    (ok true)
  )
)

(define-public (toggle-system (enabled bool))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set system-enabled enabled)
    (ok enabled)
  )
)

;; Read Functions
(define-read-only (get-shipment (shipment-id uint))
  (map-get? shipments { shipment-id: shipment-id })
)

(define-read-only (get-carrier-info (carrier principal))
  (map-get? authorized-carriers { carrier: carrier })
)

(define-read-only (get-location-update (shipment-id uint) (update-id uint))
  (map-get? location-updates { shipment-id: shipment-id, update-id: update-id })
)

(define-read-only (get-port-congestion (port-code (string-ascii 10)))
  (map-get? port-congestion { port-code: port-code })
)

(define-read-only (get-carrier-performance (carrier principal) (month uint))
  (map-get? carrier-performance { carrier: carrier, month: month })
)

(define-read-only (get-system-status)
  {
    enabled: (var-get system-enabled),
    next-shipment-id: (var-get next-shipment-id),
    tracking-fee: (var-get base-tracking-fee),
    delay-threshold: (var-get delay-threshold-minutes)
  }
)

;; Private Helper Functions
(define-private (is-carrier-authorized (carrier principal))
  (match (map-get? authorized-carriers { carrier: carrier })
    carrier-data (get is-active carrier-data)
    false
  )
)

(define-private (update-carrier-stats (carrier principal) (delay-minutes uint))
  (let
    (
      (current-month (/ stacks-block-height u144)) ;; Approximate monthly blocks
      (existing-stats (default-to 
        { total-shipments: u0, delayed-shipments: u0, average-delay-minutes: u0, performance-score: u100 }
        (map-get? carrier-performance { carrier: carrier, month: current-month })
      ))
      (new-total (+ (get total-shipments existing-stats) u1))
      (new-delayed (if (> delay-minutes (var-get delay-threshold-minutes))
        (+ (get delayed-shipments existing-stats) u1)
        (get delayed-shipments existing-stats)
      ))
      (new-avg-delay (/ (+ (* (get average-delay-minutes existing-stats) (get total-shipments existing-stats)) delay-minutes) new-total))
      (new-score (if (> new-total u0) (- u100 (/ (* new-delayed u100) new-total)) u100))
    )
    (map-set carrier-performance
      { carrier: carrier, month: current-month }
      {
        total-shipments: new-total,
        delayed-shipments: new-delayed,
        average-delay-minutes: new-avg-delay,
        performance-score: new-score
      }
    )
  )
)

;; title: logistics-tracking-oracle
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

