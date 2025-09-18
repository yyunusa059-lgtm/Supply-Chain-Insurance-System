;; Inventory Shortage Processor Contract
;; Automated claims for supply chain delays impacting business operations

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u300))
(define-constant err-invalid-policy (err u301))
(define-constant err-policy-not-found (err u302))
(define-constant err-unauthorized-client (err u303))
(define-constant err-policy-expired (err u304))
(define-constant err-claim-already-processed (err u305))
(define-constant err-insufficient-coverage (err u306))
(define-constant err-invalid-shortage-level (err u307))
(define-constant err-claim-period-expired (err u308))
(define-constant err-insufficient-premium (err u309))

;; Policy Status Constants
(define-constant status-active u1)
(define-constant status-expired u2)
(define-constant status-suspended u3)
(define-constant status-claimed u4)

;; Claim Status Constants
(define-constant claim-pending u1)
(define-constant claim-approved u2)
(define-constant claim-rejected u3)
(define-constant claim-paid u4)

;; Data Variables
(define-data-var system-enabled bool true)
(define-data-var next-policy-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var base-premium-rate uint u10000) ;; Base rate per 1000 STX coverage
(define-data-var max-coverage-amount uint u100000000000) ;; 100,000 STX max
(define-data-var min-coverage-amount uint u1000000000) ;; 1,000 STX min
(define-data-var default-policy-duration uint u52560) ;; ~1 year in blocks
(define-data-var claim-processing-fee uint u100000) ;; 0.1 STX

;; Data Maps
(define-map insurance-policies
  { policy-id: uint }
  {
    client: principal,
    coverage-amount: uint,
    premium-paid: uint,
    policy-start: uint,
    policy-end: uint,
    status: uint,
    business-type: (string-ascii 50),
    critical-inventory-items: (list 10 (string-ascii 50)),
    shortage-threshold-percentage: uint, ;; 0-100
    max-claim-amount: uint,
    total-claims-paid: uint,
    claims-count: uint,
    created-at: uint
  }
)

(define-map inventory-levels
  { policy-id: uint, item-name: (string-ascii 50) }
  {
    current-level: uint,
    minimum-required: uint,
    maximum-capacity: uint,
    shortage-percentage: uint,
    last-updated: uint,
    updated-by: principal,
    average-daily-consumption: uint
  }
)

(define-map shortage-claims
  { claim-id: uint }
  {
    policy-id: uint,
    claimant: principal,
    shortage-items: (list 10 (string-ascii 50)),
    shortage-percentages: (list 10 uint),
    business-impact-score: uint, ;; 0-100
    estimated-revenue-loss: uint,
    claim-amount: uint,
    status: uint,
    filed-at: uint,
    processed-at: (optional uint),
    approved-amount: uint,
    rejection-reason: (optional (string-ascii 200)),
    evidence-hash: (optional (buff 32))
  }
)

(define-map business-continuity-metrics
  { policy-id: uint, period: uint }
  {
    revenue-target: uint,
    actual-revenue: uint,
    operational-efficiency: uint, ;; 0-100
    customer-satisfaction: uint, ;; 0-100
    inventory-turnover: uint,
    shortage-incidents: uint,
    last-updated: uint
  }
)

(define-map demand-forecasts
  { policy-id: uint, item-name: (string-ascii 50), forecast-period: uint }
  {
    predicted-demand: uint,
    actual-demand: (optional uint),
    accuracy-percentage: (optional uint),
    demand-volatility: uint, ;; 0-100
    seasonal-factor: uint,
    created-by: principal,
    created-at: uint
  }
)

(define-map risk-adjustments
  { policy-id: uint }
  {
    base-risk-score: uint, ;; 0-100
    industry-risk-multiplier: uint, ;; 100 = 1.0x, 150 = 1.5x
    geographic-risk-multiplier: uint,
    supplier-concentration-risk: uint,
    inventory-management-score: uint, ;; 0-100
    adjusted-premium-rate: uint,
    last-calculated: uint
  }
)

;; Policy Management Functions
(define-public (create-insurance-policy
    (coverage-amount uint)
    (business-type (string-ascii 50))
    (critical-items (list 10 (string-ascii 50)))
    (shortage-threshold uint)
  )
  (let
    (
      (policy-id (var-get next-policy-id))
      (policy-duration (var-get default-policy-duration))
      (premium-amount (calculate-premium coverage-amount business-type shortage-threshold))
    )
    (asserts! (var-get system-enabled) (err u310))
    (asserts! (and (>= coverage-amount (var-get min-coverage-amount))
                   (<= coverage-amount (var-get max-coverage-amount))) err-invalid-policy)
    (asserts! (and (>= shortage-threshold u10) (<= shortage-threshold u90)) err-invalid-shortage-level)
    
    ;; Transfer premium payment
    (try! (stx-transfer? premium-amount tx-sender contract-owner))
    
    ;; Create policy
    (map-set insurance-policies
      { policy-id: policy-id }
      {
        client: tx-sender,
        coverage-amount: coverage-amount,
        premium-paid: premium-amount,
        policy-start: stacks-block-height,
        policy-end: (+ stacks-block-height policy-duration),
        status: status-active,
        business-type: business-type,
        critical-inventory-items: critical-items,
        shortage-threshold-percentage: shortage-threshold,
        max-claim-amount: (/ (* coverage-amount u80) u100), ;; 80% of coverage
        total-claims-paid: u0,
        claims-count: u0,
        created-at: stacks-block-height
      }
    )
    
    ;; Initialize risk adjustments
    (map-set risk-adjustments
      { policy-id: policy-id }
      {
        base-risk-score: u50,
        industry-risk-multiplier: u100,
        geographic-risk-multiplier: u100,
        supplier-concentration-risk: u50,
        inventory-management-score: u75,
        adjusted-premium-rate: (var-get base-premium-rate),
        last-calculated: stacks-block-height
      }
    )
    
    (var-set next-policy-id (+ policy-id u1))
    (ok policy-id)
  )
)

(define-public (update-inventory-level
    (policy-id uint)
    (item-name (string-ascii 50))
    (current-level uint)
    (minimum-required uint)
    (maximum-capacity uint)
    (daily-consumption uint)
  )
  (let
    (
      (policy (unwrap! (map-get? insurance-policies { policy-id: policy-id }) err-policy-not-found))
      (shortage-pct (if (> minimum-required u0)
                      (if (>= current-level minimum-required)
                        u0
                        (/ (* (- minimum-required current-level) u100) minimum-required)
                      )
                      u0))
    )
    (asserts! (is-eq tx-sender (get client policy)) err-unauthorized-client)
    (asserts! (is-eq (get status policy) status-active) err-policy-expired)
    (asserts! (<= maximum-capacity u1000000000) err-invalid-policy) ;; Reasonable capacity limit
    
    (map-set inventory-levels
      { policy-id: policy-id, item-name: item-name }
      {
        current-level: current-level,
        minimum-required: minimum-required,
        maximum-capacity: maximum-capacity,
        shortage-percentage: shortage-pct,
        last-updated: stacks-block-height,
        updated-by: tx-sender,
        average-daily-consumption: daily-consumption
      }
    )
    
    ;; Check if shortage claim should be automatically triggered
    (if (>= shortage-pct (get shortage-threshold-percentage policy))
      (auto-trigger-shortage-claim policy-id item-name shortage-pct)
      (ok true)
    )
  )
)

;; Claims Processing Functions
(define-public (file-shortage-claim
    (policy-id uint)
    (shortage-items (list 10 (string-ascii 50)))
    (shortage-percentages (list 10 uint))
    (business-impact-score uint)
    (estimated-revenue-loss uint)
    (evidence-hash (optional (buff 32)))
  )
  (let
    (
      (policy (unwrap! (map-get? insurance-policies { policy-id: policy-id }) err-policy-not-found))
      (claim-id (var-get next-claim-id))
      (claim-amount (calculate-claim-amount policy-id business-impact-score estimated-revenue-loss))
    )
    (asserts! (var-get system-enabled) (err u310))
    (asserts! (is-eq tx-sender (get client policy)) err-unauthorized-client)
    (asserts! (is-eq (get status policy) status-active) err-policy-expired)
    (asserts! (<= stacks-block-height (get policy-end policy)) err-policy-expired)
    (asserts! (<= business-impact-score u100) err-invalid-shortage-level)
    (asserts! (<= claim-amount (get max-claim-amount policy)) err-insufficient-coverage)
    
    ;; Transfer claim processing fee
    (try! (stx-transfer? (var-get claim-processing-fee) tx-sender contract-owner))
    
    ;; File the claim
    (map-set shortage-claims
      { claim-id: claim-id }
      {
        policy-id: policy-id,
        claimant: tx-sender,
        shortage-items: shortage-items,
        shortage-percentages: shortage-percentages,
        business-impact-score: business-impact-score,
        estimated-revenue-loss: estimated-revenue-loss,
        claim-amount: claim-amount,
        status: claim-pending,
        filed-at: stacks-block-height,
        processed-at: none,
        approved-amount: u0,
        rejection-reason: none,
        evidence-hash: evidence-hash
      }
    )
    
    (var-set next-claim-id (+ claim-id u1))
    (ok claim-id)
  )
)

(define-public (process-claim
    (claim-id uint)
    (approved bool)
    (approved-amount uint)
    (rejection-reason (optional (string-ascii 200)))
  )
  (let
    (
      (claim (unwrap! (map-get? shortage-claims { claim-id: claim-id }) err-policy-not-found))
      (policy (unwrap! (map-get? insurance-policies { policy-id: (get policy-id claim) }) err-policy-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status claim) claim-pending) err-claim-already-processed)
    
    (if approved
      (begin
        (asserts! (<= approved-amount (get claim-amount claim)) err-insufficient-coverage)
        
        ;; Pay the claim
        (try! (stx-transfer? approved-amount contract-owner (get claimant claim)))
        
        ;; Update claim status
        (map-set shortage-claims
          { claim-id: claim-id }
          (merge claim {
            status: claim-paid,
            processed-at: (some stacks-block-height),
            approved-amount: approved-amount
          })
        )
        
        ;; Update policy statistics
        (map-set insurance-policies
          { policy-id: (get policy-id claim) }
          (merge policy {
            total-claims-paid: (+ (get total-claims-paid policy) approved-amount),
            claims-count: (+ (get claims-count policy) u1)
          })
        )
      )
      ;; Reject the claim
      (map-set shortage-claims
        { claim-id: claim-id }
        (merge claim {
          status: claim-rejected,
          processed-at: (some stacks-block-height),
          rejection-reason: rejection-reason
        })
      )
    )
    
    (ok approved)
  )
)

;; Business Continuity and Forecasting Functions
(define-public (update-business-metrics
    (policy-id uint)
    (revenue-target uint)
    (actual-revenue uint)
    (operational-efficiency uint)
    (customer-satisfaction uint)
    (inventory-turnover uint)
    (shortage-incidents uint)
  )
  (let
    (
      (policy (unwrap! (map-get? insurance-policies { policy-id: policy-id }) err-policy-not-found))
      (current-period (/ stacks-block-height u1008)) ;; Weekly periods
    )
    (asserts! (is-eq tx-sender (get client policy)) err-unauthorized-client)
    (asserts! (is-eq (get status policy) status-active) err-policy-expired)
    (asserts! (and (<= operational-efficiency u100) (<= customer-satisfaction u100)) err-invalid-policy)
    
    (map-set business-continuity-metrics
      { policy-id: policy-id, period: current-period }
      {
        revenue-target: revenue-target,
        actual-revenue: actual-revenue,
        operational-efficiency: operational-efficiency,
        customer-satisfaction: customer-satisfaction,
        inventory-turnover: inventory-turnover,
        shortage-incidents: shortage-incidents,
        last-updated: stacks-block-height
      }
    )
    
    (ok true)
  )
)

(define-public (create-demand-forecast
    (policy-id uint)
    (item-name (string-ascii 50))
    (predicted-demand uint)
    (demand-volatility uint)
    (seasonal-factor uint)
  )
  (let
    (
      (policy (unwrap! (map-get? insurance-policies { policy-id: policy-id }) err-policy-not-found))
      (forecast-period (+ (/ stacks-block-height u1008) u4)) ;; 4 weeks ahead
    )
    (asserts! (is-eq tx-sender (get client policy)) err-unauthorized-client)
    (asserts! (is-eq (get status policy) status-active) err-policy-expired)
    (asserts! (and (<= demand-volatility u100) (<= seasonal-factor u200)) err-invalid-policy)
    
    (map-set demand-forecasts
      { policy-id: policy-id, item-name: item-name, forecast-period: forecast-period }
      {
        predicted-demand: predicted-demand,
        actual-demand: none,
        accuracy-percentage: none,
        demand-volatility: demand-volatility,
        seasonal-factor: seasonal-factor,
        created-by: tx-sender,
        created-at: stacks-block-height
      }
    )
    
    (ok forecast-period)
  )
)

;; System Configuration Functions
(define-public (set-premium-rate (rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set base-premium-rate rate)
    (ok true)
  )
)

(define-public (set-coverage-limits (min-amount uint) (max-amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (< min-amount max-amount) err-invalid-policy)
    (var-set min-coverage-amount min-amount)
    (var-set max-coverage-amount max-amount)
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
(define-read-only (get-policy (policy-id uint))
  (map-get? insurance-policies { policy-id: policy-id })
)

(define-read-only (get-inventory-level (policy-id uint) (item-name (string-ascii 50)))
  (map-get? inventory-levels { policy-id: policy-id, item-name: item-name })
)

(define-read-only (get-claim (claim-id uint))
  (map-get? shortage-claims { claim-id: claim-id })
)

(define-read-only (get-business-metrics (policy-id uint) (period uint))
  (map-get? business-continuity-metrics { policy-id: policy-id, period: period })
)

(define-read-only (get-demand-forecast (policy-id uint) (item-name (string-ascii 50)) (period uint))
  (map-get? demand-forecasts { policy-id: policy-id, item-name: item-name, forecast-period: period })
)

(define-read-only (get-risk-adjustments (policy-id uint))
  (map-get? risk-adjustments { policy-id: policy-id })
)

(define-read-only (get-system-config)
  {
    enabled: (var-get system-enabled),
    next-policy-id: (var-get next-policy-id),
    next-claim-id: (var-get next-claim-id),
    base-premium-rate: (var-get base-premium-rate),
    min-coverage: (var-get min-coverage-amount),
    max-coverage: (var-get max-coverage-amount),
    policy-duration: (var-get default-policy-duration),
    processing-fee: (var-get claim-processing-fee)
  }
)

;; Private Helper Functions
(define-private (calculate-premium (coverage-amount uint) (business-type (string-ascii 50)) (threshold uint))
  (let
    (
      (base-premium (/ (* coverage-amount (var-get base-premium-rate)) u1000000))
      (threshold-multiplier (if (<= threshold u30) u150 ;; High sensitivity = higher premium
                             (if (<= threshold u50) u125
                               (if (<= threshold u70) u110
                                 u100))))
      (industry-multiplier (get-industry-risk-multiplier business-type))
    )
    (/ (* base-premium threshold-multiplier industry-multiplier) u10000)
  )
)

(define-private (get-industry-risk-multiplier (business-type (string-ascii 50)))
  ;; Simplified industry risk assessment
  (if (is-eq business-type "manufacturing")
    u120 ;; Higher risk
    (if (is-eq business-type "retail")
      u110
      (if (is-eq business-type "healthcare")
        u130 ;; Critical supply chains
        u100 ;; Default
      )
    )
  )
)

(define-private (calculate-claim-amount (policy-id uint) (impact-score uint) (revenue-loss uint))
  (let
    (
      (policy (unwrap-panic (map-get? insurance-policies { policy-id: policy-id })))
      (base-amount (/ (* (get coverage-amount policy) impact-score) u100))
      (revenue-based-amount (if (< revenue-loss (/ (get coverage-amount policy) u2)) revenue-loss (/ (get coverage-amount policy) u2))) ;; Max 50% based on revenue loss
    )
    (if (< (if (> base-amount revenue-based-amount) base-amount revenue-based-amount) (get max-claim-amount policy)) (if (> base-amount revenue-based-amount) base-amount revenue-based-amount) (get max-claim-amount policy))
  )
)

(define-private (auto-trigger-shortage-claim (policy-id uint) (item-name (string-ascii 50)) (shortage-pct uint))
  ;; Simplified auto-trigger logic - in production would be more sophisticated
  (let
    (
      (impact-score (if (< shortage-pct u90) shortage-pct u90)) ;; Cap impact at 90%
      (estimated-loss u0) ;; Would calculate based on historical data
    )
    (ok true) ;; For now, just acknowledge the trigger
  )
)

;; title: inventory-shortage-processor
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

