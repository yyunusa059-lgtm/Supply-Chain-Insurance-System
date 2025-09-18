;; Geopolitical Risk Monitor Contract
;; Political instability and trade disruption risk assessment system

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-invalid-country (err u201))
(define-constant err-country-not-found (err u202))
(define-constant err-invalid-risk-level (err u203))
(define-constant err-unauthorized-oracle (err u204))
(define-constant err-invalid-timestamp (err u205))
(define-constant err-assessment-exists (err u206))
(define-constant err-insufficient-data (err u207))
(define-constant err-invalid-threshold (err u208))

;; Risk Level Constants
(define-constant risk-very-low u1)
(define-constant risk-low u2)
(define-constant risk-medium u3)
(define-constant risk-high u4)
(define-constant risk-critical u5)

;; Data Variables
(define-data-var system-enabled bool true)
(define-data-var min-assessment-interval uint u144) ;; Minimum blocks between assessments (~1 day)
(define-data-var risk-threshold-critical uint u80) ;; Above 80 = critical
(define-data-var risk-threshold-high uint u60) ;; Above 60 = high
(define-data-var assessment-fee uint u500000) ;; 0.5 STX in microSTX

;; Data Maps
(define-map countries
  { country-code: (string-ascii 3) }
  {
    name: (string-ascii 50),
    is-monitored: bool,
    current-risk-score: uint,
    risk-level: uint,
    last-assessment: uint,
    total-assessments: uint,
    added-at: uint
  }
)

(define-map authorized-oracles
  { oracle: principal }
  {
    name: (string-ascii 50),
    is-active: bool,
    specialization: (string-ascii 30),
    total-assessments: uint,
    accuracy-score: uint,
    registered-at: uint
  }
)

(define-map risk-assessments
  { country-code: (string-ascii 3), assessment-id: uint }
  {
    oracle: principal,
    political-stability: uint, ;; 0-100
    economic-stability: uint,  ;; 0-100
    trade-freedom: uint,       ;; 0-100
    regulatory-quality: uint,  ;; 0-100
    corruption-level: uint,    ;; 0-100 (higher = more corrupt)
    conflict-risk: uint,       ;; 0-100
    sanctions-risk: uint,      ;; 0-100
    overall-score: uint,       ;; Calculated composite score
    confidence-level: uint,    ;; Oracle's confidence 0-100
    assessment-date: uint,
    notes: (optional (string-ascii 200))
  }
)

(define-map country-assessment-counter
  { country-code: (string-ascii 3) }
  { count: uint }
)

(define-map trade-sanctions
  { country-code: (string-ascii 3), sanction-id: uint }
  {
    sanctioning-country: (string-ascii 3),
    sanction-type: (string-ascii 30),
    severity-level: uint, ;; 1-5
    start-date: uint,
    end-date: (optional uint),
    is-active: bool,
    impact-score: uint,
    description: (string-ascii 200)
  }
)

(define-map country-sanction-counter
  { country-code: (string-ascii 3) }
  { count: uint }
)

(define-map border-closures
  { border-id: uint }
  {
    country-a: (string-ascii 3),
    country-b: (string-ascii 3),
    closure-type: (string-ascii 20), ;; "full", "partial", "cargo-only"
    start-date: uint,
    expected-end-date: (optional uint),
    is-active: bool,
    reason: (string-ascii 100),
    impact-level: uint
  }
)

(define-data-var next-border-closure-id uint u1)

(define-map currency-volatility
  { country-code: (string-ascii 3), period: uint }
  {
    volatility-index: uint, ;; 0-100
    exchange-rate-change: int, ;; Percentage change (can be negative)
    inflation-rate: uint,
    last-updated: uint,
    source-oracle: principal
  }
)

;; Oracle Management Functions
(define-public (register-oracle 
    (oracle principal) 
    (name (string-ascii 50)) 
    (specialization (string-ascii 30))
  )
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set authorized-oracles
      { oracle: oracle }
      {
        name: name,
        is-active: true,
        specialization: specialization,
        total-assessments: u0,
        accuracy-score: u100,
        registered-at: stacks-block-height
      }
    ))
  )
)

(define-public (deactivate-oracle (oracle principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (match (map-get? authorized-oracles { oracle: oracle })
      oracle-data (ok (map-set authorized-oracles
        { oracle: oracle }
        (merge oracle-data { is-active: false })
      ))
      err-unauthorized-oracle
    )
  )
)

;; Country Management Functions
(define-public (add-country (country-code (string-ascii 3)) (name (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-none (map-get? countries { country-code: country-code })) err-assessment-exists)
    
    (map-set countries
      { country-code: country-code }
      {
        name: name,
        is-monitored: true,
        current-risk-score: u50, ;; Default medium risk
        risk-level: risk-medium,
        last-assessment: u0,
        total-assessments: u0,
        added-at: stacks-block-height
      }
    )
    
    (map-set country-assessment-counter
      { country-code: country-code }
      { count: u0 }
    )
    
    (map-set country-sanction-counter
      { country-code: country-code }
      { count: u0 }
    )
    
    (ok true)
  )
)

;; Risk Assessment Functions
(define-public (submit-risk-assessment
    (country-code (string-ascii 3))
    (political-stability uint)
    (economic-stability uint)
    (trade-freedom uint)
    (regulatory-quality uint)
    (corruption-level uint)
    (conflict-risk uint)
    (sanctions-risk uint)
    (confidence-level uint)
    (notes (optional (string-ascii 200)))
  )
  (let
    (
      (country (unwrap! (map-get? countries { country-code: country-code }) err-country-not-found))
      (assessment-count (default-to { count: u0 } (map-get? country-assessment-counter { country-code: country-code })))
      (next-assessment-id (+ (get count assessment-count) u1))
      (overall-score (calculate-risk-score political-stability economic-stability trade-freedom 
                                          regulatory-quality corruption-level conflict-risk sanctions-risk))
      (risk-level (determine-risk-level overall-score))
    )
    (asserts! (var-get system-enabled) (err u209))
    (asserts! (is-oracle-authorized tx-sender) err-unauthorized-oracle)
    (asserts! (get is-monitored country) err-invalid-country)
    (asserts! (>= stacks-block-height (+ (get last-assessment country) (var-get min-assessment-interval))) (err u210))
    (asserts! (and (<= political-stability u100) (<= economic-stability u100) 
                   (<= trade-freedom u100) (<= regulatory-quality u100)
                   (<= corruption-level u100) (<= conflict-risk u100)
                   (<= sanctions-risk u100) (<= confidence-level u100)) err-invalid-risk-level)
    
    ;; Transfer assessment fee
    (try! (stx-transfer? (var-get assessment-fee) tx-sender contract-owner))
    
    ;; Record the assessment
    (map-set risk-assessments
      { country-code: country-code, assessment-id: next-assessment-id }
      {
        oracle: tx-sender,
        political-stability: political-stability,
        economic-stability: economic-stability,
        trade-freedom: trade-freedom,
        regulatory-quality: regulatory-quality,
        corruption-level: corruption-level,
        conflict-risk: conflict-risk,
        sanctions-risk: sanctions-risk,
        overall-score: overall-score,
        confidence-level: confidence-level,
        assessment-date: stacks-block-height,
        notes: notes
      }
    )
    
    ;; Update country data
    (map-set countries
      { country-code: country-code }
      (merge country {
        current-risk-score: overall-score,
        risk-level: risk-level,
        last-assessment: stacks-block-height,
        total-assessments: (+ (get total-assessments country) u1)
      })
    )
    
    ;; Update counters
    (map-set country-assessment-counter
      { country-code: country-code }
      { count: next-assessment-id }
    )
    
    ;; Update oracle stats
    (update-oracle-stats tx-sender)
    
    (ok next-assessment-id)
  )
)

;; Sanctions and Trade Disruption Functions
(define-public (add-trade-sanction
    (country-code (string-ascii 3))
    (sanctioning-country (string-ascii 3))
    (sanction-type (string-ascii 30))
    (severity-level uint)
    (start-date uint)
    (impact-score uint)
    (description (string-ascii 200))
  )
  (let
    (
      (sanction-count (default-to { count: u0 } (map-get? country-sanction-counter { country-code: country-code })))
      (next-sanction-id (+ (get count sanction-count) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-some (map-get? countries { country-code: country-code })) err-country-not-found)
    (asserts! (and (<= severity-level u5) (>= severity-level u1)) err-invalid-risk-level)
    (asserts! (<= impact-score u100) err-invalid-risk-level)
    
    (map-set trade-sanctions
      { country-code: country-code, sanction-id: next-sanction-id }
      {
        sanctioning-country: sanctioning-country,
        sanction-type: sanction-type,
        severity-level: severity-level,
        start-date: start-date,
        end-date: none,
        is-active: true,
        impact-score: impact-score,
        description: description
      }
    )
    
    (map-set country-sanction-counter
      { country-code: country-code }
      { count: next-sanction-id }
    )
    
    (ok next-sanction-id)
  )
)

(define-public (add-border-closure
    (country-a (string-ascii 3))
    (country-b (string-ascii 3))
    (closure-type (string-ascii 20))
    (start-date uint)
    (reason (string-ascii 100))
    (impact-level uint)
  )
  (let
    (
      (closure-id (var-get next-border-closure-id))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (and (is-some (map-get? countries { country-code: country-a }))
                   (is-some (map-get? countries { country-code: country-b }))) err-country-not-found)
    (asserts! (<= impact-level u100) err-invalid-risk-level)
    
    (map-set border-closures
      { border-id: closure-id }
      {
        country-a: country-a,
        country-b: country-b,
        closure-type: closure-type,
        start-date: start-date,
        expected-end-date: none,
        is-active: true,
        reason: reason,
        impact-level: impact-level
      }
    )
    
    (var-set next-border-closure-id (+ closure-id u1))
    (ok closure-id)
  )
)

;; Currency Volatility Tracking
(define-public (update-currency-volatility
    (country-code (string-ascii 3))
    (volatility-index uint)
    (exchange-rate-change int)
    (inflation-rate uint)
  )
  (let
    (
      (current-period (/ stacks-block-height u1008)) ;; Weekly periods
    )
    (asserts! (is-oracle-authorized tx-sender) err-unauthorized-oracle)
    (asserts! (is-some (map-get? countries { country-code: country-code })) err-country-not-found)
    (asserts! (and (<= volatility-index u100) (<= inflation-rate u100)) err-invalid-risk-level)
    
    (map-set currency-volatility
      { country-code: country-code, period: current-period }
      {
        volatility-index: volatility-index,
        exchange-rate-change: exchange-rate-change,
        inflation-rate: inflation-rate,
        last-updated: stacks-block-height,
        source-oracle: tx-sender
      }
    )
    
    (ok true)
  )
)

;; System Configuration
(define-public (set-risk-thresholds (critical uint) (high uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (and (< high critical) (<= critical u100) (<= high u100)) err-invalid-threshold)
    (var-set risk-threshold-critical critical)
    (var-set risk-threshold-high high)
    (ok true)
  )
)

(define-public (set-assessment-fee (fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set assessment-fee fee)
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
(define-read-only (get-country-risk (country-code (string-ascii 3)))
  (map-get? countries { country-code: country-code })
)

(define-read-only (get-risk-assessment (country-code (string-ascii 3)) (assessment-id uint))
  (map-get? risk-assessments { country-code: country-code, assessment-id: assessment-id })
)

(define-read-only (get-oracle-info (oracle principal))
  (map-get? authorized-oracles { oracle: oracle })
)

(define-read-only (get-trade-sanction (country-code (string-ascii 3)) (sanction-id uint))
  (map-get? trade-sanctions { country-code: country-code, sanction-id: sanction-id })
)

(define-read-only (get-border-closure (border-id uint))
  (map-get? border-closures { border-id: border-id })
)

(define-read-only (get-currency-volatility (country-code (string-ascii 3)) (period uint))
  (map-get? currency-volatility { country-code: country-code, period: period })
)

(define-read-only (get-system-config)
  {
    enabled: (var-get system-enabled),
    min-assessment-interval: (var-get min-assessment-interval),
    critical-threshold: (var-get risk-threshold-critical),
    high-threshold: (var-get risk-threshold-high),
    assessment-fee: (var-get assessment-fee)
  }
)

;; Private Helper Functions
(define-private (is-oracle-authorized (oracle principal))
  (match (map-get? authorized-oracles { oracle: oracle })
    oracle-data (get is-active oracle-data)
    false
  )
)

(define-private (calculate-risk-score 
    (political uint) (economic uint) (trade uint) 
    (regulatory uint) (corruption uint) (conflict uint) (sanctions uint)
  )
  (let
    (
      ;; Weight factors for different components
      (political-weight u20)
      (economic-weight u15)
      (trade-weight u10)
      (regulatory-weight u15)
      (corruption-weight u10)
      (conflict-weight u20)
      (sanctions-weight u10)
      
      ;; Calculate weighted score (invert positive indicators)
      (weighted-score (+ (* (- u100 political) political-weight)
                        (* (- u100 economic) economic-weight)
                        (* (- u100 trade) trade-weight)
                        (* (- u100 regulatory) regulatory-weight)
                        (* corruption corruption-weight)
                        (* conflict conflict-weight)
                        (* sanctions sanctions-weight)))
    )
    (/ weighted-score u100)
  )
)

(define-private (determine-risk-level (score uint))
  (if (>= score (var-get risk-threshold-critical))
    risk-critical
    (if (>= score (var-get risk-threshold-high))
      risk-high
      (if (>= score u40)
        risk-medium
        (if (>= score u20)
          risk-low
          risk-very-low
        )
      )
    )
  )
)

(define-private (update-oracle-stats (oracle principal))
  (match (map-get? authorized-oracles { oracle: oracle })
    oracle-data (map-set authorized-oracles
      { oracle: oracle }
      (merge oracle-data {
        total-assessments: (+ (get total-assessments oracle-data) u1)
      })
    )
    false
  )
)

;; title: geopolitical-risk-monitor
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

