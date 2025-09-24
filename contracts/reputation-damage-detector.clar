;; Reputation Damage Detector Contract
;; Brand reputation monitoring and negative sentiment detection algorithms

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_INVALID_THRESHOLD (err u201))
(define-constant ERR_ALERT_NOT_FOUND (err u202))
(define-constant ERR_INVALID_SEVERITY (err u203))
(define-constant ERR_PARTNERSHIP_NOT_FOUND (err u204))
(define-constant ERR_INVALID_TIMESTAMP (err u205))

;; Severity levels
(define-constant SEVERITY_LOW u1)
(define-constant SEVERITY_MEDIUM u2)
(define-constant SEVERITY_HIGH u3)
(define-constant SEVERITY_CRITICAL u4)

;; Thresholds
(define-constant LOW_THRESHOLD u20)     ;; 20% negative sentiment triggers low alert
(define-constant MEDIUM_THRESHOLD u40)  ;; 40% triggers medium
(define-constant HIGH_THRESHOLD u60)    ;; 60% triggers high
(define-constant CRITICAL_THRESHOLD u80) ;; 80% triggers critical

;; Data structures
(define-map monitoring-configs
  { partnership-id: uint }
  {
    brand: principal,
    influencer: principal,
    keywords: (list 10 (string-ascii 50)),
    low-threshold: uint,
    medium-threshold: uint,
    high-threshold: uint,
    critical-threshold: uint,
    monitoring-active: bool,
    created-at: uint
  }
)

(define-map reputation-alerts
  { alert-id: uint }
  {
    partnership-id: uint,
    severity: uint,
    negative-sentiment: uint,
    mention-count: uint,
    trending-score: uint,
    keywords-triggered: (list 5 (string-ascii 50)),
    timestamp: uint,
    block-height: uint,
    resolved: bool,
    resolution-notes: (optional (string-ascii 500))
  }
)

(define-map sentiment-history
  { partnership-id: uint, timestamp: uint }
  {
    positive-mentions: uint,
    negative-mentions: uint,
    neutral-mentions: uint,
    total-mentions: uint,
    negative-percentage: uint,
    viral-negative-count: uint,
    crisis-indicators: (list 3 (string-ascii 30))
  }
)

(define-map authorized-monitors
  { monitor: principal }
  { authorized: bool }
)

;; Data variables
(define-data-var next-alert-id uint u1)
(define-data-var global-monitoring-enabled bool true)
(define-data-var alert-cooldown-period uint u144)  ;; ~24 hours in blocks

;; Authorization functions
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT_OWNER)
)

(define-private (is-authorized-monitor)
  (default-to false (get authorized (map-get? authorized-monitors { monitor: tx-sender })))
)

(define-private (is-partnership-stakeholder (partnership-id uint))
  (match (map-get? monitoring-configs { partnership-id: partnership-id })
    config
    (or (is-eq tx-sender (get brand config))
        (is-eq tx-sender (get influencer config)))
    false
  )
)

;; Monitor management
(define-public (authorize-monitor (monitor principal))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (ok (map-set authorized-monitors { monitor: monitor } { authorized: true }))
  )
)

(define-public (revoke-monitor (monitor principal))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (ok (map-set authorized-monitors { monitor: monitor } { authorized: false }))
  )
)

;; Configuration management
(define-public (setup-monitoring
  (partnership-id uint)
  (brand principal)
  (influencer principal)
  (keywords (list 10 (string-ascii 50)))
  (low-threshold uint)
  (medium-threshold uint)
  (high-threshold uint)
  (critical-threshold uint)
)
  (begin
    (asserts! (or (is-eq tx-sender brand) (is-eq tx-sender influencer)) ERR_UNAUTHORIZED)
    (asserts! (<= low-threshold medium-threshold) ERR_INVALID_THRESHOLD)
    (asserts! (<= medium-threshold high-threshold) ERR_INVALID_THRESHOLD)
    (asserts! (<= high-threshold critical-threshold) ERR_INVALID_THRESHOLD)
    (asserts! (<= critical-threshold u100) ERR_INVALID_THRESHOLD)
    
    (map-set monitoring-configs
      { partnership-id: partnership-id }
      {
        brand: brand,
        influencer: influencer,
        keywords: keywords,
        low-threshold: low-threshold,
        medium-threshold: medium-threshold,
        high-threshold: high-threshold,
        critical-threshold: critical-threshold,
        monitoring-active: true,
        created-at: stacks-block-height
      }
    )
    
    (ok true)
  )
)

(define-public (toggle-monitoring (partnership-id uint) (active bool))
  (begin
    (asserts! (is-partnership-stakeholder partnership-id) ERR_UNAUTHORIZED)
    (match (map-get? monitoring-configs { partnership-id: partnership-id })
      config
      (ok (map-set monitoring-configs
        { partnership-id: partnership-id }
        (merge config { monitoring-active: active })
      ))
      ERR_PARTNERSHIP_NOT_FOUND
    )
  )
)

;; Sentiment analysis and alert generation
(define-public (submit-sentiment-analysis
  (partnership-id uint)
  (timestamp uint)
  (positive-mentions uint)
  (negative-mentions uint)
  (neutral-mentions uint)
  (viral-negative-count uint)
  (crisis-indicators (list 3 (string-ascii 30)))
)
  (let
    (
      (total-mentions (+ (+ positive-mentions negative-mentions) neutral-mentions))
      (negative-percentage (if (> total-mentions u0)
                           (/ (* negative-mentions u100) total-mentions)
                           u0))
    )
    (asserts! (is-authorized-monitor) ERR_UNAUTHORIZED)
    (asserts! (> timestamp u0) ERR_INVALID_TIMESTAMP)
    
    ;; Store sentiment history
    (map-set sentiment-history
      { partnership-id: partnership-id, timestamp: timestamp }
      {
        positive-mentions: positive-mentions,
        negative-mentions: negative-mentions,
        neutral-mentions: neutral-mentions,
        total-mentions: total-mentions,
        negative-percentage: negative-percentage,
        viral-negative-count: viral-negative-count,
        crisis-indicators: crisis-indicators
      }
    )
    
    ;; Check if alert should be triggered
    (match (should-trigger-alert partnership-id negative-percentage viral-negative-count)
      severity
      (trigger-reputation-alert partnership-id severity negative-percentage total-mentions crisis-indicators)
      (ok true)
    )
  )
)

(define-private (should-trigger-alert (partnership-id uint) (negative-percentage uint) (viral-count uint))
  (match (map-get? monitoring-configs { partnership-id: partnership-id })
    config
    (if (get monitoring-active config)
        (if (or (>= negative-percentage (get critical-threshold config)) (>= viral-count u10))
            (some SEVERITY_CRITICAL)
            (if (>= negative-percentage (get high-threshold config))
                (some SEVERITY_HIGH)
                (if (>= negative-percentage (get medium-threshold config))
                    (some SEVERITY_MEDIUM)
                    (if (>= negative-percentage (get low-threshold config))
                        (some SEVERITY_LOW)
                        none
                    )
                )
            )
        )
        none
    )
    none
  )
)

(define-private (trigger-reputation-alert
  (partnership-id uint)
  (severity uint)
  (negative-sentiment uint)
  (mention-count uint)
  (crisis-indicators (list 3 (string-ascii 30)))
)
  (let
    (
      (alert-id (var-get next-alert-id))
    )
    (map-set reputation-alerts
      { alert-id: alert-id }
      {
        partnership-id: partnership-id,
        severity: severity,
        negative-sentiment: negative-sentiment,
        mention-count: mention-count,
        trending-score: u0,  ;; Could be calculated from external data
        keywords-triggered: (list),  ;; Simplified for now
        timestamp: stacks-block-height,
        block-height: stacks-block-height,
        resolved: false,
        resolution-notes: none
      }
    )
    
    (var-set next-alert-id (+ alert-id u1))
    (ok true)
  )
)

;; Alert management
(define-public (resolve-alert (alert-id uint) (resolution-notes (string-ascii 500)))
  (begin
    (match (map-get? reputation-alerts { alert-id: alert-id })
      alert
      (begin
        (asserts! (is-partnership-stakeholder (get partnership-id alert)) ERR_UNAUTHORIZED)
        (ok (map-set reputation-alerts
          { alert-id: alert-id }
          (merge alert {
            resolved: true,
            resolution-notes: (some resolution-notes)
          })
        ))
      )
      ERR_ALERT_NOT_FOUND
    )
  )
)

;; Query functions
(define-read-only (get-monitoring-config (partnership-id uint))
  (map-get? monitoring-configs { partnership-id: partnership-id })
)

(define-read-only (get-reputation-alert (alert-id uint))
  (map-get? reputation-alerts { alert-id: alert-id })
)

(define-read-only (get-sentiment-history (partnership-id uint) (timestamp uint))
  (map-get? sentiment-history { partnership-id: partnership-id, timestamp: timestamp })
)

(define-read-only (is-monitoring-active (partnership-id uint))
  (match (map-get? monitoring-configs { partnership-id: partnership-id })
    config
    (get monitoring-active config)
    false
  )
)

(define-read-only (get-alert-severity-level (negative-percentage uint))
  (if (>= negative-percentage CRITICAL_THRESHOLD)
      SEVERITY_CRITICAL
      (if (>= negative-percentage HIGH_THRESHOLD)
          SEVERITY_HIGH
          (if (>= negative-percentage MEDIUM_THRESHOLD)
              SEVERITY_MEDIUM
              (if (>= negative-percentage LOW_THRESHOLD)
                  SEVERITY_LOW
                  u0
              )
          )
      )
  )
)

(define-read-only (calculate-reputation-risk-score (partnership-id uint) (current-negative-percentage uint))
  (match (map-get? monitoring-configs { partnership-id: partnership-id })
    config
    (let
      (
        (critical-diff (if (> current-negative-percentage (get critical-threshold config))
                          (- current-negative-percentage (get critical-threshold config))
                          u0))
        (base-risk (get-alert-severity-level current-negative-percentage))
      )
      (+ (* base-risk u25) critical-diff)  ;; Risk score out of 100+
    )
    u0
  )
)

(define-read-only (get-active-alerts-count (partnership-id uint))
  ;; Simplified - in a real implementation, this would iterate through alerts
  ;; For now, returning a placeholder value
  u0
)

(define-read-only (get-monitor-status (monitor principal))
  (default-to false (get authorized (map-get? authorized-monitors { monitor: monitor })))
)

(define-read-only (get-next-alert-id)
  (var-get next-alert-id)
)

;; Emergency functions
(define-public (emergency-disable-monitoring)
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (ok (var-set global-monitoring-enabled false))
  )
)

(define-public (emergency-enable-monitoring)
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (ok (var-set global-monitoring-enabled true))
  )
)

;; Initialize contract
(map-set authorized-monitors { monitor: CONTRACT_OWNER } { authorized: true })

;; title: reputation-damage-detector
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

