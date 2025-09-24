;; Brand Partnership Claims Contract
;; Automated compensation for reputation damage and engagement shortfalls

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u300))
(define-constant ERR_INVALID_CLAIM (err u301))
(define-constant ERR_CLAIM_NOT_FOUND (err u302))
(define-constant ERR_POLICY_NOT_FOUND (err u303))
(define-constant ERR_INSUFFICIENT_FUNDS (err u304))
(define-constant ERR_CLAIM_ALREADY_PROCESSED (err u305))
(define-constant ERR_INVALID_AMOUNT (err u306))
(define-constant ERR_POLICY_EXPIRED (err u307))
(define-constant ERR_COOLING_PERIOD_ACTIVE (err u308))

;; Claim types
(define-constant CLAIM_TYPE_REPUTATION u1)
(define-constant CLAIM_TYPE_ENGAGEMENT u2)
(define-constant CLAIM_TYPE_FOLLOWER_LOSS u3)
(define-constant CLAIM_TYPE_CONTRACT_VIOLATION u4)

;; Claim statuses
(define-constant STATUS_PENDING u1)
(define-constant STATUS_APPROVED u2)
(define-constant STATUS_REJECTED u3)
(define-constant STATUS_PAID u4)
(define-constant STATUS_DISPUTED u5)

;; Data structures
(define-map insurance-policies
  { policy-id: uint }
  {
    partnership-id: uint,
    influencer: principal,
    brand: principal,
    premium-paid: uint,
    coverage-amount: uint,
    reputation-coverage: uint,
    engagement-coverage: uint,
    follower-loss-coverage: uint,
    start-block: uint,
    end-block: uint,
    active: bool,
    claims-paid: uint
  }
)

(define-map insurance-claims
  { claim-id: uint }
  {
    policy-id: uint,
    claimant: principal,
    claim-type: uint,
    amount-requested: uint,
    amount-approved: uint,
    evidence-hash: (string-ascii 64),
    description: (string-ascii 500),
    status: uint,
    filed-at: uint,
    processed-at: (optional uint),
    processor: (optional principal),
    rejection-reason: (optional (string-ascii 200))
  }
)

(define-map claim-evidence
  { claim-id: uint }
  {
    engagement-drop-percentage: uint,
    follower-loss-percentage: uint,
    reputation-damage-score: uint,
    baseline-metrics: (tuple (followers uint) (engagement uint) (sentiment uint)),
    current-metrics: (tuple (followers uint) (engagement uint) (sentiment uint)),
    supporting-documents: (list 5 (string-ascii 100))
  }
)

(define-map authorized-adjusters
  { adjuster: principal }
  { authorized: bool }
)

(define-map policy-premiums
  { partnership-id: uint }
  { premium-pool: uint }
)

;; Data variables
(define-data-var next-policy-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var base-premium-rate uint u100)  ;; Base rate per 1000 coverage
(define-data-var claim-cooling-period uint u1440)  ;; ~10 days in blocks
(define-data-var max-payout-percentage uint u80)  ;; Max 80% of coverage per claim

;; Authorization functions
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT_OWNER)
)

(define-private (is-authorized-adjuster)
  (default-to false (get authorized (map-get? authorized-adjusters { adjuster: tx-sender })))
)

(define-private (is-policy-holder (policy-id uint))
  (match (map-get? insurance-policies { policy-id: policy-id })
    policy
    (or (is-eq tx-sender (get influencer policy))
        (is-eq tx-sender (get brand policy)))
    false
  )
)

;; Adjuster management
(define-public (authorize-adjuster (adjuster principal))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (ok (map-set authorized-adjusters { adjuster: adjuster } { authorized: true }))
  )
)

(define-public (revoke-adjuster (adjuster principal))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (ok (map-set authorized-adjusters { adjuster: adjuster } { authorized: false }))
  )
)

;; Policy management
(define-public (create-insurance-policy
  (partnership-id uint)
  (influencer principal)
  (brand principal)
  (coverage-amount uint)
  (reputation-coverage uint)
  (engagement-coverage uint)
  (follower-loss-coverage uint)
  (duration-blocks uint)
)
  (let
    (
      (policy-id (var-get next-policy-id))
      (premium-amount (calculate-premium coverage-amount duration-blocks))
    )
    (asserts! (or (is-eq tx-sender influencer) (is-eq tx-sender brand)) ERR_UNAUTHORIZED)
    (asserts! (> coverage-amount u0) ERR_INVALID_AMOUNT)
    (asserts! (> duration-blocks u0) ERR_INVALID_AMOUNT)
    (asserts! (<= (+ (+ reputation-coverage engagement-coverage) follower-loss-coverage) coverage-amount) ERR_INVALID_AMOUNT)
    
    ;; Create policy
    (map-set insurance-policies
      { policy-id: policy-id }
      {
        partnership-id: partnership-id,
        influencer: influencer,
        brand: brand,
        premium-paid: premium-amount,
        coverage-amount: coverage-amount,
        reputation-coverage: reputation-coverage,
        engagement-coverage: engagement-coverage,
        follower-loss-coverage: follower-loss-coverage,
        start-block: stacks-block-height,
        end-block: (+ stacks-block-height duration-blocks),
        active: true,
        claims-paid: u0
      }
    )
    
    ;; Initialize premium pool
    (map-set policy-premiums
      { partnership-id: partnership-id }
      { premium-pool: premium-amount }
    )
    
    (var-set next-policy-id (+ policy-id u1))
    (ok policy-id)
  )
)

;; Claim filing
(define-public (file-insurance-claim
  (policy-id uint)
  (claim-type uint)
  (amount-requested uint)
  (evidence-hash (string-ascii 64))
  (description (string-ascii 500))
  (engagement-drop uint)
  (follower-loss uint)
  (reputation-damage uint)
)
  (let
    (
      (claim-id (var-get next-claim-id))
    )
    (asserts! (is-policy-holder policy-id) ERR_UNAUTHORIZED)
    (asserts! (is-policy-active policy-id) ERR_POLICY_EXPIRED)
    (asserts! (is-valid-claim-type claim-type) ERR_INVALID_CLAIM)
    (asserts! (> amount-requested u0) ERR_INVALID_AMOUNT)
    
    ;; Validate claim amount against coverage
    (match (map-get? insurance-policies { policy-id: policy-id })
      policy
      (begin
        (asserts! (<= amount-requested (get-coverage-for-type policy claim-type)) ERR_INVALID_AMOUNT)
        
        ;; Create claim
        (map-set insurance-claims
          { claim-id: claim-id }
          {
            policy-id: policy-id,
            claimant: tx-sender,
            claim-type: claim-type,
            amount-requested: amount-requested,
            amount-approved: u0,
            evidence-hash: evidence-hash,
            description: description,
            status: STATUS_PENDING,
            filed-at: stacks-block-height,
            processed-at: none,
            processor: none,
            rejection-reason: none
          }
        )
        
        ;; Store evidence
        (map-set claim-evidence
          { claim-id: claim-id }
          {
            engagement-drop-percentage: engagement-drop,
            follower-loss-percentage: follower-loss,
            reputation-damage-score: reputation-damage,
            baseline-metrics: { followers: u0, engagement: u0, sentiment: u0 },
            current-metrics: { followers: u0, engagement: u0, sentiment: u0 },
            supporting-documents: (list)
          }
        )
        
        (var-set next-claim-id (+ claim-id u1))
        (ok claim-id)
      )
      ERR_POLICY_NOT_FOUND
    )
  )
)

;; Claim processing
(define-public (process-claim (claim-id uint) (approved bool) (approved-amount uint) (reason (optional (string-ascii 200))))
  (begin
    (asserts! (is-authorized-adjuster) ERR_UNAUTHORIZED)
    (match (map-get? insurance-claims { claim-id: claim-id })
      claim
      (begin
        (asserts! (is-eq (get status claim) STATUS_PENDING) ERR_CLAIM_ALREADY_PROCESSED)
        
        (if approved
            (begin
              ;; Approve claim
              (asserts! (<= approved-amount (get amount-requested claim)) ERR_INVALID_AMOUNT)
              (map-set insurance-claims
                { claim-id: claim-id }
                (merge claim {
                  status: STATUS_APPROVED,
                  amount-approved: approved-amount,
                  processed-at: (some stacks-block-height),
                  processor: (some tx-sender)
                })
              )
              (try! (process-payout claim-id))
              (ok true)
            )
            (begin
              ;; Reject claim
              (map-set insurance-claims
                { claim-id: claim-id }
                (merge claim {
                  status: STATUS_REJECTED,
                  processed-at: (some stacks-block-height),
                  processor: (some tx-sender),
                  rejection-reason: reason
                })
              )
              (ok false)
            )
        )
      )
      ERR_CLAIM_NOT_FOUND
    )
  )
)

;; Payout processing
(define-private (process-payout (claim-id uint))
  (match (map-get? insurance-claims { claim-id: claim-id })
    claim
    (match (map-get? insurance-policies { policy-id: (get policy-id claim) })
      policy
      (let
        (
          (payout-amount (get amount-approved claim))
          (current-claims-paid (get claims-paid policy))
          (new-claims-total (+ current-claims-paid payout-amount))
        )
        (asserts! (<= new-claims-total (get coverage-amount policy)) ERR_INSUFFICIENT_FUNDS)
        
        ;; Update policy with new claims total
        (map-set insurance-policies
          { policy-id: (get policy-id claim) }
          (merge policy { claims-paid: new-claims-total })
        )
        
        ;; Mark claim as paid
        (map-set insurance-claims
          { claim-id: claim-id }
          (merge claim { status: STATUS_PAID })
        )
        
        ;; In a real implementation, this would trigger actual token transfer
        ;; For now, we just mark it as processed
        (ok true)
      )
      ERR_POLICY_NOT_FOUND
    )
    ERR_CLAIM_NOT_FOUND
  )
)

;; Helper functions
(define-private (calculate-premium (coverage-amount uint) (duration-blocks uint))
  (let
    (
      (base-cost (/ (* coverage-amount (var-get base-premium-rate)) u1000))
      (duration-multiplier (/ duration-blocks u1000))  ;; Simplified duration factor
    )
    (+ base-cost duration-multiplier)
  )
)

(define-private (is-policy-active (policy-id uint))
  (match (map-get? insurance-policies { policy-id: policy-id })
    policy
    (and
      (get active policy)
      (>= stacks-block-height (get start-block policy))
      (<= stacks-block-height (get end-block policy))
    )
    false
  )
)

(define-private (is-valid-claim-type (claim-type uint))
  (or (is-eq claim-type CLAIM_TYPE_REPUTATION)
      (or (is-eq claim-type CLAIM_TYPE_ENGAGEMENT)
          (or (is-eq claim-type CLAIM_TYPE_FOLLOWER_LOSS)
              (is-eq claim-type CLAIM_TYPE_CONTRACT_VIOLATION))))
)

(define-private (get-coverage-for-type (policy (tuple (partnership-id uint) (influencer principal) (brand principal) (premium-paid uint) (coverage-amount uint) (reputation-coverage uint) (engagement-coverage uint) (follower-loss-coverage uint) (start-block uint) (end-block uint) (active bool) (claims-paid uint))) (claim-type uint))
  (if (is-eq claim-type CLAIM_TYPE_REPUTATION)
      (get reputation-coverage policy)
      (if (is-eq claim-type CLAIM_TYPE_ENGAGEMENT)
          (get engagement-coverage policy)
          (if (is-eq claim-type CLAIM_TYPE_FOLLOWER_LOSS)
              (get follower-loss-coverage policy)
              (get coverage-amount policy)
          )
      )
  )
)

;; Query functions
(define-read-only (get-insurance-policy (policy-id uint))
  (map-get? insurance-policies { policy-id: policy-id })
)

(define-read-only (get-insurance-claim (claim-id uint))
  (map-get? insurance-claims { claim-id: claim-id })
)

(define-read-only (get-claim-evidence (claim-id uint))
  (map-get? claim-evidence { claim-id: claim-id })
)

(define-read-only (calculate-claim-eligibility (policy-id uint) (claim-type uint) (damage-percentage uint))
  (match (map-get? insurance-policies { policy-id: policy-id })
    policy
    (let
      (
        (max-coverage (get-coverage-for-type policy claim-type))
        (damage-ratio (/ damage-percentage u100))
      )
      (/ (* max-coverage damage-ratio) u1)
    )
    u0
  )
)

(define-read-only (get-remaining-coverage (policy-id uint))
  (match (map-get? insurance-policies { policy-id: policy-id })
    policy
    (- (get coverage-amount policy) (get claims-paid policy))
    u0
  )
)

(define-read-only (get-adjuster-status (adjuster principal))
  (default-to false (get authorized (map-get? authorized-adjusters { adjuster: adjuster })))
)

(define-read-only (get-next-policy-id)
  (var-get next-policy-id)
)

(define-read-only (get-next-claim-id)
  (var-get next-claim-id)
)

;; Administrative functions
(define-public (update-base-premium-rate (new-rate uint))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (ok (var-set base-premium-rate new-rate))
  )
)

(define-public (emergency-pause-policy (policy-id uint))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (match (map-get? insurance-policies { policy-id: policy-id })
      policy
      (ok (map-set insurance-policies
        { policy-id: policy-id }
        (merge policy { active: false })
      ))
      ERR_POLICY_NOT_FOUND
    )
  )
)

;; Initialize contract
(map-set authorized-adjusters { adjuster: CONTRACT_OWNER } { authorized: true })

;; title: brand-partnership-claims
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

