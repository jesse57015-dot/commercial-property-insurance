;; Commercial Property Insurance Risk Assessment Platform
;; Handles property evaluation, coverage determination, and claim processing

;; Data Variables
(define-data-var contract-owner principal tx-sender)
(define-data-var next-policy-id uint u1)
(define-data-var next-claim-id uint u1)

;; Data Maps
(define-map policies
  { policy-id: uint }
  {
    property-owner: principal,
    property-value: uint,
    coverage-amount: uint,
    premium: uint,
    risk-score: uint,
    active: bool,
    created-at: uint
  }
)

(define-map claims
  { claim-id: uint }
  {
    policy-id: uint,
    claimant: principal,
    claim-amount: uint,
    claim-type: (string-ascii 50),
    status: (string-ascii 20),
    filed-at: uint,
    processed-at: (optional uint)
  }
)

(define-map property-assessments
  { property-id: (string-ascii 100) }
  {
    assessed-value: uint,
    risk-factors: uint,
    location-score: uint,
    building-age: uint,
    safety-features: uint
  }
)

;; Constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-POLICY-NOT-FOUND (err u101))
(define-constant ERR-CLAIM-NOT-FOUND (err u102))
(define-constant ERR-INSUFFICIENT-FUNDS (err u103))
(define-constant ERR-INVALID-AMOUNT (err u104))
(define-constant ERR-POLICY-INACTIVE (err u105))

;; Private Functions
(define-private (calculate-risk-score (property-value uint) (location-score uint) (building-age uint) (safety-features uint))
  (let ((base-risk (/ property-value u10000))
        (location-factor (if (> location-score u7) u1 u2))
        (age-factor (if (> building-age u20) u3 u1))
        (safety-factor (if (> safety-features u5) u1 u2)))
    (+ base-risk (* location-factor age-factor safety-factor))
  )
)

(define-private (calculate-premium (coverage-amount uint) (risk-score uint))
  (/ (* coverage-amount risk-score) u1000)
)

;; Public Functions
(define-public (assess-property (property-id (string-ascii 100)) (assessed-value uint) (location-score uint) (building-age uint) (safety-features uint))
  (let ((risk-factors (calculate-risk-score assessed-value location-score building-age safety-features)))
    (map-set property-assessments
      { property-id: property-id }
      {
        assessed-value: assessed-value,
        risk-factors: risk-factors,
        location-score: location-score,
        building-age: building-age,
        safety-features: safety-features
      }
    )
    (ok risk-factors)
  )
)

(define-public (create-policy (property-owner principal) (property-value uint) (coverage-amount uint))
  (let ((policy-id (var-get next-policy-id))
        (risk-score (/ property-value u5000))
        (premium (calculate-premium coverage-amount risk-score)))
    (asserts! (> property-value u0) ERR-INVALID-AMOUNT)
    (asserts! (> coverage-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (<= coverage-amount property-value) ERR-INVALID-AMOUNT)
    
    (map-set policies
      { policy-id: policy-id }
      {
        property-owner: property-owner,
        property-value: property-value,
        coverage-amount: coverage-amount,
        premium: premium,
        risk-score: risk-score,
        active: true,
        created-at: stacks-block-height
      }
    )
    
    (var-set next-policy-id (+ policy-id u1))
    (ok policy-id)
  )
)

(define-public (file-claim (policy-id uint) (claim-amount uint) (claim-type (string-ascii 50)))
  (let ((claim-id (var-get next-claim-id))
        (policy (unwrap! (map-get? policies { policy-id: policy-id }) ERR-POLICY-NOT-FOUND)))
    (asserts! (get active policy) ERR-POLICY-INACTIVE)
    (asserts! (is-eq (get property-owner policy) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (> claim-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (<= claim-amount (get coverage-amount policy)) ERR-INVALID-AMOUNT)
    
    (map-set claims
      { claim-id: claim-id }
      {
        policy-id: policy-id,
        claimant: tx-sender,
        claim-amount: claim-amount,
        claim-type: claim-type,
        status: "pending",
        filed-at: stacks-block-height,
        processed-at: none
      }
    )
    
    (var-set next-claim-id (+ claim-id u1))
    (ok claim-id)
  )
)

(define-public (process-claim (claim-id uint) (approved bool))
  (let ((claim (unwrap! (map-get? claims { claim-id: claim-id }) ERR-CLAIM-NOT-FOUND)))
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    
    (map-set claims
      { claim-id: claim-id }
      (merge claim {
        status: (if approved "approved" "denied"),
        processed-at: (some stacks-block-height)
      })
    )
    
    (ok approved)
  )
)

(define-public (deactivate-policy (policy-id uint))
  (let ((policy (unwrap! (map-get? policies { policy-id: policy-id }) ERR-POLICY-NOT-FOUND)))
    (asserts! (or (is-eq tx-sender (var-get contract-owner)) (is-eq tx-sender (get property-owner policy))) ERR-NOT-AUTHORIZED)
    
    (map-set policies
      { policy-id: policy-id }
      (merge policy { active: false })
    )
    
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-policy (policy-id uint))
  (map-get? policies { policy-id: policy-id })
)

(define-read-only (get-claim (claim-id uint))
  (map-get? claims { claim-id: claim-id })
)

(define-read-only (get-property-assessment (property-id (string-ascii 100)))
  (map-get? property-assessments { property-id: property-id })
)

(define-read-only (get-contract-owner)
  (var-get contract-owner)
)

(define-read-only (get-next-policy-id)
  (var-get next-policy-id)
)

(define-read-only (get-next-claim-id)
  (var-get next-claim-id)
)


;; title: property-insurance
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

