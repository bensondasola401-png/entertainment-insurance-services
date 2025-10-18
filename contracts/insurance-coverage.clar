;; Entertainment Insurance Coverage Contract
;; Provides risk assessment, policy management, and claim processing

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-POLICY-NOT-FOUND (err u101))
(define-constant ERR-CLAIM-NOT-FOUND (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-CLAIM-ALREADY-PROCESSED (err u104))
(define-constant ERR-POLICY-EXPIRED (err u105))

;; Contract deployer
(define-constant CONTRACT-OWNER tx-sender)

;; Policy status constants
(define-constant STATUS-ACTIVE u1)
(define-constant STATUS-EXPIRED u2)
(define-constant STATUS-CANCELLED u3)

;; Claim status constants
(define-constant CLAIM-PENDING u1)
(define-constant CLAIM-APPROVED u2)
(define-constant CLAIM-REJECTED u3)

;; Data variables
(define-data-var policy-counter uint u0)
(define-data-var claim-counter uint u0)

;; Policy data map
(define-map policies
  { policy-id: uint }
  {
    holder: principal,
    coverage-type: (string-ascii 50),
    premium-amount: uint,
    coverage-limit: uint,
    start-block: uint,
    end-block: uint,
    risk-score: uint,
    status: uint
  }
)

;; Claims data map
(define-map claims
  { claim-id: uint }
  {
    policy-id: uint,
    claimant: principal,
    amount: uint,
    description: (string-ascii 200),
    filed-at: uint,
    status: uint,
    processed-by: (optional principal)
  }
)

;; Risk assessments map
(define-map risk-assessments
  { assessment-id: principal }
  {
    entertainment-type: (string-ascii 50),
    venue-rating: uint,
    experience-level: uint,
    equipment-value: uint,
    calculated-risk: uint
  }
)

;; Create new insurance policy
(define-public (create-policy (coverage-type (string-ascii 50)) (premium-amount uint) (coverage-limit uint) (duration-blocks uint) (risk-score uint))
  (let
    (
      (policy-id (+ (var-get policy-counter) u1))
      (start-block stacks-block-height)
      (end-block (+ stacks-block-height duration-blocks))
    )
    (asserts! (> premium-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (> coverage-limit u0) ERR-INVALID-AMOUNT)
    (asserts! (<= risk-score u100) ERR-INVALID-AMOUNT)
    
    (map-set policies
      { policy-id: policy-id }
      {
        holder: tx-sender,
        coverage-type: coverage-type,
        premium-amount: premium-amount,
        coverage-limit: coverage-limit,
        start-block: start-block,
        end-block: end-block,
        risk-score: risk-score,
        status: STATUS-ACTIVE
      }
    )
    
    (var-set policy-counter policy-id)
    (ok policy-id)
  )
)

;; Conduct risk assessment
(define-public (assess-risk (entertainment-type (string-ascii 50)) (venue-rating uint) (experience-level uint) (equipment-value uint))
  (let
    (
      (base-risk u20)
      (venue-modifier (if (<= venue-rating u3) u15 (if (<= venue-rating u7) u5 u0)))
      (experience-modifier (if (<= experience-level u2) u20 (if (<= experience-level u5) u10 u0)))
      (equipment-modifier (if (>= equipment-value u100000) u15 (if (>= equipment-value u50000) u10 u5)))
      (calculated-risk (+ base-risk venue-modifier experience-modifier equipment-modifier))
    )
    (map-set risk-assessments
      { assessment-id: tx-sender }
      {
        entertainment-type: entertainment-type,
        venue-rating: venue-rating,
        experience-level: experience-level,
        equipment-value: equipment-value,
        calculated-risk: calculated-risk
      }
    )
    (ok calculated-risk)
  )
)

;; File insurance claim
(define-public (file-claim (policy-id uint) (amount uint) (description (string-ascii 200)))
  (let
    (
      (claim-id (+ (var-get claim-counter) u1))
      (policy (unwrap! (map-get? policies { policy-id: policy-id }) ERR-POLICY-NOT-FOUND))
    )
    (asserts! (is-eq (get holder policy) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status policy) STATUS-ACTIVE) ERR-POLICY-EXPIRED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (<= amount (get coverage-limit policy)) ERR-INVALID-AMOUNT)
    (asserts! (< stacks-block-height (get end-block policy)) ERR-POLICY-EXPIRED)
    
    (map-set claims
      { claim-id: claim-id }
      {
        policy-id: policy-id,
        claimant: tx-sender,
        amount: amount,
        description: description,
        filed-at: stacks-block-height,
        status: CLAIM-PENDING,
        processed-by: none
      }
    )
    
    (var-set claim-counter claim-id)
    (ok claim-id)
  )
)

;; Process claim (admin only)
(define-public (process-claim (claim-id uint) (approved bool))
  (let
    (
      (claim (unwrap! (map-get? claims { claim-id: claim-id }) ERR-CLAIM-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status claim) CLAIM-PENDING) ERR-CLAIM-ALREADY-PROCESSED)
    
    (map-set claims
      { claim-id: claim-id }
      (merge claim {
        status: (if approved CLAIM-APPROVED CLAIM-REJECTED),
        processed-by: (some tx-sender)
      })
    )
    
    (ok approved)
  )
)

;; Update policy status (admin only)
(define-public (update-policy-status (policy-id uint) (new-status uint))
  (let
    (
      (policy (unwrap! (map-get? policies { policy-id: policy-id }) ERR-POLICY-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (map-set policies
      { policy-id: policy-id }
      (merge policy { status: new-status })
    )
    
    (ok true)
  )
)

;; Get policy details
(define-read-only (get-policy (policy-id uint))
  (map-get? policies { policy-id: policy-id })
)

;; Get claim details
(define-read-only (get-claim (claim-id uint))
  (map-get? claims { claim-id: claim-id })
)

;; Get risk assessment
(define-read-only (get-risk-assessment (assessment-id principal))
  (map-get? risk-assessments { assessment-id: assessment-id })
)

;; Get policy count
(define-read-only (get-policy-count)
  (var-get policy-counter)
)

;; Get claim count
(define-read-only (get-claim-count)
  (var-get claim-counter)
)

;; Check if policy is active
(define-read-only (is-policy-active (policy-id uint))
  (match (map-get? policies { policy-id: policy-id })
    policy (and 
             (is-eq (get status policy) STATUS-ACTIVE)
             (< stacks-block-height (get end-block policy))
           )
    false
  )
)
