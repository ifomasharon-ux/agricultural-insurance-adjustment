;; Agricultural Insurance Adjustment Smart Contract
;; Manages crop loss assessments, claim processing, payment coordination, and fraud prevention for agricultural insurance adjusters

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_INVALID_CLAIM (err u102))
(define-constant ERR_CLAIM_PROCESSED (err u103))
(define-constant ERR_INSUFFICIENT_COVERAGE (err u104))
(define-constant ERR_FRAUD_DETECTED (err u105))

;; Data Variables
(define-data-var next-policy-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var next-assessment-id uint u1)
(define-data-var total-claims-pool uint u1000000)

;; Data Maps
(define-map insurance-policies uint {
  farmer: principal,
  crop-type: (string-ascii 50),
  coverage-amount: uint,
  premium-paid: uint,
  acres-covered: uint,
  policy-start: uint,
  policy-end: uint,
  status: (string-ascii 20)
})

(define-map loss-claims uint {
  policy-id: uint,
  farmer: principal,
  loss-type: (string-ascii 50),
  acres-affected: uint,
  estimated-loss: uint,
  claim-date: uint,
  status: (string-ascii 20),
  adjuster: (optional principal),
  fraud-score: uint
})

(define-map damage-assessments uint {
  claim-id: uint,
  adjuster: principal,
  assessed-damage: uint,
  loss-percentage: uint,
  cause-of-loss: (string-ascii 100),
  assessment-date: uint,
  photos-hash: (string-ascii 64),
  approved: bool
})

(define-map claim-payments uint {
  claim-id: uint,
  amount-approved: uint,
  amount-paid: uint,
  payment-date: uint,
  payment-method: (string-ascii 20),
  processed-by: principal
})

(define-map adjuster-registry principal {
  name: (string-ascii 100),
  license-number: (string-ascii 50),
  specialization: (string-ascii 50),
  active-cases: uint,
  total-assessments: uint,
  accuracy-rating: uint
})

;; Private Functions
(define-private (calculate-fraud-score (claim-amount uint) (policy-amount uint) (historical-claims uint))
  (let (
    (ratio-score (/ (* claim-amount u100) policy-amount))
    (history-score (* historical-claims u10))
    (total-score (+ ratio-score history-score))
  )
  (if (> total-score u150) u100 total-score)
  )
)

(define-private (is-valid-adjuster (adjuster principal))
  (is-some (map-get? adjuster-registry adjuster))
)

(define-private (calculate-payout (coverage-amount uint) (loss-percentage uint) (deductible uint))
  (let ((gross-payout (/ (* coverage-amount loss-percentage) u100)))
    (if (> gross-payout deductible)
      (- gross-payout deductible)
      u0
    )
  )
)

;; Public Functions
(define-public (create-policy (farmer principal) (crop-type (string-ascii 50)) (coverage-amount uint) (acres-covered uint) (premium uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (let ((policy-id (var-get next-policy-id)))
      (map-set insurance-policies policy-id {
        farmer: farmer,
        crop-type: crop-type,
        coverage-amount: coverage-amount,
        premium-paid: premium,
        acres-covered: acres-covered,
        policy-start: u1,
        policy-end: u365,
        status: "active"
      })
      (var-set next-policy-id (+ policy-id u1))
      (ok policy-id)
    )
  )
)

(define-public (register-adjuster (name (string-ascii 100)) (license-number (string-ascii 50)) (specialization (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (map-set adjuster-registry tx-sender {
      name: name,
      license-number: license-number,
      specialization: specialization,
      active-cases: u0,
      total-assessments: u0,
      accuracy-rating: u100
    })
    (ok true)
  )
)

(define-public (file-claim (policy-id uint) (loss-type (string-ascii 50)) (acres-affected uint) (estimated-loss uint))
  (let (
    (policy (unwrap! (map-get? insurance-policies policy-id) ERR_NOT_FOUND))
    (claim-id (var-get next-claim-id))
    (fraud-score (calculate-fraud-score estimated-loss (get coverage-amount policy) u0))
  )
  (asserts! (is-eq tx-sender (get farmer policy)) ERR_NOT_AUTHORIZED)
  (asserts! (is-eq (get status policy) "active") ERR_INVALID_CLAIM)
  (asserts! (<= acres-affected (get acres-covered policy)) ERR_INVALID_CLAIM)
  (map-set loss-claims claim-id {
    policy-id: policy-id,
    farmer: tx-sender,
    loss-type: loss-type,
    acres-affected: acres-affected,
    estimated-loss: estimated-loss,
    claim-date: u1,
    status: "submitted",
    adjuster: none,
    fraud-score: fraud-score
  })
  (var-set next-claim-id (+ claim-id u1))
  (ok claim-id)
  )
)

(define-public (assign-adjuster (claim-id uint) (adjuster principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (is-valid-adjuster adjuster) ERR_NOT_AUTHORIZED)
    (let (
      (claim (unwrap! (map-get? loss-claims claim-id) ERR_NOT_FOUND))
      (adjuster-info (unwrap! (map-get? adjuster-registry adjuster) ERR_NOT_FOUND))
    )
    (asserts! (is-eq (get status claim) "submitted") ERR_CLAIM_PROCESSED)
    (map-set loss-claims claim-id (merge claim {
      status: "assigned",
      adjuster: (some adjuster)
    }))
    (map-set adjuster-registry adjuster (merge adjuster-info {
      active-cases: (+ (get active-cases adjuster-info) u1)
    }))
    (ok true)
    )
  )
)

(define-public (submit-assessment (claim-id uint) (assessed-damage uint) (loss-percentage uint) (cause-of-loss (string-ascii 100)) (photos-hash (string-ascii 64)))
  (let (
    (claim (unwrap! (map-get? loss-claims claim-id) ERR_NOT_FOUND))
    (assessment-id (var-get next-assessment-id))
  )
  (asserts! (is-eq tx-sender (unwrap! (get adjuster claim) ERR_NOT_AUTHORIZED)) ERR_NOT_AUTHORIZED)
  (asserts! (is-eq (get status claim) "assigned") ERR_CLAIM_PROCESSED)
  (asserts! (<= loss-percentage u100) ERR_INVALID_CLAIM)
  (map-set damage-assessments assessment-id {
    claim-id: claim-id,
    adjuster: tx-sender,
    assessed-damage: assessed-damage,
    loss-percentage: loss-percentage,
    cause-of-loss: cause-of-loss,
    assessment-date: u1,
    photos-hash: photos-hash,
    approved: false
  })
  (map-set loss-claims claim-id (merge claim {
    status: "assessed"
  }))
  (var-set next-assessment-id (+ assessment-id u1))
  (ok assessment-id)
  )
)

(define-public (approve-assessment (assessment-id uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (let (
      (assessment (unwrap! (map-get? damage-assessments assessment-id) ERR_NOT_FOUND))
      (claim (unwrap! (map-get? loss-claims (get claim-id assessment)) ERR_NOT_FOUND))
    )
    (asserts! (< (get fraud-score claim) u80) ERR_FRAUD_DETECTED)
    (map-set damage-assessments assessment-id (merge assessment {
      approved: true
    }))
    (map-set loss-claims (get claim-id assessment) (merge claim {
      status: "approved"
    }))
    (ok true)
    )
  )
)

(define-public (process-payment (claim-id uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (let (
      (claim (unwrap! (map-get? loss-claims claim-id) ERR_NOT_FOUND))
      (policy (unwrap! (map-get? insurance-policies (get policy-id claim)) ERR_NOT_FOUND))
    )
    (asserts! (is-eq (get status claim) "approved") ERR_CLAIM_PROCESSED)
    (let (
      (assessment (unwrap! (map-get? damage-assessments claim-id) ERR_NOT_FOUND))
      (payout-amount (calculate-payout (get coverage-amount policy) (get loss-percentage assessment) u1000))
    )
    (asserts! (<= payout-amount (var-get total-claims-pool)) ERR_INSUFFICIENT_COVERAGE)
    (map-set claim-payments claim-id {
      claim-id: claim-id,
      amount-approved: payout-amount,
      amount-paid: payout-amount,
      payment-date: u1,
      payment-method: "blockchain",
      processed-by: tx-sender
    })
    (map-set loss-claims claim-id (merge claim {
      status: "paid"
    }))
    (var-set total-claims-pool (- (var-get total-claims-pool) payout-amount))
    (ok payout-amount)
    )
    )
  )
)

(define-public (flag-fraud (claim-id uint))
  (begin
    (asserts! (is-valid-adjuster tx-sender) ERR_NOT_AUTHORIZED)
    (let ((claim (unwrap! (map-get? loss-claims claim-id) ERR_NOT_FOUND)))
      (map-set loss-claims claim-id (merge claim {
        status: "fraud-review",
        fraud-score: u100
      }))
      (ok true)
    )
  )
)

(define-public (update-adjuster-rating (adjuster principal) (new-rating uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (let ((adjuster-info (unwrap! (map-get? adjuster-registry adjuster) ERR_NOT_FOUND)))
      (map-set adjuster-registry adjuster (merge adjuster-info {
        accuracy-rating: new-rating
      }))
      (ok true)
    )
  )
)

;; Read-Only Functions
(define-read-only (get-policy (policy-id uint))
  (map-get? insurance-policies policy-id)
)

(define-read-only (get-claim (claim-id uint))
  (map-get? loss-claims claim-id)
)

(define-read-only (get-assessment (assessment-id uint))
  (map-get? damage-assessments assessment-id)
)

(define-read-only (get-payment (claim-id uint))
  (map-get? claim-payments claim-id)
)

(define-read-only (get-adjuster (adjuster principal))
  (map-get? adjuster-registry adjuster)
)

(define-read-only (get-claims-pool-balance)
  (var-get total-claims-pool)
)
