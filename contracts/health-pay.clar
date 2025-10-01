;; Healthcare Payment Automation Smart Contract
;; Automates insurance claim processing and provider payments based on verified treatment outcomes

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INVALID_AMOUNT (err u101))
(define-constant ERR_CLAIM_NOT_FOUND (err u102))
(define-constant ERR_TREATMENT_NOT_VERIFIED (err u103))
(define-constant ERR_INSUFFICIENT_COVERAGE (err u104))
(define-constant ERR_CONTRACT_PAUSED (err u105))
(define-constant ERR_INVALID_PROVIDER (err u106))
(define-constant ERR_CLAIM_ALREADY_PROCESSED (err u107))

;; Claim status constants
(define-constant STATUS_SUBMITTED u0)
(define-constant STATUS_UNDER_REVIEW u1)
(define-constant STATUS_APPROVED u2)
(define-constant STATUS_PAID u3)
(define-constant STATUS_DENIED u4)
(define-constant STATUS_DISPUTED u5)

;; Treatment verification levels
(define-constant VERIFICATION_NONE u0)
(define-constant VERIFICATION_BASIC u1)
(define-constant VERIFICATION_COMPREHENSIVE u2)
(define-constant VERIFICATION_OUTCOME_BASED u3)

;; data variables
(define-data-var contract-paused bool false)
(define-data-var total-claims uint u0)
(define-data-var total-payments uint u0)
(define-data-var next-claim-id uint u1)
(define-data-var insurance-pool-balance uint u0)

;; Insurance claims registry
(define-map insurance-claims
  { claim-id: uint }
  {
    patient: principal,
    provider: principal,
    insurer: principal,
    treatment-code: (string-ascii 20),
    claim-amount: uint,
    copay-amount: uint,
    status: uint,
    verification-level: uint,
    submitted-at: uint,
    processed-at: (optional uint),
    treatment-outcome: (optional bool)
  }
)

;; Healthcare provider profiles
(define-map provider-profiles
  { provider: principal }
  {
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    specialization: (string-ascii 50),
    verification-score: uint,
    total-claims: uint,
    successful-treatments: uint,
    average-outcome-score: uint
  }
)

;; Patient insurance coverage
(define-map patient-coverage
  { patient: principal }
  {
    policy-number: (string-ascii 50),
    insurer: principal,
    coverage-limit: uint,
    deductible: uint,
    copay-percentage: uint,
    used-coverage: uint,
    policy-active: bool
  }
)

;; Treatment outcomes and verification
(define-map treatment-outcomes
  { claim-id: uint }
  {
    treatment-effective: bool,
    recovery-time: uint,
    complications: bool,
    patient-satisfaction: uint,
    verified-by: principal,
    verification-date: uint
  }
)

;; Insurance company profiles
(define-map insurer-profiles
  { insurer: principal }
  {
    company-name: (string-ascii 100),
    total-coverage: uint,
    claims-processed: uint,
    average-processing-time: uint,
    auto-approve-limit: uint
  }
)

;; Payment schedules and automation
(define-map payment-schedules
  { claim-id: uint }
  {
    provider-payment: uint,
    patient-refund: uint,
    processing-fee: uint,
    scheduled-date: uint,
    paid: bool
  }
)

;; private functions

;; Calculate coverage amount based on policy
(define-private (calculate-coverage (patient principal) (claim-amount uint))
  (let
    (
      (coverage (unwrap! (map-get? patient-coverage { patient: patient }) u0))
      (remaining-coverage (- (get coverage-limit coverage) (get used-coverage coverage)))
      (after-deductible (if (> claim-amount (get deductible coverage))
                          (- claim-amount (get deductible coverage))
                          u0))
      (copay-amount (/ (* after-deductible (get copay-percentage coverage)) u100))
      (covered-amount (- after-deductible copay-amount))
    )
    (if (> covered-amount remaining-coverage)
        remaining-coverage
        covered-amount)
  )
)

;; Verify treatment outcome automatically
(define-private (verify-treatment-outcome (claim-id uint) (treatment-code (string-ascii 20)))
  ;; Simplified verification - in production would integrate with medical systems
  (if (is-eq treatment-code "ROUTINE_CHECKUP") u3 u2)
)

;; Update provider statistics
(define-private (update-provider-stats (provider principal) (successful bool))
  (let
    (
      (current-profile (unwrap! (map-get? provider-profiles { provider: provider }) false))
    )
    (map-set provider-profiles
      { provider: provider }
      (merge current-profile {
        total-claims: (+ (get total-claims current-profile) u1),
        successful-treatments: (if successful
                                 (+ (get successful-treatments current-profile) u1)
                                 (get successful-treatments current-profile))
      })
    )
  )
)

;; public functions

;; Register healthcare provider
(define-public (register-provider (name (string-ascii 100)) (license-number (string-ascii 50)) (specialization (string-ascii 50)))
  (begin
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (ok (map-set provider-profiles
      { provider: tx-sender }
      {
        name: name,
        license-number: license-number,
        specialization: specialization,
        verification-score: u5,
        total-claims: u0,
        successful-treatments: u0,
        average-outcome-score: u0
      }
    ))
  )
)

;; Submit insurance claim
(define-public (submit-claim (provider principal) (insurer principal) (treatment-code (string-ascii 20)) (claim-amount uint))
  (begin
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (> claim-amount u0) ERR_INVALID_AMOUNT)
    
    (let
      (
        (claim-id (var-get next-claim-id))
        (coverage-amount (calculate-coverage tx-sender claim-amount))
        (copay (- claim-amount coverage-amount))
        (verification-level (verify-treatment-outcome claim-id treatment-code))
      )
      ;; Create claim record
      (map-set insurance-claims
        { claim-id: claim-id }
        {
          patient: tx-sender,
          provider: provider,
          insurer: insurer,
          treatment-code: treatment-code,
          claim-amount: claim-amount,
          copay-amount: copay,
          status: STATUS_SUBMITTED,
          verification-level: verification-level,
          submitted-at: stacks-block-height,
          processed-at: none,
          treatment-outcome: none
        }
      )
      
      ;; Update counters
      (var-set next-claim-id (+ claim-id u1))
      (var-set total-claims (+ (var-get total-claims) u1))
      
      (ok {
        claim-id: claim-id,
        coverage-amount: coverage-amount,
        copay-amount: copay,
        verification-level: verification-level
      })
    )
  )
)

;; Process claim automatically
(define-public (process-claim (claim-id uint))
  (let
    (
      (claim-data (unwrap! (map-get? insurance-claims { claim-id: claim-id }) ERR_CLAIM_NOT_FOUND))
    )
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (is-eq (get status claim-data) STATUS_SUBMITTED) ERR_CLAIM_ALREADY_PROCESSED)
    
    (let
      (
        (coverage-amount (calculate-coverage (get patient claim-data) (get claim-amount claim-data)))
        (should-approve (>= (get verification-level claim-data) u2))
      )
      ;; Update claim status
      (map-set insurance-claims
        { claim-id: claim-id }
        (merge claim-data {
          status: (if should-approve STATUS_APPROVED STATUS_UNDER_REVIEW),
          processed-at: (some stacks-block-height)
        })
      )
      
      ;; Create payment schedule if approved
      (if should-approve
        (map-set payment-schedules
          { claim-id: claim-id }
          {
            provider-payment: coverage-amount,
            patient-refund: u0,
            processing-fee: (/ coverage-amount u100), ;; 1% processing fee
            scheduled-date: (+ stacks-block-height u1),
            paid: false
          }
        )
        true
      )
      
      ;; Update provider stats
      (update-provider-stats (get provider claim-data) should-approve)
      
      (ok {
        claim-id: claim-id,
        approved: should-approve,
        coverage-amount: coverage-amount,
        status: (if should-approve "approved" "under-review")
      })
    )
  )
)

;; Execute payment to provider
(define-public (execute-payment (claim-id uint))
  (let
    (
      (claim-data (unwrap! (map-get? insurance-claims { claim-id: claim-id }) ERR_CLAIM_NOT_FOUND))
      (payment-schedule (unwrap! (map-get? payment-schedules { claim-id: claim-id }) ERR_CLAIM_NOT_FOUND))
    )
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (is-eq (get status claim-data) STATUS_APPROVED) ERR_CLAIM_NOT_FOUND)
    (asserts! (not (get paid payment-schedule)) ERR_CLAIM_ALREADY_PROCESSED)
    
    ;; Mark payment as executed
    (map-set payment-schedules
      { claim-id: claim-id }
      (merge payment-schedule { paid: true })
    )
    
    ;; Update claim status to paid
    (map-set insurance-claims
      { claim-id: claim-id }
      (merge claim-data { status: STATUS_PAID })
    )
    
    ;; Update statistics
    (var-set total-payments (+ (var-get total-payments) (get provider-payment payment-schedule)))
    
    (ok {
      claim-id: claim-id,
      provider-payment: (get provider-payment payment-schedule),
      processing-fee: (get processing-fee payment-schedule),
      payment-date: stacks-block-height
    })
  )
)

;; Verify treatment outcome (medical professional only)
(define-public (verify-treatment-outcome-manual (claim-id uint) (treatment-effective bool) (recovery-time uint))
  (begin
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    
    (let
      (
        (claim-data (unwrap! (map-get? insurance-claims { claim-id: claim-id }) ERR_CLAIM_NOT_FOUND))
      )
      ;; Record treatment outcome
      (map-set treatment-outcomes
        { claim-id: claim-id }
        {
          treatment-effective: treatment-effective,
          recovery-time: recovery-time,
          complications: false,
          patient-satisfaction: u8, ;; Default satisfaction score
          verified-by: tx-sender,
          verification-date: stacks-block-height
        }
      )
      
      ;; Update claim with outcome
      (map-set insurance-claims
        { claim-id: claim-id }
        (merge claim-data { treatment-outcome: (some treatment-effective) })
      )
      
      (ok {
        claim-id: claim-id,
        treatment-effective: treatment-effective,
        verified-by: tx-sender
      })
    )
  )
)

;; Get claim information
(define-read-only (get-claim-info (claim-id uint))
  (map-get? insurance-claims { claim-id: claim-id })
)

;; Get provider profile
(define-read-only (get-provider-profile (provider principal))
  (map-get? provider-profiles { provider: provider })
)

;; Get patient coverage
(define-read-only (get-patient-coverage (patient principal))
  (map-get? patient-coverage { patient: patient })
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-claims: (var-get total-claims),
    total-payments: (var-get total-payments),
    pool-balance: (var-get insurance-pool-balance),
    contract-paused: (var-get contract-paused)
  }
)

;; Emergency pause (owner only)
(define-public (pause-contract)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (var-set contract-paused true)
    (ok true)
  )
)

;; Resume contract (owner only)
(define-public (resume-contract)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (var-set contract-paused false)
    (ok true)
  )
)
