;; Patient Outcome Tracking Contract
;; Track treatment outcomes, maintain patient privacy, and generate pharmaceutical analytics

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-UNAUTHORIZED (err u102))
(define-constant ERR-INVALID-DATA (err u103))
(define-constant ERR-CONSENT-REQUIRED (err u104))
(define-constant ERR-PRIVACY-VIOLATION (err u105))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u106))
(define-constant ERR-STUDY-CLOSED (err u107))
(define-constant ERR-ALREADY-EXISTS (err u108))

;; Study Status
(define-constant STATUS-ACTIVE u1)
(define-constant STATUS-PAUSED u2)
(define-constant STATUS-COMPLETED u3)
(define-constant STATUS-TERMINATED u4)

;; Outcome Scores
(define-constant OUTCOME-EXCELLENT u5)
(define-constant OUTCOME-GOOD u4)
(define-constant OUTCOME-FAIR u3)
(define-constant OUTCOME-POOR u2)
(define-constant OUTCOME-CRITICAL u1)

;; Incentive Structure
(define-constant PATIENT-REWARD u100000) ;; 0.1 STX per outcome report
(define-constant PROVIDER-REWARD u200000) ;; 0.2 STX per provider report
(define-constant QUALITY-BONUS u50000) ;; Additional reward for high-quality data

;; Data Variables
(define-data-var next-study-id uint u1)
(define-data-var next-patient-id uint u1)
(define-data-var next-outcome-id uint u1)
(define-data-var total-outcomes uint u0)
(define-data-var platform-revenue uint u0)

;; Clinical Studies Registry
(define-map clinical-studies
  { study-id: uint }
  {
    sponsor: principal,
    study-name: (string-ascii 200),
    description-hash: (string-ascii 64),
    protocol-hash: (string-ascii 64),
    start-date: uint,
    end-date: uint,
    status: uint,
    patient-count: uint,
    outcome-count: uint,
    total-rewards-paid: uint
  }
)

;; Patient Registry (anonymized)
(define-map patients
  { patient-id: uint }
  {
    study-id: uint,
    provider: principal,
    demographics-hash: (string-ascii 64), ;; Encrypted demographics
    consent-hash: (string-ascii 64), ;; Consent form hash
    enrollment-date: uint,
    baseline-hash: (string-ascii 64), ;; Encrypted baseline data
    active: bool
  }
)

;; Treatment Outcomes
(define-map treatment-outcomes
  { outcome-id: uint }
  {
    patient-id: uint,
    study-id: uint,
    provider: principal,
    treatment-hash: (string-ascii 64), ;; Encrypted treatment data
    outcome-hash: (string-ascii 64), ;; Encrypted outcome data
    outcome-score: uint,
    adverse-events: uint,
    follow-up-date: uint,
    data-quality-score: uint,
    verified: bool
  }
)

;; Healthcare Providers
(define-map providers
  { provider: principal }
  {
    credentials-hash: (string-ascii 64),
    institution: (string-ascii 100),
    specialization: (string-ascii 50),
    verification-status: bool,
    total-patients: uint,
    total-outcomes: uint,
    reputation-score: uint,
    rewards-earned: uint
  }
)

;; Privacy Consents
(define-map privacy-consents
  { patient-id: uint, requester: principal }
  {
    consent-granted: bool,
    consent-date: uint,
    data-types: uint,
    expiry-date: uint,
    revoked: bool
  }
)

;; Analytics Requests
(define-map analytics-requests
  { request-id: uint }
  {
    requester: principal,
    study-id: uint,
    query-hash: (string-ascii 64),
    request-date: uint,
    fee-paid: uint,
    results-hash: (string-ascii 64),
    completed: bool
  }
)

;; Data Quality Assessments
(define-map quality-assessments
  { outcome-id: uint }
  {
    assessor: principal,
    completeness-score: uint,
    accuracy-score: uint,
    timeliness-score: uint,
    overall-score: uint,
    assessment-date: uint
  }
)

;; Read-only functions

;; Get study details
(define-read-only (get-study (study-id uint))
  (map-get? clinical-studies { study-id: study-id })
)

;; Get patient info (privacy-protected)
(define-read-only (get-patient (patient-id uint))
  (map-get? patients { patient-id: patient-id })
)

;; Get treatment outcome
(define-read-only (get-outcome (outcome-id uint))
  (map-get? treatment-outcomes { outcome-id: outcome-id })
)

;; Get provider profile
(define-read-only (get-provider (provider principal))
  (map-get? providers { provider: provider })
)

;; Check privacy consent
(define-read-only (has-consent (patient-id uint) (requester principal))
  (match (map-get? privacy-consents { patient-id: patient-id, requester: requester })
    consent (and 
      (get consent-granted consent)
      (not (get revoked consent))
      (< block-height (get expiry-date consent))
    )
    false
  )
)

;; Calculate aggregate outcome statistics (privacy-preserving)
(define-read-only (get-study-statistics (study-id uint))
  (match (map-get? clinical-studies { study-id: study-id })
    study {
      patient-count: (get patient-count study),
      outcome-count: (get outcome-count study),
      avg-outcome-score: u0, ;; Would calculate from encrypted data
      completion-rate: u0 ;; Would calculate completion rate
    }
    { patient-count: u0, outcome-count: u0, avg-outcome-score: u0, completion-rate: u0 }
  )
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-studies: (- (var-get next-study-id) u1),
    total-patients: (- (var-get next-patient-id) u1),
    total-outcomes: (var-get total-outcomes),
    platform-revenue: (var-get platform-revenue)
  }
)

;; Public functions

;; Register clinical study
(define-public (register-study
    (study-name (string-ascii 200))
    (description-hash (string-ascii 64))
    (protocol-hash (string-ascii 64))
    (duration-days uint)
  )
  (let (
    (study-id (var-get next-study-id))
    (current-time block-height)
    (end-date (+ current-time duration-days))
  )
    ;; Register study
    (map-set clinical-studies
      { study-id: study-id }
      {
        sponsor: tx-sender,
        study-name: study-name,
        description-hash: description-hash,
        protocol-hash: protocol-hash,
        start-date: current-time,
        end-date: end-date,
        status: STATUS-ACTIVE,
        patient-count: u0,
        outcome-count: u0,
        total-rewards-paid: u0
      }
    )
    
    ;; Update counter
    (var-set next-study-id (+ study-id u1))
    
    (ok study-id)
  )
)

;; Register healthcare provider
(define-public (register-provider
    (credentials-hash (string-ascii 64))
    (institution (string-ascii 100))
    (specialization (string-ascii 50))
  )
  (let (
    (current-time block-height)
  )
    ;; Check if provider already registered
    (asserts! (is-none (map-get? providers { provider: tx-sender })) ERR-ALREADY-EXISTS)
    
    ;; Register provider
    (map-set providers
      { provider: tx-sender }
      {
        credentials-hash: credentials-hash,
        institution: institution,
        specialization: specialization,
        verification-status: false, ;; Requires admin verification
        total-patients: u0,
        total-outcomes: u0,
        reputation-score: u100, ;; Starting reputation
        rewards-earned: u0
      }
    )
    
    (ok true)
  )
)

;; Enroll patient in study
(define-public (enroll-patient
    (study-id uint)
    (demographics-hash (string-ascii 64))
    (consent-hash (string-ascii 64))
    (baseline-hash (string-ascii 64))
  )
  (let (
    (patient-id (var-get next-patient-id))
    (study (unwrap! (map-get? clinical-studies { study-id: study-id }) ERR-NOT-FOUND))
    (provider (unwrap! (map-get? providers { provider: tx-sender }) ERR-UNAUTHORIZED))
    (current-time block-height)
  )
    ;; Validate enrollment
    (asserts! (get verification-status provider) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status study) STATUS-ACTIVE) ERR-STUDY-CLOSED)
    
    ;; Enroll patient
    (map-set patients
      { patient-id: patient-id }
      {
        study-id: study-id,
        provider: tx-sender,
        demographics-hash: demographics-hash,
        consent-hash: consent-hash,
        enrollment-date: current-time,
        baseline-hash: baseline-hash,
        active: true
      }
    )
    
    ;; Update study patient count
    (map-set clinical-studies
      { study-id: study-id }
      (merge study { patient-count: (+ (get patient-count study) u1) })
    )
    
    ;; Update provider statistics
    (map-set providers
      { provider: tx-sender }
      (merge provider { total-patients: (+ (get total-patients provider) u1) })
    )
    
    ;; Update counters
    (var-set next-patient-id (+ patient-id u1))
    
    (ok patient-id)
  )
)

;; Submit treatment outcome
(define-public (submit-outcome
    (patient-id uint)
    (treatment-hash (string-ascii 64))
    (outcome-hash (string-ascii 64))
    (outcome-score uint)
    (adverse-events uint)
  )
  (let (
    (outcome-id (var-get next-outcome-id))
    (patient (unwrap! (map-get? patients { patient-id: patient-id }) ERR-NOT-FOUND))
    (study (unwrap! (map-get? clinical-studies { study-id: (get study-id patient) }) ERR-NOT-FOUND))
    (provider (unwrap! (map-get? providers { provider: tx-sender }) ERR-UNAUTHORIZED))
    (current-time block-height)
  )
    ;; Validate submission
    (asserts! (is-eq tx-sender (get provider patient)) ERR-UNAUTHORIZED)
    (asserts! (get active patient) ERR-INVALID-DATA)
    (asserts! (and (>= outcome-score OUTCOME-CRITICAL) (<= outcome-score OUTCOME-EXCELLENT)) ERR-INVALID-DATA)
    
    ;; Submit outcome
    (map-set treatment-outcomes
      { outcome-id: outcome-id }
      {
        patient-id: patient-id,
        study-id: (get study-id patient),
        provider: tx-sender,
        treatment-hash: treatment-hash,
        outcome-hash: outcome-hash,
        outcome-score: outcome-score,
        adverse-events: adverse-events,
        follow-up-date: current-time,
        data-quality-score: u0, ;; Will be assessed separately
        verified: false
      }
    )
    
    ;; Update study outcome count
    (map-set clinical-studies
      { study-id: (get study-id patient) }
      (merge study { outcome-count: (+ (get outcome-count study) u1) })
    )
    
    ;; Update provider statistics
    (map-set providers
      { provider: tx-sender }
      (merge provider { total-outcomes: (+ (get total-outcomes provider) u1) })
    )
    
    ;; Update counters
    (var-set next-outcome-id (+ outcome-id u1))
    (var-set total-outcomes (+ (var-get total-outcomes) u1))
    
    (ok outcome-id)
  )
)

;; Claim provider reward
(define-public (claim-provider-reward (outcome-id uint))
  (let (
    (outcome (unwrap! (map-get? treatment-outcomes { outcome-id: outcome-id }) ERR-NOT-FOUND))
    (provider (unwrap! (map-get? providers { provider: tx-sender }) ERR-UNAUTHORIZED))
  )
    ;; Validate claim
    (asserts! (is-eq tx-sender (get provider outcome)) ERR-UNAUTHORIZED)
    (asserts! (get verified outcome) ERR-INVALID-DATA)
    
    ;; Calculate reward
    (let (
      (base-reward PROVIDER-REWARD)
      (quality-bonus (if (>= (get data-quality-score outcome) u80) QUALITY-BONUS u0))
      (total-reward (+ base-reward quality-bonus))
    )
      ;; Transfer reward
      (try! (stx-transfer? total-reward CONTRACT-OWNER tx-sender))
      
      ;; Update provider stats
      (map-set providers
        { provider: tx-sender }
        (merge provider { 
          rewards-earned: (+ (get rewards-earned provider) total-reward)
        })
      )
      
      (ok total-reward)
    )
  )
)

;; Grant privacy consent
(define-public (grant-consent
    (patient-id uint)
    (requester principal)
    (data-types uint)
    (duration uint)
  )
  (let (
    (patient (unwrap! (map-get? patients { patient-id: patient-id }) ERR-NOT-FOUND))
    (current-time block-height)
  )
    ;; Only patient's provider can grant consent
    (asserts! (is-eq tx-sender (get provider patient)) ERR-UNAUTHORIZED)
    
    ;; Grant consent
    (map-set privacy-consents
      { patient-id: patient-id, requester: requester }
      {
        consent-granted: true,
        consent-date: current-time,
        data-types: data-types,
        expiry-date: (+ current-time duration),
        revoked: false
      }
    )
    
    (ok true)
  )
)

;; Request analytics
(define-public (request-analytics
    (study-id uint)
    (query-hash (string-ascii 64))
    (fee uint)
  )
  (let (
    (current-time block-height)
  )
    ;; Validate payment
    (asserts! (>= (stx-get-balance tx-sender) fee) ERR-INSUFFICIENT-PAYMENT)
    
    ;; Pay fee
    (try! (stx-transfer? fee tx-sender CONTRACT-OWNER))
    
    ;; Update platform revenue
    (var-set platform-revenue (+ (var-get platform-revenue) fee))
    
    (ok true)
  )
)

;; Admin functions

;; Verify provider (admin only)
(define-public (verify-provider (provider principal))
  (let (
    (provider-info (unwrap! (map-get? providers { provider: provider }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    
    (map-set providers
      { provider: provider }
      (merge provider-info { verification-status: true })
    )
    
    (ok true)
  )
)

;; Verify outcome quality (admin only)
(define-public (verify-outcome (outcome-id uint) (quality-score uint))
  (let (
    (outcome (unwrap! (map-get? treatment-outcomes { outcome-id: outcome-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (<= quality-score u100) ERR-INVALID-DATA)
    
    (map-set treatment-outcomes
      { outcome-id: outcome-id }
      (merge outcome { 
        data-quality-score: quality-score,
        verified: true
      })
    )
    
    (ok true)
  )
)


;; title: patient-outcome-tracking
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

