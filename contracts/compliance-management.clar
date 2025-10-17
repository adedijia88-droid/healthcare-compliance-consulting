;; Healthcare Compliance Management Smart Contract
;; Manages regulatory compliance, policy development, staff training, and audit tracking

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_POLICY_NOT_FOUND (err u101))
(define-constant ERR_INVALID_STATUS (err u102))
(define-constant ERR_AUDIT_NOT_FOUND (err u103))
(define-constant ERR_TRAINING_NOT_FOUND (err u104))

;; Data variables
(define-data-var next-policy-id uint u0)
(define-data-var next-audit-id uint u0)
(define-data-var next-training-id uint u0)

;; Data maps
(define-map compliance-policies
  { policy-id: uint }
  {
    policy-name: (string-ascii 150),
    description: (string-ascii 300),
    regulatory-framework: (string-ascii 100),
    effective-date: uint,
    review-date: uint,
    compliance-status: (string-ascii 20),
    risk-level: uint,
    owner: principal
  }
)

(define-map audit-records
  { audit-id: uint }
  {
    audit-type: (string-ascii 50),
    policy-id: uint,
    audit-date: uint,
    findings-count: uint,
    critical-issues: uint,
    status: (string-ascii 20),
    remediation-deadline: uint,
    auditor: principal
  }
)

(define-map staff-training
  { training-id: uint }
  {
    training-name: (string-ascii 150),
    policy-area: (string-ascii 100),
    completion-rate: uint,
    passing-score: uint,
    training-date: uint,
    certification-valid: bool,
    coordinator: principal
  }
)

(define-map remediation-tracking
  { audit-id: uint }
  {
    total-findings: uint,
    resolved-findings: uint,
    in-progress-findings: uint,
    overdue-findings: uint,
    completion-percentage: uint
  }
)

;; Public functions

;; Create a new compliance policy
(define-public (create-policy (policy-name (string-ascii 150)) (description (string-ascii 300)) (regulatory-framework (string-ascii 100)) (effective-date uint) (risk-level uint))
  (let
    (
      (policy-id (var-get next-policy-id))
      (review-date (+ effective-date u31536000)) ;; One year from effective date
    )
    (asserts! (<= risk-level u10) ERR_INVALID_STATUS)
    (map-set compliance-policies
      { policy-id: policy-id }
      {
        policy-name: policy-name,
        description: description,
        regulatory-framework: regulatory-framework,
        effective-date: effective-date,
        review-date: review-date,
        compliance-status: "active",
        risk-level: risk-level,
        owner: tx-sender
      }
    )
    (var-set next-policy-id (+ policy-id u1))
    (ok policy-id)
  )
)

;; Conduct compliance audit
(define-public (conduct-audit (audit-type (string-ascii 50)) (policy-id uint) (findings-count uint) (critical-issues uint) (remediation-deadline uint) (audit-date uint))
  (let
    (
      (audit-id (var-get next-audit-id))
      (policy (unwrap! (map-get? compliance-policies { policy-id: policy-id }) ERR_POLICY_NOT_FOUND))
    )
    (asserts! (is-eq (get owner policy) tx-sender) ERR_UNAUTHORIZED)
    (map-set audit-records
      { audit-id: audit-id }
      {
        audit-type: audit-type,
        policy-id: policy-id,
        audit-date: audit-date,
        findings-count: findings-count,
        critical-issues: critical-issues,
        status: "in-progress",
        remediation-deadline: remediation-deadline,
        auditor: tx-sender
      }
    )
    (map-set remediation-tracking
      { audit-id: audit-id }
      {
        total-findings: findings-count,
        resolved-findings: u0,
        in-progress-findings: findings-count,
        overdue-findings: u0,
        completion-percentage: u0
      }
    )
    (var-set next-audit-id (+ audit-id u1))
    (ok audit-id)
  )
)

;; Create staff training program
(define-public (create-training (training-name (string-ascii 150)) (policy-area (string-ascii 100)) (passing-score uint) (training-date uint))
  (let
    (
      (training-id (var-get next-training-id))
    )
    (asserts! (<= passing-score u100) ERR_INVALID_STATUS)
    (map-set staff-training
      { training-id: training-id }
      {
        training-name: training-name,
        policy-area: policy-area,
        completion-rate: u0,
        passing-score: passing-score,
        training-date: training-date,
        certification-valid: true,
        coordinator: tx-sender
      }
    )
    (var-set next-training-id (+ training-id u1))
    (ok training-id)
  )
)

;; Update remediation progress
(define-public (update-remediation (audit-id uint) (resolved-count uint))
  (let
    (
      (audit (unwrap! (map-get? audit-records { audit-id: audit-id }) ERR_AUDIT_NOT_FOUND))
      (remediation (unwrap! (map-get? remediation-tracking { audit-id: audit-id }) ERR_AUDIT_NOT_FOUND))
      (total-findings (get total-findings remediation))
      (completion-pct (if (> total-findings u0) 
                        (/ (* resolved-count u100) total-findings)
                        u100))
    )
    (asserts! (is-eq (get auditor audit) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (<= resolved-count total-findings) ERR_INVALID_STATUS)
    (map-set remediation-tracking
      { audit-id: audit-id }
      {
        total-findings: total-findings,
        resolved-findings: resolved-count,
        in-progress-findings: (- total-findings resolved-count),
        overdue-findings: (get overdue-findings remediation),
        completion-percentage: completion-pct
      }
    )
    (if (is-eq completion-pct u100)
        (begin
          (map-set audit-records
            { audit-id: audit-id }
            (merge audit { status: "completed" })
          )
          (ok true)
        )
        (ok true)
    )
  )
)

;; Update training completion rate
(define-public (update-training-completion (training-id uint) (completion-rate uint))
  (let
    (
      (training (unwrap! (map-get? staff-training { training-id: training-id }) ERR_TRAINING_NOT_FOUND))
    )
    (asserts! (is-eq (get coordinator training) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (<= completion-rate u100) ERR_INVALID_STATUS)
    (map-set staff-training
      { training-id: training-id }
      (merge training { completion-rate: completion-rate })
    )
    (ok true)
  )
)

;; Update policy compliance status
(define-public (update-policy-status (policy-id uint) (new-status (string-ascii 20)))
  (let
    (
      (policy (unwrap! (map-get? compliance-policies { policy-id: policy-id }) ERR_POLICY_NOT_FOUND))
    )
    (asserts! (is-eq (get owner policy) tx-sender) ERR_UNAUTHORIZED)
    (map-set compliance-policies
      { policy-id: policy-id }
      (merge policy { compliance-status: new-status })
    )
    (ok true)
  )
)

;; Read-only functions

;; Get policy details
(define-read-only (get-policy (policy-id uint))
  (map-get? compliance-policies { policy-id: policy-id })
)

;; Get audit details
(define-read-only (get-audit (audit-id uint))
  (map-get? audit-records { audit-id: audit-id })
)

;; Get training details
(define-read-only (get-training (training-id uint))
  (map-get? staff-training { training-id: training-id })
)

;; Get remediation status
(define-read-only (get-remediation-status (audit-id uint))
  (map-get? remediation-tracking { audit-id: audit-id })
)

;; Get total counts
(define-read-only (get-policy-count)
  (var-get next-policy-id)
)

(define-read-only (get-audit-count)
  (var-get next-audit-id)
)

(define-read-only (get-training-count)
  (var-get next-training-id)
)

;; Check if policy requires review
(define-read-only (policy-needs-review (policy-id uint) (current-date uint))
  (match (map-get? compliance-policies { policy-id: policy-id })
    policy (< (get review-date policy) current-date)
    false
  )
)

