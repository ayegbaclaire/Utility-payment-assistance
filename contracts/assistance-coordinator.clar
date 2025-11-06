;; title: assistance-coordinator
;; version: 1.0.0
;; summary: Low-income utility bill assistance management platform
;; description: Verify income eligibility, process assistance applications, distribute payments to utilities, track program funds, and prevent shutoffs

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-not-eligible (err u103))
(define-constant err-insufficient-funds (err u104))
(define-constant err-invalid-amount (err u105))
(define-constant err-not-authorized (err u106))

;; Application status
(define-constant status-pending u1)
(define-constant status-approved u2)
(define-constant status-denied u3)
(define-constant status-paid u4)

;; Data Variables
(define-data-var application-counter uint u0)
(define-data-var household-counter uint u0)
(define-data-var payment-counter uint u0)
(define-data-var total-program-funds uint u0)
(define-data-var total-disbursed uint u0)
(define-data-var income-threshold uint u50000)

;; Data Maps
(define-map households
  { household-id: uint }
  {
    applicant: principal,
    household-size: uint,
    annual-income: uint,
    is-eligible: bool,
    registered-at: uint
  }
)

(define-map applications
  { application-id: uint }
  {
    household-id: uint,
    utility-provider: principal,
    amount-requested: uint,
    bill-due-date: uint,
    shutoff-notice: bool,
    status: uint,
    applied-at: uint,
    processed-at: uint
  }
)

(define-map payments
  { payment-id: uint }
  {
    application-id: uint,
    household-id: uint,
    utility-provider: principal,
    amount-paid: uint,
    paid-at: uint
  }
)

(define-map authorized-utilities
  { utility: principal }
  { is-authorized: bool, utility-name: (string-ascii 100) }
)

(define-map household-assistance-history
  { household-id: uint }
  { total-assistance: uint, assistance-count: uint, last-assistance: uint }
)

;; Administrative Functions
(define-public (authorize-utility (utility principal) (name (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set authorized-utilities { utility: utility } { is-authorized: true, utility-name: name })
    (ok true)
  )
)

(define-public (add-program-funds (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set total-program-funds (+ (var-get total-program-funds) amount))
    (ok true)
  )
)

(define-public (update-income-threshold (new-threshold uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set income-threshold new-threshold)
    (ok true)
  )
)

;; Household Registration
(define-public (register-household (household-size uint) (annual-income uint))
  (let
    (
      (household-id (+ (var-get household-counter) u1))
      (is-eligible (<= annual-income (var-get income-threshold)))
    )
    (map-set households
      { household-id: household-id }
      {
        applicant: tx-sender,
        household-size: household-size,
        annual-income: annual-income,
        is-eligible: is-eligible,
        registered-at: block-height
      }
    )
    (var-set household-counter household-id)
    (ok household-id)
  )
)

;; Application Management
(define-public (submit-application (household-id uint) (utility-provider principal) (amount uint) (due-date uint) (has-shutoff-notice bool))
  (let
    (
      (household (unwrap! (map-get? households { household-id: household-id }) err-not-found))
      (application-id (+ (var-get application-counter) u1))
    )
    (asserts! (is-eq tx-sender (get applicant household)) err-not-authorized)
    (asserts! (get is-eligible household) err-not-eligible)
    (asserts! (is-authorized-utility utility-provider) err-not-authorized)
    (asserts! (> amount u0) err-invalid-amount)
    
    (map-set applications
      { application-id: application-id }
      {
        household-id: household-id,
        utility-provider: utility-provider,
        amount-requested: amount,
        bill-due-date: due-date,
        shutoff-notice: has-shutoff-notice,
        status: status-pending,
        applied-at: block-height,
        processed-at: u0
      }
    )
    (var-set application-counter application-id)
    (ok application-id)
  )
)

(define-public (approve-application (application-id uint))
  (let
    (
      (application (unwrap! (map-get? applications { application-id: application-id }) err-not-found))
      (available-funds (- (var-get total-program-funds) (var-get total-disbursed)))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status application) status-pending) err-not-authorized)
    (asserts! (>= available-funds (get amount-requested application)) err-insufficient-funds)
    
    (map-set applications
      { application-id: application-id }
      (merge application {
        status: status-approved,
        processed-at: block-height
      })
    )
    (ok true)
  )
)

(define-public (deny-application (application-id uint))
  (let
    (
      (application (unwrap! (map-get? applications { application-id: application-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set applications
      { application-id: application-id }
      (merge application {
        status: status-denied,
        processed-at: block-height
      })
    )
    (ok true)
  )
)

;; Payment Distribution
(define-public (distribute-payment (application-id uint))
  (let
    (
      (application (unwrap! (map-get? applications { application-id: application-id }) err-not-found))
      (payment-id (+ (var-get payment-counter) u1))
      (amount (get amount-requested application))
      (household-id (get household-id application))
      (history (default-to { total-assistance: u0, assistance-count: u0, last-assistance: u0 }
        (map-get? household-assistance-history { household-id: household-id })))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status application) status-approved) err-not-authorized)
    
    ;; Record payment
    (map-set payments
      { payment-id: payment-id }
      {
        application-id: application-id,
        household-id: household-id,
        utility-provider: (get utility-provider application),
        amount-paid: amount,
        paid-at: block-height
      }
    )
    
    ;; Update application status
    (map-set applications
      { application-id: application-id }
      (merge application { status: status-paid })
    )
    
    ;; Update household history
    (map-set household-assistance-history
      { household-id: household-id }
      {
        total-assistance: (+ (get total-assistance history) amount),
        assistance-count: (+ (get assistance-count history) u1),
        last-assistance: block-height
      }
    )
    
    ;; Update program totals
    (var-set total-disbursed (+ (var-get total-disbursed) amount))
    (var-set payment-counter payment-id)
    (ok payment-id)
  )
)

;; Read-Only Functions
(define-read-only (get-household-info (household-id uint))
  (ok (unwrap! (map-get? households { household-id: household-id }) err-not-found))
)

(define-read-only (get-application-info (application-id uint))
  (ok (unwrap! (map-get? applications { application-id: application-id }) err-not-found))
)

(define-read-only (get-payment-info (payment-id uint))
  (ok (unwrap! (map-get? payments { payment-id: payment-id }) err-not-found))
)

(define-read-only (get-household-history (household-id uint))
  (ok (map-get? household-assistance-history { household-id: household-id }))
)

(define-read-only (get-program-stats)
  (ok {
    total-households: (var-get household-counter),
    total-applications: (var-get application-counter),
    total-payments: (var-get payment-counter),
    total-funds: (var-get total-program-funds),
    total-disbursed: (var-get total-disbursed),
    available-funds: (- (var-get total-program-funds) (var-get total-disbursed)),
    income-threshold: (var-get income-threshold)
  })
)

(define-read-only (check-eligibility (annual-income uint))
  (ok (<= annual-income (var-get income-threshold)))
)

;; Private Functions
(define-private (is-authorized-utility (utility principal))
  (match (map-get? authorized-utilities { utility: utility })
    auth (get is-authorized auth)
    false
  )
)
