(define-constant err-invalid-amount (err u100))
(define-constant err-unauthorized (err u101))
(define-constant err-student-not-found (err u102))
(define-constant err-resource-not-found (err u103))

(define-data-var student-counter uint u0)

(define-map student-records
  { student-id: uint }
  {
    provider: principal,
    student-name: (string-ascii 50),
    risk-level: uint,
    screening-completed: bool,
    last-assessment: uint
  }
)

(define-map intervention-services
  { student-id: uint, service-id: uint }
  {
    service-type: (string-ascii 40),
    provider-name: (string-ascii 50),
    start-date: uint,
    completion-status: (string-ascii 15)
  }
)

(define-map resource-referrals
  { student-id: uint, referral-id: uint }
  {
    resource-category: (string-ascii 40),
    resource-name: (string-ascii 60),
    contact-info: (string-ascii 50),
    referral-date: uint
  }
)

(define-map outcome-tracking
  { student-id: uint }
  {
    baseline-score: uint,
    current-score: uint,
    progress-percentage: uint,
    last-updated: uint
  }
)

(define-public (register-student
  (student-name (string-ascii 50))
  (risk-level uint))
  (let ((student-id (var-get student-counter)))
    (asserts! (and (>= risk-level u1) (<= risk-level u5)) err-invalid-amount)
    (map-set student-records
      { student-id: student-id }
      {
        provider: tx-sender,
        student-name: student-name,
        risk-level: risk-level,
        screening-completed: false,
        last-assessment: burn-block-height
      }
    )
    (map-set outcome-tracking
      { student-id: student-id }
      {
        baseline-score: u0,
        current-score: u0,
        progress-percentage: u0,
        last-updated: burn-block-height
      }
    )
    (var-set student-counter (+ student-id u1))
    (ok student-id)
  )
)

(define-public (log-intervention
  (student-id uint)
  (service-id uint)
  (service-type (string-ascii 40))
  (provider-name (string-ascii 50)))
  (let ((student (map-get? student-records { student-id: student-id })))
    (asserts! (is-some student) err-student-not-found)
    (asserts! (is-eq tx-sender (get provider (unwrap-panic student))) err-unauthorized)
    (map-set intervention-services
      { student-id: student-id, service-id: service-id }
      {
        service-type: service-type,
        provider-name: provider-name,
        start-date: burn-block-height,
        completion-status: "active"
      }
    )
    (ok true)
  )
)

(define-public (add-resource-referral
  (student-id uint)
  (referral-id uint)
  (category (string-ascii 40))
  (resource-name (string-ascii 60))
  (contact (string-ascii 50)))
  (let ((student (map-get? student-records { student-id: student-id })))
    (asserts! (is-some student) err-student-not-found)
    (asserts! (is-eq tx-sender (get provider (unwrap-panic student))) err-unauthorized)
    (map-set resource-referrals
      { student-id: student-id, referral-id: referral-id }
      {
        resource-category: category,
        resource-name: resource-name,
        contact-info: contact,
        referral-date: burn-block-height
      }
    )
    (ok true)
  )
)

(define-public (update-outcome
  (student-id uint)
  (current-score uint)
  (progress-pct uint))
  (let ((student (map-get? student-records { student-id: student-id }))
        (outcome (map-get? outcome-tracking { student-id: student-id })))
    (asserts! (is-some student) err-student-not-found)
    (asserts! (is-some outcome) err-resource-not-found)
    (asserts! (is-eq tx-sender (get provider (unwrap-panic student))) err-unauthorized)
    (asserts! (and (>= current-score u0) (<= current-score u100)) err-invalid-amount)
    (map-set outcome-tracking
      { student-id: student-id }
      (merge (unwrap-panic outcome) { current-score: current-score, progress-percentage: progress-pct, last-updated: burn-block-height })
    )
    (ok true)
  )
)

(define-public (complete-intervention
  (student-id uint)
  (service-id uint))
  (let ((student (map-get? student-records { student-id: student-id }))
        (service (map-get? intervention-services { student-id: student-id, service-id: service-id })))
    (asserts! (is-some student) err-student-not-found)
    (asserts! (is-some service) err-resource-not-found)
    (asserts! (is-eq tx-sender (get provider (unwrap-panic student))) err-unauthorized)
    (map-set intervention-services
      { student-id: student-id, service-id: service-id }
      (merge (unwrap-panic service) { completion-status: "completed" })
    )
    (ok true)
  )
)

(define-read-only (get-student (student-id uint))
  (map-get? student-records { student-id: student-id })
)

(define-read-only (get-intervention (student-id uint) (service-id uint))
  (map-get? intervention-services { student-id: student-id, service-id: service-id })
)

(define-read-only (get-referral (student-id uint) (referral-id uint))
  (map-get? resource-referrals { student-id: student-id, referral-id: referral-id })
)

(define-read-only (get-outcome (student-id uint))
  (map-get? outcome-tracking { student-id: student-id })
)
