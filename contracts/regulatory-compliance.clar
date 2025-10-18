;; Insurance Regulatory Consulting Smart Contract
;; Compliance platform with regulatory monitoring, filing management,
;; examination support, and advisory services

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_FILING (err u101))
(define-constant ERR_FILING_NOT_FOUND (err u102))
(define-constant ERR_INVALID_STATUS (err u103))
(define-constant ERR_EXAMINATION_NOT_FOUND (err u104))
(define-constant ERR_CONSULTANT_NOT_REGISTERED (err u105))

(define-data-var filing-counter uint u0)
(define-data-var examination-counter uint u0)
(define-data-var consultant-counter uint u0)

(define-map regulatory-consultants
  { consultant-id: uint }
  {
    consultant: principal,
    specialization: (string-ascii 100),
    license-number: (string-ascii 50),
    certification-level: (string-ascii 20),
    active-clients: uint,
    registration-date: uint
  }
)

(define-map regulatory-filings
  { filing-id: uint }
  {
    client: principal,
    consultant: (optional principal),
    filing-type: (string-ascii 50),
    regulatory-body: (string-ascii 50),
    due-date: uint,
    submission-date: (optional uint),
    status: (string-ascii 20),
    compliance-score: uint
  }
)

(define-map examination-support
  { examination-id: uint }
  {
    client: principal,
    consultant: principal,
    examination-type: (string-ascii 50),
    scheduled-date: uint,
    preparation-status: (string-ascii 20),
    findings-summary: (string-ascii 200),
    outcome: (string-ascii 20)
  }
)

(define-map regulatory-monitoring
  { monitoring-id: uint }
  {
    client: principal,
    regulation-type: (string-ascii 50),
    monitoring-frequency: (string-ascii 20),
    last-review-date: uint,
    next-review-date: uint,
    compliance-status: (string-ascii 20)
  }
)

(define-map client-profiles
  { client: principal }
  {
    company-type: (string-ascii 50),
    jurisdiction: (string-ascii 50),
    risk-profile: (string-ascii 20),
    total-filings: uint,
    compliance-rating: uint
  }
)

(define-public (register-consultant (specialization (string-ascii 100)) (license-number (string-ascii 50)) (certification-level (string-ascii 20)))
  (let ((consultant-id (+ (var-get consultant-counter) u1)))
    (asserts! (> (len specialization) u0) ERR_INVALID_FILING)
    (asserts! (> (len license-number) u0) ERR_INVALID_FILING)
    
    (map-set regulatory-consultants
      { consultant-id: consultant-id }
      {
        consultant: tx-sender,
        specialization: specialization,
        license-number: license-number,
        certification-level: certification-level,
        active-clients: u0,
        registration-date: stacks-block-height
      }
    )
    
    (var-set consultant-counter consultant-id)
    (ok consultant-id)
  )
)

(define-public (create-regulatory-filing (filing-type (string-ascii 50)) (regulatory-body (string-ascii 50)) (due-date-offset uint))
  (let ((filing-id (+ (var-get filing-counter) u1))
        (due-date (+ stacks-block-height (* due-date-offset u144))))
    (asserts! (> (len filing-type) u0) ERR_INVALID_FILING)
    (asserts! (> (len regulatory-body) u0) ERR_INVALID_FILING)
    
    (map-set regulatory-filings
      { filing-id: filing-id }
      {
        client: tx-sender,
        consultant: none,
        filing-type: filing-type,
        regulatory-body: regulatory-body,
        due-date: due-date,
        submission-date: none,
        status: "pending",
        compliance-score: u0
      }
    )
    
    (var-set filing-counter filing-id)
    (ok filing-id)
  )
)

(define-public (assign-consultant-to-filing (filing-id uint))
  (let ((filing (unwrap! (map-get? regulatory-filings { filing-id: filing-id })
                         ERR_FILING_NOT_FOUND))
        (consultant-exists (is-some (get-consultant-by-principal tx-sender))))
    (asserts! consultant-exists ERR_CONSULTANT_NOT_REGISTERED)
    (asserts! (is-eq (get status filing) "pending") ERR_INVALID_STATUS)
    
    (map-set regulatory-filings
      { filing-id: filing-id }
      (merge filing {
        consultant: (some tx-sender),
        status: "in-progress"
      })
    )
    
    (ok true)
  )
)

(define-public (submit-filing (filing-id uint) (compliance-score uint))
  (let ((filing (unwrap! (map-get? regulatory-filings { filing-id: filing-id })
                         ERR_FILING_NOT_FOUND)))
    (asserts! (is-eq (some tx-sender) (get consultant filing)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status filing) "in-progress") ERR_INVALID_STATUS)
    (asserts! (<= compliance-score u100) ERR_INVALID_FILING)
    
    (map-set regulatory-filings
      { filing-id: filing-id }
      (merge filing {
        submission-date: (some stacks-block-height),
        status: "submitted",
        compliance-score: compliance-score
      })
    )
    
    ;; Update client profile
    (unwrap-panic (update-client-compliance-rating (get client filing) compliance-score))
    
    (ok compliance-score)
  )
)

(define-public (schedule-examination-support (examination-type (string-ascii 50)) (scheduled-date-offset uint))
  (let ((examination-id (+ (var-get examination-counter) u1))
        (scheduled-date (+ stacks-block-height (* scheduled-date-offset u144))))
    (asserts! (> (len examination-type) u0) ERR_INVALID_FILING)
    
    (map-set examination-support
      { examination-id: examination-id }
      {
        client: tx-sender,
        consultant: tx-sender,
        examination-type: examination-type,
        scheduled-date: scheduled-date,
        preparation-status: "scheduled",
        findings-summary: "",
        outcome: "pending"
      }
    )
    
    (var-set examination-counter examination-id)
    (ok examination-id)
  )
)

(define-public (update-examination-outcome (examination-id uint) (outcome (string-ascii 20)) (findings (string-ascii 200)))
  (let ((examination (unwrap! (map-get? examination-support { examination-id: examination-id })
                             ERR_EXAMINATION_NOT_FOUND)))
    (asserts! (is-eq (get consultant examination) tx-sender) ERR_UNAUTHORIZED)
    
    (map-set examination-support
      { examination-id: examination-id }
      (merge examination {
        preparation-status: "completed",
        findings-summary: findings,
        outcome: outcome
      })
    )
    
    (ok true)
  )
)

(define-private (update-client-compliance-rating (client principal) (new-score uint))
  (let ((current-profile (default-to
                         { company-type: "unknown", jurisdiction: "unknown", risk-profile: "standard",
                           total-filings: u0, compliance-rating: u50 }
                         (map-get? client-profiles { client: client }))))
    (map-set client-profiles
      { client: client }
      (merge current-profile {
        total-filings: (+ (get total-filings current-profile) u1),
        compliance-rating: (/ (+ (* (get compliance-rating current-profile) (get total-filings current-profile))
                                new-score)
                             (+ (get total-filings current-profile) u1))
      })
    )
    (ok true)
  )
)

(define-private (get-consultant-by-principal (consultant principal))
  (fold check-consultant-match
        (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10)
        none)
)

(define-private (check-consultant-match (consultant-id uint) (prev (optional uint)))
  (if (is-some prev)
    prev
    (match (map-get? regulatory-consultants { consultant-id: consultant-id })
      consultant-data (if (is-eq (get consultant consultant-data) tx-sender)
                         (some consultant-id)
                         none)
      none
    )
  )
)

(define-read-only (get-filing-details (filing-id uint))
  (map-get? regulatory-filings { filing-id: filing-id })
)

(define-read-only (get-consultant-profile (consultant-id uint))
  (map-get? regulatory-consultants { consultant-id: consultant-id })
)

(define-read-only (get-client-profile (client principal))
  (map-get? client-profiles { client: client })
)

(define-read-only (get-examination-details (examination-id uint))
  (map-get? examination-support { examination-id: examination-id })
)

(define-read-only (get-total-filings)
  (var-get filing-counter)
)
