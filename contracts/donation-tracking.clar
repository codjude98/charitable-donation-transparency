;; Donation Tracking Contract
;; Track charitable donations and provide transparent reporting to donors and regulators

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_INSUFFICIENT_FUNDS (err u103))
(define-constant ERR_CHARITY_NOT_VERIFIED (err u104))
(define-constant ERR_ALREADY_DISTRIBUTED (err u105))

;; Data Variables
(define-data-var next-donation-id uint u1)
(define-data-var next-charity-id uint u1)
(define-data-var admin principal CONTRACT_OWNER)
(define-data-var total-donations uint u0)
(define-data-var total-distributed uint u0)
(define-data-var platform-fee uint u250) ;; 2.5% fee

;; Data Maps
(define-map charitable-organizations
  { charity-id: uint }
  {
    name: (string-ascii 100),
    description: (string-ascii 500),
    admin: principal,
    verification-status: bool,
    total-received: uint,
    total-distributed: uint,
    beneficiaries-served: uint,
    efficiency-score: uint,
    registration-date: uint,
    is-active: bool
  }
)

(define-map donation-records
  { donation-id: uint }
  {
    donor: principal,
    charity-id: uint,
    amount: uint,
    donation-date: uint,
    distribution-status: (string-ascii 20),
    impact-reported: bool,
    designated-program: (string-ascii 100),
    donor-message: (string-ascii 200),
    is-anonymous: bool
  }
)

(define-map distribution-tracking
  { distribution-id: uint }
  {
    donation-id: uint,
    charity-id: uint,
    beneficiary-category: (string-ascii 50),
    amount-distributed: uint,
    distribution-date: uint,
    impact-description: (string-ascii 300),
    location: (string-ascii 100),
    verified-by: principal,
    supporting-evidence: (string-ascii 200)
  }
)

(define-map donor-profiles
  { donor: principal }
  {
    total-donated: uint,
    donations-count: uint,
    charities-supported: uint,
    impact-score: uint,
    is-recurring-donor: bool
  }
)

(define-map impact-reports
  { report-id: uint }
  {
    donation-id: uint,
    charity-id: uint,
    beneficiaries-helped: uint,
    outcome-description: (string-ascii 500),
    measurable-impact: (string-ascii 300),
    photo-evidence: (string-ascii 200),
    reported-by: principal,
    verified: bool,
    report-date: uint
  }
)

;; Private Functions
(define-private (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee)) u10000)
)

(define-private (update-donor-profile (donor principal) (amount uint) (charity-id uint))
  (let (
    (current-profile (default-to
      { total-donated: u0, donations-count: u0, charities-supported: u0, impact-score: u0, is-recurring-donor: false }
      (map-get? donor-profiles { donor: donor })
    ))
  )
    (map-set donor-profiles
      { donor: donor }
      {
        total-donated: (+ (get total-donated current-profile) amount),
        donations-count: (+ (get donations-count current-profile) u1),
        charities-supported: (+ (get charities-supported current-profile) u1),
        impact-score: (+ (get impact-score current-profile) u10),
        is-recurring-donor: (> (get donations-count current-profile) u3)
      }
    )
  )
)

;; Public Functions

;; Register charitable organization
(define-public (register-charity
  (name (string-ascii 100))
  (description (string-ascii 500))
  (admin-address principal)
)
  (let (
    (charity-id (var-get next-charity-id))
  )
    (asserts! (is-eq tx-sender (var-get admin)) ERR_UNAUTHORIZED)
    
    (map-set charitable-organizations
      { charity-id: charity-id }
      {
        name: name,
        description: description,
        admin: admin-address,
        verification-status: false,
        total-received: u0,
        total-distributed: u0,
        beneficiaries-served: u0,
        efficiency-score: u100,
        registration-date: block-height,
        is-active: true
      }
    )
    
    (var-set next-charity-id (+ charity-id u1))
    (ok charity-id)
  )
)

;; Verify charity (admin only)
(define-public (verify-charity (charity-id uint))
  (let (
    (charity (unwrap! (map-get? charitable-organizations { charity-id: charity-id }) ERR_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (var-get admin)) ERR_UNAUTHORIZED)
    
    (map-set charitable-organizations
      { charity-id: charity-id }
      (merge charity { verification-status: true })
    )
    
    (ok true)
  )
)

;; Make donation
(define-public (make-donation
  (charity-id uint)
  (amount uint)
  (designated-program (string-ascii 100))
  (donor-message (string-ascii 200))
  (is-anonymous bool)
)
  (let (
    (donation-id (var-get next-donation-id))
    (charity (unwrap! (map-get? charitable-organizations { charity-id: charity-id }) ERR_NOT_FOUND))
    (fee-amount (calculate-platform-fee amount))
    (net-donation (- amount fee-amount))
  )
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (get verification-status charity) ERR_CHARITY_NOT_VERIFIED)
    (asserts! (get is-active charity) ERR_NOT_FOUND)
    
    ;; Record donation
    (map-set donation-records
      { donation-id: donation-id }
      {
        donor: tx-sender,
        charity-id: charity-id,
        amount: net-donation,
        donation-date: block-height,
        distribution-status: "received",
        impact-reported: false,
        designated-program: designated-program,
        donor-message: donor-message,
        is-anonymous: is-anonymous
      }
    )
    
    ;; Update charity totals
    (map-set charitable-organizations
      { charity-id: charity-id }
      (merge charity { total-received: (+ (get total-received charity) net-donation) })
    )
    
    ;; Update donor profile
    (update-donor-profile tx-sender net-donation charity-id)
    
    ;; Update global statistics
    (var-set next-donation-id (+ donation-id u1))
    (var-set total-donations (+ (var-get total-donations) net-donation))
    
    (ok donation-id)
  )
)

;; Distribute funds (charity admin only)
(define-public (distribute-funds
  (donation-id uint)
  (beneficiary-category (string-ascii 50))
  (amount-distributed uint)
  (impact-description (string-ascii 300))
  (location (string-ascii 100))
  (supporting-evidence (string-ascii 200))
)
  (let (
    (donation (unwrap! (map-get? donation-records { donation-id: donation-id }) ERR_NOT_FOUND))
    (charity (unwrap! (map-get? charitable-organizations { charity-id: (get charity-id donation) }) ERR_NOT_FOUND))
    (distribution-id (+ donation-id block-height))
  )
    (asserts! (is-eq tx-sender (get admin charity)) ERR_UNAUTHORIZED)
    (asserts! (<= amount-distributed (get amount donation)) ERR_INVALID_AMOUNT)
    
    ;; Record distribution
    (map-set distribution-tracking
      { distribution-id: distribution-id }
      {
        donation-id: donation-id,
        charity-id: (get charity-id donation),
        beneficiary-category: beneficiary-category,
        amount-distributed: amount-distributed,
        distribution-date: block-height,
        impact-description: impact-description,
        location: location,
        verified-by: tx-sender,
        supporting-evidence: supporting-evidence
      }
    )
    
    ;; Update donation status
    (map-set donation-records
      { donation-id: donation-id }
      (merge donation { distribution-status: "distributed" })
    )
    
    ;; Update charity statistics
    (map-set charitable-organizations
      { charity-id: (get charity-id donation) }
      (merge charity {
        total-distributed: (+ (get total-distributed charity) amount-distributed),
        beneficiaries-served: (+ (get beneficiaries-served charity) u1)
      })
    )
    
    (var-set total-distributed (+ (var-get total-distributed) amount-distributed))
    (ok distribution-id)
  )
)

;; Submit impact report
(define-public (submit-impact-report
  (donation-id uint)
  (beneficiaries-helped uint)
  (outcome-description (string-ascii 500))
  (measurable-impact (string-ascii 300))
  (photo-evidence (string-ascii 200))
)
  (let (
    (donation (unwrap! (map-get? donation-records { donation-id: donation-id }) ERR_NOT_FOUND))
    (charity (unwrap! (map-get? charitable-organizations { charity-id: (get charity-id donation) }) ERR_NOT_FOUND))
    (report-id (+ donation-id (get charity-id donation)))
  )
    (asserts! (is-eq tx-sender (get admin charity)) ERR_UNAUTHORIZED)
    
    ;; Create impact report
    (map-set impact-reports
      { report-id: report-id }
      {
        donation-id: donation-id,
        charity-id: (get charity-id donation),
        beneficiaries-helped: beneficiaries-helped,
        outcome-description: outcome-description,
        measurable-impact: measurable-impact,
        photo-evidence: photo-evidence,
        reported-by: tx-sender,
        verified: false,
        report-date: block-height
      }
    )
    
    ;; Update donation
    (map-set donation-records
      { donation-id: donation-id }
      (merge donation { impact-reported: true })
    )
    
    (ok report-id)
  )
)

;; Read-only Functions
(define-read-only (get-charity (charity-id uint))
  (map-get? charitable-organizations { charity-id: charity-id })
)

(define-read-only (get-donation (donation-id uint))
  (map-get? donation-records { donation-id: donation-id })
)

(define-read-only (get-distribution (distribution-id uint))
  (map-get? distribution-tracking { distribution-id: distribution-id })
)

(define-read-only (get-donor-profile (donor principal))
  (map-get? donor-profiles { donor: donor })
)

(define-read-only (get-impact-report (report-id uint))
  (map-get? impact-reports { report-id: report-id })
)

(define-read-only (get-platform-statistics)
  {
    total-donations: (var-get total-donations),
    total-distributed: (var-get total-distributed),
    total-charities: (- (var-get next-charity-id) u1),
    platform-fee: (var-get platform-fee)
  }
)

;; Admin Functions
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender (var-get admin)) ERR_UNAUTHORIZED)
    (asserts! (<= new-fee u1000) ERR_INVALID_AMOUNT)
    (var-set platform-fee new-fee)
    (ok true)
  )
)

(define-public (set-admin (new-admin principal))
  (begin
    (asserts! (is-eq tx-sender (var-get admin)) ERR_UNAUTHORIZED)
    (var-set admin new-admin)
    (ok true)
  )
)
