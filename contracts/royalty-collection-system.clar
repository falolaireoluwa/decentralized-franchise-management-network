;; Royalty Collection System Contract
;; Manage franchise royalty collections and fee payments, track revenue reporting, 
;; calculate commission structures, process payments, and provide financial transparency

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-already-exists (err u202))
(define-constant err-invalid-input (err u203))
(define-constant err-insufficient-permissions (err u204))
(define-constant err-insufficient-balance (err u205))
(define-constant err-payment-failed (err u206))
(define-constant err-invalid-amount (err u207))

;; Data Variables
(define-data-var next-franchise-id uint u1)
(define-data-var next-payment-id uint u1)
(define-data-var next-fee-structure-id uint u1)
(define-data-var contract-admin principal tx-sender)
(define-data-var total-collected-royalties uint u0)

;; Data Maps
(define-map franchise-accounts
  { franchise-id: uint }
  {
    owner: principal,
    franchise-name: (string-ascii 100),
    registration-fee: uint,
    monthly-royalty-rate: uint,
    status: (string-ascii 20),
    total-revenue-reported: uint,
    total-royalties-paid: uint,
    last-payment-block: uint,
    registration-block: uint
  }
)

(define-map fee-structures
  { fee-structure-id: uint }
  {
    name: (string-ascii 100),
    description: (string-ascii 300),
    base-fee: uint,
    percentage-rate: uint,
    minimum-monthly: uint,
    maximum-monthly: uint,
    applicable-from-block: uint,
    created-by: principal,
    active: bool
  }
)

(define-map revenue-reports
  { franchise-id: uint, period: uint }
  {
    gross-revenue: uint,
    net-revenue: uint,
    operating-costs: uint,
    report-date: uint,
    verified: bool,
    verified-by: principal,
    verification-date: uint,
    notes: (string-ascii 500)
  }
)

(define-map royalty-payments
  { payment-id: uint }
  {
    franchise-id: uint,
    period: uint,
    amount: uint,
    fee-type: (string-ascii 50),
    payment-date: uint,
    payment-method: (string-ascii 30),
    transaction-hash: (string-ascii 100),
    status: (string-ascii 20),
    late-penalty: uint
  }
)

(define-map commission-calculations
  { franchise-id: uint, period: uint }
  {
    base-commission: uint,
    percentage-commission: uint,
    bonus-commission: uint,
    penalty-deduction: uint,
    total-due: uint,
    calculation-date: uint,
    calculated-by: principal
  }
)

(define-map payment-schedules
  { franchise-id: uint }
  {
    payment-frequency: (string-ascii 20),
    next-due-date: uint,
    grace-period-days: uint,
    auto-debit-enabled: bool,
    preferred-payment-method: (string-ascii 30),
    late-fee-rate: uint
  }
)

(define-map financial-summaries
  { franchise-id: uint, year: uint }
  {
    total-revenue: uint,
    total-royalties-paid: uint,
    average-monthly-revenue: uint,
    compliance-score: uint,
    payment-timeliness-score: uint,
    growth-rate: uint
  }
)

;; Private Functions

;; Authorization checks
(define-private (is-contract-admin (user principal))
  (is-eq user (var-get contract-admin))
)

(define-private (is-franchise-owner (franchise-id uint) (user principal))
  (match (map-get? franchise-accounts { franchise-id: franchise-id })
    franchise-data (is-eq (get owner franchise-data) user)
    false
  )
)

;; Utility functions
(define-private (calculate-royalty-amount (revenue uint) (rate uint))
  (/ (* revenue rate) u10000) ;; rate is in basis points (e.g., 500 = 5%)
)

(define-private (calculate-late-penalty (amount uint) (days-late uint) (penalty-rate uint))
  (/ (* amount days-late penalty-rate) u36500) ;; penalty-rate per day in basis points
)

(define-private (is-payment-overdue (franchise-id uint) (current-block uint))
  (match (map-get? payment-schedules { franchise-id: franchise-id })
    schedule (> current-block (get next-due-date schedule))
    false
  )
)

;; Public Functions

;; Register a new franchise account
(define-public (register-franchise-account 
  (franchise-name (string-ascii 100))
  (registration-fee uint)
  (monthly-royalty-rate uint)
)
  (let (
    (franchise-id (var-get next-franchise-id))
  )
    (asserts! (> (len franchise-name) u0) err-invalid-input)
    (asserts! (> registration-fee u0) err-invalid-input)
    (asserts! (and (> monthly-royalty-rate u0) (<= monthly-royalty-rate u10000)) err-invalid-input)
    
    (map-set franchise-accounts
      { franchise-id: franchise-id }
      {
        owner: tx-sender,
        franchise-name: franchise-name,
        registration-fee: registration-fee,
        monthly-royalty-rate: monthly-royalty-rate,
        status: "active",
        total-revenue-reported: u0,
        total-royalties-paid: u0,
        last-payment-block: u0,
        registration-block: stacks-block-height
      }
    )
    
    ;; Set up default payment schedule
    (map-set payment-schedules
      { franchise-id: franchise-id }
      {
        payment-frequency: "monthly",
        next-due-date: (+ stacks-block-height u4320), ;; ~30 days
        grace-period-days: u5,
        auto-debit-enabled: false,
        preferred-payment-method: "manual",
        late-fee-rate: u50 ;; 0.5% per day
      }
    )
    
    (var-set next-franchise-id (+ franchise-id u1))
    (ok franchise-id)
  )
)

;; Create fee structure
(define-public (create-fee-structure
  (name (string-ascii 100))
  (description (string-ascii 300))
  (base-fee uint)
  (percentage-rate uint)
  (minimum-monthly uint)
  (maximum-monthly uint)
)
  (let (
    (fee-structure-id (var-get next-fee-structure-id))
  )
    (asserts! (is-contract-admin tx-sender) err-owner-only)
    (asserts! (> (len name) u0) err-invalid-input)
    (asserts! (<= percentage-rate u10000) err-invalid-input)
    
    (map-set fee-structures
      { fee-structure-id: fee-structure-id }
      {
        name: name,
        description: description,
        base-fee: base-fee,
        percentage-rate: percentage-rate,
        minimum-monthly: minimum-monthly,
        maximum-monthly: maximum-monthly,
        applicable-from-block: stacks-block-height,
        created-by: tx-sender,
        active: true
      }
    )
    
    (var-set next-fee-structure-id (+ fee-structure-id u1))
    (ok fee-structure-id)
  )
)

;; Submit revenue report
(define-public (submit-revenue-report
  (franchise-id uint)
  (period uint)
  (gross-revenue uint)
  (net-revenue uint)
  (operating-costs uint)
  (notes (string-ascii 500))
)
  (let (
    (franchise (unwrap! (map-get? franchise-accounts { franchise-id: franchise-id }) err-not-found))
  )
    (asserts! (is-franchise-owner franchise-id tx-sender) err-insufficient-permissions)
    (asserts! (>= gross-revenue net-revenue) err-invalid-input)
    (asserts! (>= net-revenue u0) err-invalid-input)
    
    (map-set revenue-reports
      { franchise-id: franchise-id, period: period }
      {
        gross-revenue: gross-revenue,
        net-revenue: net-revenue,
        operating-costs: operating-costs,
        report-date: stacks-block-height,
        verified: false,
        verified-by: contract-owner,
        verification-date: u0,
        notes: notes
      }
    )
    
    ;; Update franchise total revenue
    (map-set franchise-accounts
      { franchise-id: franchise-id }
      (merge franchise {
        total-revenue-reported: (+ (get total-revenue-reported franchise) gross-revenue)
      })
    )
    
    (ok true)
  )
)

;; Verify revenue report
(define-public (verify-revenue-report
  (franchise-id uint)
  (period uint)
  (approved bool)
)
  (let (
    (report (unwrap! (map-get? revenue-reports { franchise-id: franchise-id, period: period }) err-not-found))
  )
    (asserts! (is-contract-admin tx-sender) err-owner-only)
    
    (map-set revenue-reports
      { franchise-id: franchise-id, period: period }
      (merge report {
        verified: approved,
        verified-by: tx-sender,
        verification-date: stacks-block-height
      })
    )
    
    (ok true)
  )
)

;; Calculate commission for period
(define-public (calculate-commission
  (franchise-id uint)
  (period uint)
)
  (let (
    (franchise (unwrap! (map-get? franchise-accounts { franchise-id: franchise-id }) err-not-found))
    (report (unwrap! (map-get? revenue-reports { franchise-id: franchise-id, period: period }) err-not-found))
    (base-commission u0)
    (percentage-commission (calculate-royalty-amount (get gross-revenue report) (get monthly-royalty-rate franchise)))
    (bonus-commission u0)
    (penalty-deduction u0)
    (total-due (+ base-commission percentage-commission bonus-commission))
  )
    (asserts! (or (is-contract-admin tx-sender) (is-franchise-owner franchise-id tx-sender)) err-insufficient-permissions)
    (asserts! (get verified report) err-invalid-input)
    
    (map-set commission-calculations
      { franchise-id: franchise-id, period: period }
      {
        base-commission: base-commission,
        percentage-commission: percentage-commission,
        bonus-commission: bonus-commission,
        penalty-deduction: penalty-deduction,
        total-due: total-due,
        calculation-date: stacks-block-height,
        calculated-by: tx-sender
      }
    )
    
    (ok total-due)
  )
)

;; Process royalty payment
(define-public (process-payment
  (franchise-id uint)
  (period uint)
  (amount uint)
  (payment-method (string-ascii 30))
  (transaction-hash (string-ascii 100))
)
  (let (
    (payment-id (var-get next-payment-id))
    (franchise (unwrap! (map-get? franchise-accounts { franchise-id: franchise-id }) err-not-found))
    (commission (unwrap! (map-get? commission-calculations { franchise-id: franchise-id, period: period }) err-not-found))
    (is-overdue (is-payment-overdue franchise-id stacks-block-height))
    (late-penalty (if is-overdue (calculate-late-penalty amount u1 u50) u0))
    (total-amount (+ amount late-penalty))
  )
    (asserts! (or (is-contract-admin tx-sender) (is-franchise-owner franchise-id tx-sender)) err-insufficient-permissions)
    (asserts! (>= amount (get total-due commission)) err-invalid-amount)
    
    ;; Record payment
    (map-set royalty-payments
      { payment-id: payment-id }
      {
        franchise-id: franchise-id,
        period: period,
        amount: amount,
        fee-type: "royalty",
        payment-date: stacks-block-height,
        payment-method: payment-method,
        transaction-hash: transaction-hash,
        status: "completed",
        late-penalty: late-penalty
      }
    )
    
    ;; Update franchise payment records
    (map-set franchise-accounts
      { franchise-id: franchise-id }
      (merge franchise {
        total-royalties-paid: (+ (get total-royalties-paid franchise) amount),
        last-payment-block: stacks-block-height
      })
    )
    
    ;; Update total collected royalties
    (var-set total-collected-royalties (+ (var-get total-collected-royalties) amount))
    
    ;; Update next payment due date
    (match (map-get? payment-schedules { franchise-id: franchise-id })
      schedule
      (map-set payment-schedules
        { franchise-id: franchise-id }
        (merge schedule {
          next-due-date: (+ stacks-block-height u4320) ;; Next month
        })
      )
      false
    )
    
    (var-set next-payment-id (+ payment-id u1))
    (ok payment-id)
  )
)

;; Generate financial summary
(define-public (generate-financial-summary
  (franchise-id uint)
  (year uint)
)
  (let (
    (franchise (unwrap! (map-get? franchise-accounts { franchise-id: franchise-id }) err-not-found))
  )
    (asserts! (or (is-contract-admin tx-sender) (is-franchise-owner franchise-id tx-sender)) err-insufficient-permissions)
    
    (map-set financial-summaries
      { franchise-id: franchise-id, year: year }
      {
        total-revenue: (get total-revenue-reported franchise),
        total-royalties-paid: (get total-royalties-paid franchise),
        average-monthly-revenue: (/ (get total-revenue-reported franchise) u12),
        compliance-score: u85, ;; Simplified - would calculate based on payment history
        payment-timeliness-score: u90, ;; Simplified - would calculate based on payment dates
        growth-rate: u15 ;; Simplified - would calculate based on historical data
      }
    )
    
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-franchise-account (franchise-id uint))
  (map-get? franchise-accounts { franchise-id: franchise-id })
)

(define-read-only (get-fee-structure (fee-structure-id uint))
  (map-get? fee-structures { fee-structure-id: fee-structure-id })
)

(define-read-only (get-revenue-report (franchise-id uint) (period uint))
  (map-get? revenue-reports { franchise-id: franchise-id, period: period })
)

(define-read-only (get-royalty-payment (payment-id uint))
  (map-get? royalty-payments { payment-id: payment-id })
)

(define-read-only (get-commission-calculation (franchise-id uint) (period uint))
  (map-get? commission-calculations { franchise-id: franchise-id, period: period })
)

(define-read-only (get-payment-schedule (franchise-id uint))
  (map-get? payment-schedules { franchise-id: franchise-id })
)

(define-read-only (get-financial-summary (franchise-id uint) (year uint))
  (map-get? financial-summaries { franchise-id: franchise-id, year: year })
)

(define-read-only (get-contract-stats)
  {
    admin: (var-get contract-admin),
    total-franchises: (- (var-get next-franchise-id) u1),
    total-payments: (- (var-get next-payment-id) u1),
    total-collected-royalties: (var-get total-collected-royalties),
    next-fee-structure-id: (var-get next-fee-structure-id)
  }
)

