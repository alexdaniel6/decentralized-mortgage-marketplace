;; title: mortgage-match
;; version:
;; summary:
;; description:

;; traits
;; Mortgage Match Smart Contract
;; Decentralized P2P Mortgage Lending Platform
;; Connects homebuyers directly with investors through automated underwriting

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED u100)
(define-constant ERR_INVALID_STATUS u101)
(define-constant ERR_INSUFFICIENT_FUNDS u102)
(define-constant ERR_ALREADY_EXISTS u103)
(define-constant ERR_NOT_FOUND u104)
(define-constant ERR_EXPIRED u105)
(define-constant ERR_INVALID_AMOUNT u106)
(define-constant ERR_INVALID_TERMS u107)
(define-constant ERR_CREDIT_SCORE_TOO_LOW u108)
(define-constant ERR_DEBT_TO_INCOME_TOO_HIGH u109)
(define-constant ERR_PROPERTY_VALUE_INVALID u110)

;; Loan Status Types
(define-constant STATUS_PENDING u0)
(define-constant STATUS_APPROVED u1)
(define-constant STATUS_REJECTED u2)
(define-constant STATUS_FUNDED u3)
(define-constant STATUS_ACTIVE u4)
(define-constant STATUS_PAID_OFF u5)
(define-constant STATUS_DEFAULTED u6)
(define-constant STATUS_FORECLOSED u7)

;; Credit Score Tiers
(define-constant CREDIT_EXCELLENT u800)
(define-constant CREDIT_GOOD u700)
(define-constant CREDIT_FAIR u600)
(define-constant CREDIT_POOR u500)

;; Risk Levels
(define-constant RISK_LOW u1)
(define-constant RISK_MEDIUM u2)
(define-constant RISK_HIGH u3)
(define-constant RISK_VERY_HIGH u4)

;; Data Variables
(define-data-var next-loan-id uint u1)
(define-data-var next-investor-id uint u1)
(define-data-var total-loans-originated uint u0)
(define-data-var total-loan-value uint u0)
(define-data-var platform-fee-rate uint u50) ;; 0.5% in basis points

;; Borrower Profile
(define-map borrower-profiles
  principal
  {
    credit-score: uint,
    annual-income: uint,
    employment-verified: bool,
    debt-to-income-ratio: uint, ;; in basis points (3000 = 30%)
    loan-history: (list 5 uint), ;; loan IDs
    created-at: uint,
    updated-at: uint
  }
)

;; Investor Profile
(define-map investor-profiles
  { investor-id: uint }
  {
    investor-address: principal,
    minimum-credit-score: uint,
    maximum-risk-level: uint,
    preferred-loan-amount-min: uint,
    preferred-loan-amount-max: uint,
    available-funds: uint,
    total-invested: uint,
    active-loans: (list 10 uint),
    created-at: uint
  }
)

;; Mortgage Loan Applications
(define-map mortgage-loans
  { loan-id: uint }
  {
    borrower: principal,
    property-address: (string-ascii 200),
    property-value: uint,
    loan-amount: uint,
    interest-rate: uint, ;; in basis points (500 = 5%)
    loan-term-months: uint,
    monthly-payment: uint,
    down-payment: uint,
    loan-to-value-ratio: uint, ;; in basis points
    credit-score: uint,
    debt-to-income: uint,
    employment-income: uint,
    property-type: (string-ascii 50),
    purpose: (string-ascii 50), ;; purchase, refinance, etc.
    status: uint,
    risk-assessment: uint,
    created-at: uint,
    approved-at: (optional uint),
    funded-at: (optional uint)
  }
)

;; Loan Funding
(define-map loan-funding
  { loan-id: uint }
  {
    total-funded: uint,
    funding-complete: bool,
    investor-contributions: (list 10 { investor: uint, amount: uint }),
    escrow-address: (optional principal),
    funding-deadline: uint
  }
)

;; Property Valuations
(define-map property-valuations
  { property-address: (string-ascii 200) }
  {
    estimated-value: uint,
    comparable-sales: (list 3 uint), ;; comparable property values
    valuation-date: uint,
    confidence-score: uint, ;; 1-100
    appraiser: principal,
    neighborhood-data: (string-ascii 100)
  }
)

;; Loan Payments
(define-map loan-payments
  { loan-id: uint, payment-id: uint }
  {
    amount: uint,
    payment-date: uint,
    principal-amount: uint,
    interest-amount: uint,
    escrow-amount: uint,
    late-fee: uint,
    payment-method: (string-ascii 50)
  }
)

;; Escrow Accounts
(define-map escrow-accounts
  { loan-id: uint }
  {
    balance: uint,
    property-taxes: uint,
    insurance-premium: uint,
    pmi-premium: uint,
    last-payment-date: uint,
    next-payment-due: uint
  }
)

;; Loan Performance Metrics
(define-map loan-metrics
  { loan-id: uint }
  {
    payments-made: uint,
    payments-missed: uint,
    current-balance: uint,
    days-delinquent: uint,
    last-payment-date: uint,
    next-payment-due: uint,
    total-interest-paid: uint
  }
)

;; Platform Statistics
(define-map platform-stats
  { period: (string-ascii 20) }
  {
    loans-originated: uint,
    total-volume: uint,
    average-interest-rate: uint,
    default-rate: uint, ;; in basis points
    investor-returns: uint ;; average return in basis points
  }
)

;; Authorized Appraisers
(define-map authorized-appraisers principal bool)

;; Payment tracking
(define-map loan-payment-counter uint uint)

;; Read-only Functions

;; Get borrower profile
(define-read-only (get-borrower-profile (borrower principal))
  (map-get? borrower-profiles borrower)
)

;; Get investor profile
(define-read-only (get-investor-profile (investor-id uint))
  (map-get? investor-profiles { investor-id: investor-id })
)

;; Get mortgage loan details
(define-read-only (get-mortgage-loan (loan-id uint))
  (map-get? mortgage-loans { loan-id: loan-id })
)

;; Get loan funding details
(define-read-only (get-loan-funding (loan-id uint))
  (map-get? loan-funding { loan-id: loan-id })
)

;; Get property valuation
(define-read-only (get-property-valuation (property-address (string-ascii 200)))
  (map-get? property-valuations { property-address: property-address })
)

;; Get loan payment
(define-read-only (get-loan-payment (loan-id uint) (payment-id uint))
  (map-get? loan-payments { loan-id: loan-id, payment-id: payment-id })
)

;; Get loan performance metrics
(define-read-only (get-loan-metrics (loan-id uint))
  (map-get? loan-metrics { loan-id: loan-id })
)

;; Calculate loan-to-value ratio
(define-read-only (calculate-ltv (loan-amount uint) (property-value uint))
  (if (> property-value u0)
    (/ (* loan-amount u10000) property-value)
    u0
  )
)

;; Calculate monthly payment (simplified)
(define-read-only (calculate-monthly-payment (loan-amount uint) (interest-rate uint) (term-months uint))
  (if (and (> loan-amount u0) (> term-months u0))
    (let
      (
        (monthly-rate (/ interest-rate u120000)) ;; annual rate to monthly
        (payment-factor (/ u1 term-months))
      )
      ;; Simplified calculation for demo purposes
      (+ (/ loan-amount term-months) (/ (* loan-amount interest-rate) u120000))
    )
    u0
  )
)

;; Assess credit risk
(define-read-only (assess-risk (credit-score uint) (debt-to-income uint) (ltv uint))
  (if (and (>= credit-score CREDIT_EXCELLENT) (<= debt-to-income u2800) (<= ltv u8000))
    RISK_LOW
    (if (and (>= credit-score CREDIT_GOOD) (<= debt-to-income u3600) (<= ltv u9000))
      RISK_MEDIUM
      (if (and (>= credit-score CREDIT_FAIR) (<= debt-to-income u4300) (<= ltv u9500))
        RISK_HIGH
        RISK_VERY_HIGH
      )
    )
  )
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-loans: (- (var-get next-loan-id) u1),
    total-volume: (var-get total-loan-value),
    platform-fee-rate: (var-get platform-fee-rate)
  }
)

;; Public Functions

;; Register as borrower
(define-public (register-borrower
  (credit-score uint)
  (annual-income uint)
  (employment-verified bool)
  (debt-to-income-ratio uint)
  )
  (let
    (
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
    )
    (begin
      ;; Verify credit score is reasonable
      (asserts! (and (>= credit-score u300) (<= credit-score u850)) (err ERR_INVALID_AMOUNT))
      ;; Verify income is positive
      (asserts! (> annual-income u0) (err ERR_INVALID_AMOUNT))
      ;; Verify debt-to-income ratio is reasonable
      (asserts! (<= debt-to-income-ratio u10000) (err ERR_DEBT_TO_INCOME_TOO_HIGH))
      
      ;; Create borrower profile
      (map-set borrower-profiles
        tx-sender
        {
          credit-score: credit-score,
          annual-income: annual-income,
          employment-verified: employment-verified,
          debt-to-income-ratio: debt-to-income-ratio,
          loan-history: (list),
          created-at: current-time,
          updated-at: current-time
        }
      )
      
      (ok true)
    )
  )
)

;; Register as investor
(define-public (register-investor
  (minimum-credit-score uint)
  (maximum-risk-level uint)
  (preferred-loan-amount-min uint)
  (preferred-loan-amount-max uint)
  (available-funds uint)
  )
  (let
    (
      (investor-id (var-get next-investor-id))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
    )
    (begin
      ;; Verify risk level is valid
      (asserts! (<= maximum-risk-level RISK_VERY_HIGH) (err ERR_INVALID_AMOUNT))
      ;; Verify loan amounts are reasonable
      (asserts! (<= preferred-loan-amount-min preferred-loan-amount-max) (err ERR_INVALID_AMOUNT))
      
      ;; Create investor profile
      (map-set investor-profiles
        { investor-id: investor-id }
        {
          investor-address: tx-sender,
          minimum-credit-score: minimum-credit-score,
          maximum-risk-level: maximum-risk-level,
          preferred-loan-amount-min: preferred-loan-amount-min,
          preferred-loan-amount-max: preferred-loan-amount-max,
          available-funds: available-funds,
          total-invested: u0,
          active-loans: (list),
          created-at: current-time
        }
      )
      
      ;; Update investor counter
      (var-set next-investor-id (+ investor-id u1))
      
      (ok investor-id)
    )
  )
)

;; Submit property valuation (authorized appraisers only)
(define-public (submit-property-valuation
  (property-address (string-ascii 200))
  (estimated-value uint)
  (comparable-sales (list 3 uint))
  (confidence-score uint)
  (neighborhood-data (string-ascii 100))
  )
  (let
    (
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
    )
    (begin
      ;; Verify appraiser is authorized
      (asserts! (default-to false (map-get? authorized-appraisers tx-sender)) (err ERR_NOT_AUTHORIZED))
      ;; Verify estimated value is positive
      (asserts! (> estimated-value u0) (err ERR_INVALID_AMOUNT))
      ;; Verify confidence score is valid
      (asserts! (and (>= confidence-score u1) (<= confidence-score u100)) (err ERR_INVALID_AMOUNT))
      
      ;; Record property valuation
      (map-set property-valuations
        { property-address: property-address }
        {
          estimated-value: estimated-value,
          comparable-sales: comparable-sales,
          valuation-date: current-time,
          confidence-score: confidence-score,
          appraiser: tx-sender,
          neighborhood-data: neighborhood-data
        }
      )
      
      (ok true)
    )
  )
)

;; Submit mortgage application
(define-public (submit-mortgage-application
  (property-address (string-ascii 200))
  (property-value uint)
  (loan-amount uint)
  (down-payment uint)
  (loan-term-months uint)
  (property-type (string-ascii 50))
  (purpose (string-ascii 50))
  )
  (let
    (
      (loan-id (var-get next-loan-id))
      (borrower-profile (unwrap! (get-borrower-profile tx-sender) (err ERR_NOT_FOUND)))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
      (ltv-ratio (calculate-ltv loan-amount property-value))
      (risk-level (assess-risk (get credit-score borrower-profile) (get debt-to-income-ratio borrower-profile) ltv-ratio))
      (base-interest-rate (+ u400 (* risk-level u25))) ;; 4% base + risk premium
      (monthly-payment (calculate-monthly-payment loan-amount base-interest-rate loan-term-months))
    )
    (begin
      ;; Verify borrower is registered
      (asserts! (is-some (get-borrower-profile tx-sender)) (err ERR_NOT_FOUND))
      ;; Verify loan amount is positive
      (asserts! (> loan-amount u0) (err ERR_INVALID_AMOUNT))
      ;; Verify property value is positive
      (asserts! (> property-value u0) (err ERR_PROPERTY_VALUE_INVALID))
      ;; Verify down payment is sufficient
      (asserts! (>= down-payment (/ (* property-value u500) u10000)) (err ERR_INVALID_AMOUNT)) ;; min 5%
      ;; Verify loan term is reasonable
      (asserts! (and (>= loan-term-months u60) (<= loan-term-months u360)) (err ERR_INVALID_TERMS))
      ;; Verify credit score meets minimum
      (asserts! (>= (get credit-score borrower-profile) CREDIT_POOR) (err ERR_CREDIT_SCORE_TOO_LOW))
      
      ;; Create mortgage loan application
      (map-set mortgage-loans
        { loan-id: loan-id }
        {
          borrower: tx-sender,
          property-address: property-address,
          property-value: property-value,
          loan-amount: loan-amount,
          interest-rate: base-interest-rate,
          loan-term-months: loan-term-months,
          monthly-payment: monthly-payment,
          down-payment: down-payment,
          loan-to-value-ratio: ltv-ratio,
          credit-score: (get credit-score borrower-profile),
          debt-to-income: (get debt-to-income-ratio borrower-profile),
          employment-income: (get annual-income borrower-profile),
          property-type: property-type,
          purpose: purpose,
          status: STATUS_PENDING,
          risk-assessment: risk-level,
          created-at: current-time,
          approved-at: none,
          funded-at: none
        }
      )
      
      ;; Initialize loan metrics
      (map-set loan-metrics
        { loan-id: loan-id }
        {
          payments-made: u0,
          payments-missed: u0,
          current-balance: loan-amount,
          days-delinquent: u0,
          last-payment-date: u0,
          next-payment-due: (+ current-time u2592000), ;; 30 days from now
          total-interest-paid: u0
        }
      )
      
      ;; Initialize payment counter
      (map-set loan-payment-counter loan-id u0)
      
      ;; Update loan counter
      (var-set next-loan-id (+ loan-id u1))
      
      (ok loan-id)
    )
  )
)

;; Approve loan (for demo - in production would be automated)
(define-public (approve-loan (loan-id uint))
  (let
    (
      (loan (unwrap! (get-mortgage-loan loan-id) (err ERR_NOT_FOUND)))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
    )
    (begin
      ;; For demo purposes, allow contract owner to approve loans
      (asserts! (is-eq tx-sender CONTRACT_OWNER) (err ERR_NOT_AUTHORIZED))
      ;; Verify loan is in pending status
      (asserts! (is-eq (get status loan) STATUS_PENDING) (err ERR_INVALID_STATUS))
      
      ;; Update loan status to approved
      (map-set mortgage-loans
        { loan-id: loan-id }
        (merge loan {
          status: STATUS_APPROVED,
          approved-at: (some current-time)
        })
      )
      
      ;; Initialize loan funding
      (map-set loan-funding
        { loan-id: loan-id }
        {
          total-funded: u0,
          funding-complete: false,
          investor-contributions: (list),
          escrow-address: none,
          funding-deadline: (+ current-time u1209600) ;; 14 days to fund
        }
      )
      
      ;; Update platform stats
      (var-set total-loans-originated (+ (var-get total-loans-originated) u1))
      (var-set total-loan-value (+ (var-get total-loan-value) (get loan-amount loan)))
      
      (ok true)
    )
  )
)

;; Authorize appraiser
(define-public (authorize-appraiser (appraiser principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) (err ERR_NOT_AUTHORIZED))
    (ok (map-set authorized-appraisers appraiser true))
  )
)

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

