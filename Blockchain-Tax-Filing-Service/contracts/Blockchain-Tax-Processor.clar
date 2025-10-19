;; Decentralized Cryptocurrency Tax Compliance System
;; A blockchain-based tax automation platform that enables users to record
;; cryptocurrency transactions, calculate capital gains/losses, and file
;; tax returns with built-in compliance tracking and authorized CPA support.
;; Supports short-term and long-term capital gains taxation with STX payment.

;; ERROR CONSTANTS
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-RESOURCE-NOT-FOUND (err u101))
(define-constant ERR-DUPLICATE-ENTRY (err u102))
(define-constant ERR-INVALID-AMOUNT-VALUE (err u103))
(define-constant ERR-INVALID-TAX-YEAR (err u104))
(define-constant ERR-PERMISSION-DENIED (err u105))
(define-constant ERR-TAX-RETURN-ALREADY-FILED (err u106))
(define-constant ERR-TRANSACTION-ALREADY-PROCESSED (err u107))
(define-constant ERR-USER-NOT-REGISTERED (err u108))
(define-constant ERR-INVALID-TIMESTAMP (err u109))
(define-constant ERR-INVALID-RATE (err u110))
(define-constant ERR-INVALID-FEE (err u111))
(define-constant ERR-INVALID-TRANSACTION-ID (err u112))
(define-constant ERR-INVALID-PRINCIPAL (err u113))
(define-constant ERR-INVALID-CATEGORY (err u114))

;; CONFIGURATION CONSTANTS
(define-constant deployer-address tx-sender)
(define-constant basis-points-divisor u1000)
(define-constant minimum-valid-tax-year u2020)
(define-constant maximum-valid-tax-year u2100)
(define-constant default-short-term-rate u250)  ;; 25.0% capital gains
(define-constant default-long-term-rate u150)   ;; 15.0% capital gains
(define-constant default-filing-cost u1000000)  ;; 1 STX in microSTX
(define-constant max-rate-basis-points u1000)   ;; 100% maximum
(define-constant max-fee-amount u1000000000)    ;; 1000 STX maximum
(define-constant min-timestamp u1577836800)     ;; Jan 1, 2020 in Unix time
(define-constant max-timestamp u4102444800)     ;; Jan 1, 2100 in Unix time
(define-constant max-transaction-id u1000000000) ;; Max transaction ID
(define-constant max-amount u100000000000000)    ;; Max amount value

;; STATE VARIABLES
(define-data-var capital-gains-rate-short-term uint default-short-term-rate)
(define-data-var capital-gains-rate-long-term uint default-long-term-rate)
(define-data-var tax-filing-service-fee uint default-filing-cost)

;; DATA STORAGE STRUCTURES
;; User account and activity tracking
(define-map taxpayer-accounts
  principal
  {
    is-active: bool,
    transaction-count: uint,
    most-recent-filing-year: uint
  }
)

;; Individual cryptocurrency transaction records
(define-map crypto-transaction-ledger
  { taxpayer: principal, transaction-sequence-id: uint }
  {
    transaction-category: (string-ascii 20),
    transaction-value: uint,
    execution-timestamp: uint,
    original-cost-basis: uint,
    has-been-processed: bool
  }
)

;; Annual tax return filings
(define-map annual-tax-submissions
  { taxpayer: principal, fiscal-year: uint }
  {
    aggregate-capital-gains: uint,
    aggregate-capital-losses: uint,
    short-term-capital-gains: uint,
    long-term-capital-gains: uint,
    calculated-tax-liability: uint,
    submission-block-height: uint,
    finalization-status: bool
  }
)

;; Certified public accountant authorization registry
(define-map certified-tax-professionals principal bool)

;; PRIVATE VALIDATION FUNCTIONS
(define-private (validate-timestamp (timestamp uint))
  (and (>= timestamp min-timestamp) (<= timestamp max-timestamp))
)

(define-private (validate-tax-year (year uint))
  (and (>= year minimum-valid-tax-year) (<= year maximum-valid-tax-year))
)

(define-private (validate-rate (rate uint))
  (<= rate max-rate-basis-points)
)

(define-private (validate-fee (fee uint))
  (<= fee max-fee-amount)
)

(define-private (validate-transaction-id (id uint))
  (and (> id u0) (<= id max-transaction-id))
)

(define-private (validate-amount (amount uint))
  (<= amount max-amount)
)

(define-private (validate-category (category (string-ascii 20)))
  (> (len category) u0)
)

(define-private (validate-principal-address (addr principal))
  (not (is-eq addr (as-contract tx-sender)))
)

;; READ-ONLY QUERY FUNCTIONS
(define-read-only (get-taxpayer-account-details (taxpayer-address principal))
  (ok (default-to 
    { is-active: false, transaction-count: u0, most-recent-filing-year: u0 }
    (map-get? taxpayer-accounts taxpayer-address)
  ))
)

(define-read-only (get-crypto-transaction-details 
  (taxpayer-address principal) 
  (transaction-sequence-id uint))
  (ok (map-get? crypto-transaction-ledger 
    { taxpayer: taxpayer-address, transaction-sequence-id: transaction-sequence-id }))
)

(define-read-only (get-annual-tax-submission-details 
  (taxpayer-address principal) 
  (fiscal-year uint))
  (ok (map-get? annual-tax-submissions 
    { taxpayer: taxpayer-address, fiscal-year: fiscal-year }))
)

(define-read-only (get-current-capital-gains-rates)
  (ok {
    short-term-rate: (var-get capital-gains-rate-short-term),
    long-term-rate: (var-get capital-gains-rate-long-term)
  })
)

(define-read-only (get-current-filing-service-fee)
  (ok (var-get tax-filing-service-fee))
)

(define-read-only (verify-tax-professional-authorization (professional-address principal))
  (ok (default-to false (map-get? certified-tax-professionals professional-address)))
)

(define-read-only (compute-tax-liability (capital-gain-amount uint) (is-long-term-holding bool))
  (let
    (
      (applicable-rate (if is-long-term-holding 
                        (var-get capital-gains-rate-long-term) 
                        (var-get capital-gains-rate-short-term)))
    )
    (ok (/ (* capital-gain-amount applicable-rate) basis-points-divisor))
  )
)

;; USER ACCOUNT MANAGEMENT FUNCTIONS
(define-public (create-taxpayer-account)
  (let
    (
      (sender-address tx-sender)
      (existing-account (map-get? taxpayer-accounts sender-address))
    )
    (asserts! (is-none existing-account) ERR-DUPLICATE-ENTRY)
    (ok (map-set taxpayer-accounts sender-address {
      is-active: true,
      transaction-count: u0,
      most-recent-filing-year: u0
    }))
  )
)

;; TRANSACTION RECORDING FUNCTIONS
(define-public (record-crypto-transaction 
  (transaction-sequence-id uint)
  (transaction-category (string-ascii 20))
  (transaction-value uint)
  (execution-timestamp uint)
  (original-cost-basis uint))
  (let
    (
      (sender-address tx-sender)
      (account-info (unwrap! (map-get? taxpayer-accounts sender-address) ERR-USER-NOT-REGISTERED))
      (existing-transaction (map-get? crypto-transaction-ledger 
        { taxpayer: sender-address, transaction-sequence-id: transaction-sequence-id }))
      (validated-sequence-id transaction-sequence-id)
      (validated-category transaction-category)
      (validated-value transaction-value)
      (validated-timestamp execution-timestamp)
      (validated-cost-basis original-cost-basis)
    )
    ;; Input validation
    (asserts! (validate-transaction-id validated-sequence-id) ERR-INVALID-TRANSACTION-ID)
    (asserts! (validate-category validated-category) ERR-INVALID-CATEGORY)
    (asserts! (> validated-value u0) ERR-INVALID-AMOUNT-VALUE)
    (asserts! (validate-amount validated-value) ERR-INVALID-AMOUNT-VALUE)
    (asserts! (validate-timestamp validated-timestamp) ERR-INVALID-TIMESTAMP)
    (asserts! (validate-amount validated-cost-basis) ERR-INVALID-AMOUNT-VALUE)
    (asserts! (is-none existing-transaction) ERR-DUPLICATE-ENTRY)
    
    (map-set crypto-transaction-ledger
      { taxpayer: sender-address, transaction-sequence-id: validated-sequence-id }
      {
        transaction-category: validated-category,
        transaction-value: validated-value,
        execution-timestamp: validated-timestamp,
        original-cost-basis: validated-cost-basis,
        has-been-processed: false
      }
    )
    
    (ok (map-set taxpayer-accounts sender-address
      (merge account-info { 
        transaction-count: (+ (get transaction-count account-info) u1) 
      })
    ))
  )
)

(define-public (mark-transaction-as-processed 
  (taxpayer-address principal) 
  (transaction-sequence-id uint))
  (let
    (
      (sender-address tx-sender)
      (validated-sequence-id transaction-sequence-id)
      (transaction-record (unwrap! (map-get? crypto-transaction-ledger 
        { taxpayer: taxpayer-address, transaction-sequence-id: validated-sequence-id }) 
        ERR-RESOURCE-NOT-FOUND))
      (is-authorized (or (is-eq sender-address taxpayer-address) 
                        (unwrap! (verify-tax-professional-authorization sender-address) 
                        ERR-PERMISSION-DENIED)))
    )
    ;; Input validation
    (asserts! (validate-transaction-id validated-sequence-id) ERR-INVALID-TRANSACTION-ID)
    (asserts! is-authorized ERR-PERMISSION-DENIED)
    (asserts! (not (get has-been-processed transaction-record)) ERR-TRANSACTION-ALREADY-PROCESSED)
    
    (ok (map-set crypto-transaction-ledger
      { taxpayer: taxpayer-address, transaction-sequence-id: validated-sequence-id }
      (merge transaction-record { has-been-processed: true })
    ))
  )
)

;; TAX FILING FUNCTIONS
(define-public (submit-annual-tax-return
  (fiscal-year uint)
  (aggregate-capital-gains uint)
  (aggregate-capital-losses uint)
  (short-term-capital-gains uint)
  (long-term-capital-gains uint))
  (let
    (
      (sender-address tx-sender)
      (account-info (unwrap! (map-get? taxpayer-accounts sender-address) ERR-USER-NOT-REGISTERED))
      (previous-filing (map-get? annual-tax-submissions 
        { taxpayer: sender-address, fiscal-year: fiscal-year }))
      (validated-gains aggregate-capital-gains)
      (validated-losses aggregate-capital-losses)
      (validated-short-term short-term-capital-gains)
      (validated-long-term long-term-capital-gains)
      (short-term-tax-amount (unwrap-panic (compute-tax-liability validated-short-term false)))
      (long-term-tax-amount (unwrap-panic (compute-tax-liability validated-long-term true)))
      (total-tax-liability (+ short-term-tax-amount long-term-tax-amount))
    )
    ;; Input validation
    (asserts! (is-none previous-filing) ERR-TAX-RETURN-ALREADY-FILED)
    (asserts! (validate-tax-year fiscal-year) ERR-INVALID-TAX-YEAR)
    (asserts! (validate-amount validated-gains) ERR-INVALID-AMOUNT-VALUE)
    (asserts! (validate-amount validated-losses) ERR-INVALID-AMOUNT-VALUE)
    (asserts! (validate-amount validated-short-term) ERR-INVALID-AMOUNT-VALUE)
    (asserts! (validate-amount validated-long-term) ERR-INVALID-AMOUNT-VALUE)
    
    (try! (stx-transfer? (var-get tax-filing-service-fee) sender-address deployer-address))
    
    (map-set annual-tax-submissions
      { taxpayer: sender-address, fiscal-year: fiscal-year }
      {
        aggregate-capital-gains: validated-gains,
        aggregate-capital-losses: validated-losses,
        short-term-capital-gains: validated-short-term,
        long-term-capital-gains: validated-long-term,
        calculated-tax-liability: total-tax-liability,
        submission-block-height: stacks-block-height,
        finalization-status: false
      }
    )
    
    (ok (map-set taxpayer-accounts sender-address
      (merge account-info { most-recent-filing-year: fiscal-year })
    ))
  )
)

(define-public (finalize-tax-return-submission 
  (taxpayer-address principal) 
  (fiscal-year uint))
  (let
    (
      (sender-address tx-sender)
      (filing-record (unwrap! (map-get? annual-tax-submissions 
        { taxpayer: taxpayer-address, fiscal-year: fiscal-year }) 
        ERR-RESOURCE-NOT-FOUND))
      (is-authorized (or (is-eq sender-address taxpayer-address) 
                        (unwrap! (verify-tax-professional-authorization sender-address) 
                        ERR-PERMISSION-DENIED)))
    )
    ;; Input validation
    (asserts! (validate-tax-year fiscal-year) ERR-INVALID-TAX-YEAR)
    (asserts! is-authorized ERR-PERMISSION-DENIED)
    (asserts! (not (get finalization-status filing-record)) ERR-DUPLICATE-ENTRY)
    
    (ok (map-set annual-tax-submissions
      { taxpayer: taxpayer-address, fiscal-year: fiscal-year }
      (merge filing-record { finalization-status: true })
    ))
  )
)

;; ADMINISTRATIVE CONFIGURATION FUNCTIONS
(define-public (update-short-term-capital-gains-rate (new-rate-in-basis-points uint))
  (let
    (
      (validated-rate new-rate-in-basis-points)
    )
    (asserts! (is-eq tx-sender deployer-address) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-rate validated-rate) ERR-INVALID-RATE)
    (ok (var-set capital-gains-rate-short-term validated-rate))
  )
)

(define-public (update-long-term-capital-gains-rate (new-rate-in-basis-points uint))
  (let
    (
      (validated-rate new-rate-in-basis-points)
    )
    (asserts! (is-eq tx-sender deployer-address) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-rate validated-rate) ERR-INVALID-RATE)
    (ok (var-set capital-gains-rate-long-term validated-rate))
  )
)

(define-public (update-filing-service-fee (new-fee-in-microstx uint))
  (let
    (
      (validated-fee new-fee-in-microstx)
    )
    (asserts! (is-eq tx-sender deployer-address) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-fee validated-fee) ERR-INVALID-FEE)
    (ok (var-set tax-filing-service-fee validated-fee))
  )
)

(define-public (authorize-tax-professional (professional-address principal))
  (let
    (
      (validated-address professional-address)
    )
    (asserts! (is-eq tx-sender deployer-address) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-principal-address validated-address) ERR-INVALID-PRINCIPAL)
    (ok (map-set certified-tax-professionals validated-address true))
  )
)

(define-public (revoke-tax-professional-authorization (professional-address principal))
  (let
    (
      (validated-address professional-address)
    )
    (asserts! (is-eq tx-sender deployer-address) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-principal-address validated-address) ERR-INVALID-PRINCIPAL)
    (ok (map-set certified-tax-professionals validated-address false))
  )
)

;; CONTRACT INITIALIZATION
(begin
  (map-set certified-tax-professionals deployer-address true)
)