;; Student Loan Management Platform
;; A blockchain-based system for transparent student loan tracking and repayment management

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-loan-not-found (err u102))
(define-constant err-invalid-loan-status (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-invalid-interest-rate (err u105))
(define-constant err-invalid-duration (err u106))
(define-constant err-payment-too-small (err u107))
(define-constant err-loan-already-paid (err u108))
(define-constant err-insufficient-balance (err u109))
(define-constant err-invalid-borrower (err u110))
(define-constant err-payment-not-found (err u111))
(define-constant err-loan-not-active (err u112))
(define-constant err-invalid-grace-period (err u113))

;; Loan status codes
(define-constant status-pending u0)
(define-constant status-active u1)
(define-constant status-paid u2)
(define-constant status-defaulted u3)
(define-constant status-cancelled u4)

;; Platform configuration
(define-constant min-loan-amount u100000000) ;; 100 STX minimum
(define-constant max-loan-amount u1000000000000) ;; 1,000,000 STX maximum
(define-constant min-interest-rate u100) ;; 1% (in basis points)
(define-constant max-interest-rate u2000) ;; 20% (in basis points)
(define-constant min-duration u6) ;; 6 months minimum
(define-constant max-duration u360) ;; 30 years maximum
(define-constant basis-points u10000) ;; For percentage calculations

;; Data Variables
(define-data-var loan-id-nonce uint u0)
(define-data-var payment-id-nonce uint u0)
(define-data-var platform-fee-percentage uint u200) ;; 2% platform fee
(define-data-var grace-period-days uint u30) ;; 30 days grace period
(define-data-var total-loans-originated uint u0)
(define-data-var total-payments-processed uint u0)
(define-data-var accumulated-platform-fees uint u0)

;; Data Maps
(define-map loans
  uint
  {
    borrower: principal,
    lender: principal,
    principal-amount: uint,
    interest-rate: uint,
    duration-months: uint,
    monthly-payment: uint,
    total-payments-required: uint,
    payments-made: uint,
    outstanding-balance: uint,
    origination-block: uint,
    last-payment-block: uint,
    status: uint,
    total-interest-paid: uint,
    total-amount-paid: uint
  }
)

(define-map payments
  uint
  {
    loan-id: uint,
    payment-amount: uint,
    principal-paid: uint,
    interest-paid: uint,
    remaining-balance: uint,
    payment-block: uint,
    payment-number: uint
  }
)

(define-map borrower-loans
  principal
  (list 100 uint)
)

(define-map lender-loans
  principal
  (list 100 uint)
)

(define-map loan-payment-history
  uint
  (list 500 uint)
)

;; Private Helper Functions

;; Calculate monthly payment using amortization formula
(define-private (calculate-monthly-payment (principal uint) (annual-rate uint) (months uint))
  (let
    (
      (monthly-rate (/ (* annual-rate u100) (* basis-points u12)))
      (numerator (* principal monthly-rate))
      (denominator (- u100000000 (pow (- u100000000 monthly-rate) months)))
    )
    (if (is-eq monthly-rate u0)
      (/ principal months)
      (/ (* numerator u100000000) denominator)
    )
  )
)

;; Calculate interest for current period
(define-private (calculate-interest (balance uint) (annual-rate uint))
  (/ (* balance annual-rate) (* basis-points u12))
)

;; Check if loan is overdue
(define-private (is-loan-overdue (loan-id uint))
  (match (map-get? loans loan-id)
    loan
    (let
      (
        (blocks-since-last-payment (- stacks-block-height (get last-payment-block loan)))
        (blocks-per-month u4320) ;; Approximately 30 days
        (grace-blocks (* (var-get grace-period-days) u144))
      )
      (> blocks-since-last-payment (+ blocks-per-month grace-blocks))
    )
    false
  )
)

;; Get next loan ID
(define-private (get-next-loan-id)
  (let
    (
      (current-id (var-get loan-id-nonce))
    )
    (var-set loan-id-nonce (+ current-id u1))
    current-id
  )
)

;; Get next payment ID
(define-private (get-next-payment-id)
  (let
    (
      (current-id (var-get payment-id-nonce))
    )
    (var-set payment-id-nonce (+ current-id u1))
    current-id
  )
)

;; Add loan to borrower's list
(define-private (add-loan-to-borrower (borrower principal) (loan-id uint))
  (let
    (
      (current-loans (default-to (list) (map-get? borrower-loans borrower)))
    )
    (map-set borrower-loans borrower (unwrap-panic (as-max-len? (append current-loans loan-id) u100)))
  )
)

;; Add loan to lender's list
(define-private (add-loan-to-lender (lender principal) (loan-id uint))
  (let
    (
      (current-loans (default-to (list) (map-get? lender-loans lender)))
    )
    (map-set lender-loans lender (unwrap-panic (as-max-len? (append current-loans loan-id) u100)))
  )
)

;; Add payment to loan history
(define-private (add-payment-to-history (loan-id uint) (payment-id uint))
  (let
    (
      (current-history (default-to (list) (map-get? loan-payment-history loan-id)))
    )
    (map-set loan-payment-history loan-id (unwrap-panic (as-max-len? (append current-history payment-id) u500)))
  )
)

;; Public Functions

;; Originate a new loan
(define-public (originate-loan 
  (borrower principal)
  (principal-amount uint)
  (annual-interest-rate uint)
  (duration-months uint))
  (let
    (
      (loan-id (get-next-loan-id))
      (monthly-payment (calculate-monthly-payment principal-amount annual-interest-rate duration-months))
    )
    ;; Validate inputs
    (asserts! (>= principal-amount min-loan-amount) err-invalid-amount)
    (asserts! (<= principal-amount max-loan-amount) err-invalid-amount)
    (asserts! (>= annual-interest-rate min-interest-rate) err-invalid-interest-rate)
    (asserts! (<= annual-interest-rate max-interest-rate) err-invalid-interest-rate)
    (asserts! (>= duration-months min-duration) err-invalid-duration)
    (asserts! (<= duration-months max-duration) err-invalid-duration)
    (asserts! (not (is-eq borrower tx-sender)) err-invalid-borrower)
    
    ;; Create loan record
    (map-set loans loan-id
      {
        borrower: borrower,
        lender: tx-sender,
        principal-amount: principal-amount,
        interest-rate: annual-interest-rate,
        duration-months: duration-months,
        monthly-payment: monthly-payment,
        total-payments-required: duration-months,
        payments-made: u0,
        outstanding-balance: principal-amount,
        origination-block: stacks-block-height,
        last-payment-block: stacks-block-height,
        status: status-active,
        total-interest-paid: u0,
        total-amount-paid: u0
      }
    )
    
    ;; Add to borrower and lender lists
    (add-loan-to-borrower borrower loan-id)
    (add-loan-to-lender tx-sender loan-id)
    
    ;; Update counters
    (var-set total-loans-originated (+ (var-get total-loans-originated) u1))
    
    (ok loan-id)
  )
)

;; Make a payment on a loan
(define-public (make-payment (loan-id uint) (payment-amount uint))
  (let
    (
      (loan (unwrap! (map-get? loans loan-id) err-loan-not-found))
      (payment-id (get-next-payment-id))
      (current-balance (get outstanding-balance loan))
      (interest-due (calculate-interest current-balance (get interest-rate loan)))
      (principal-payment (if (> payment-amount interest-due) (- payment-amount interest-due) u0))
      (new-balance (if (>= principal-payment current-balance) u0 (- current-balance principal-payment)))
      (platform-fee (/ (* payment-amount (var-get platform-fee-percentage)) basis-points))
      (lender-payment (- payment-amount platform-fee))
    )
    ;; Validations
    (asserts! (is-eq (get borrower loan) tx-sender) err-not-authorized)
    (asserts! (is-eq (get status loan) status-active) err-loan-not-active)
    (asserts! (> payment-amount u0) err-invalid-amount)
    (asserts! (> current-balance u0) err-loan-already-paid)
    
    ;; Transfer payment from borrower to lender
    (try! (stx-transfer? lender-payment tx-sender (get lender loan)))
    
    ;; Collect platform fee
    (try! (stx-transfer? platform-fee tx-sender contract-owner))
    (var-set accumulated-platform-fees (+ (var-get accumulated-platform-fees) platform-fee))
    
    ;; Record payment
    (map-set payments payment-id
      {
        loan-id: loan-id,
        payment-amount: payment-amount,
        principal-paid: principal-payment,
        interest-paid: interest-due,
        remaining-balance: new-balance,
        payment-block: stacks-block-height,
        payment-number: (+ (get payments-made loan) u1)
      }
    )
    
    ;; Update loan record
    (map-set loans loan-id (merge loan
      {
        payments-made: (+ (get payments-made loan) u1),
        outstanding-balance: new-balance,
        last-payment-block: stacks-block-height,
        total-interest-paid: (+ (get total-interest-paid loan) interest-due),
        total-amount-paid: (+ (get total-amount-paid loan) payment-amount),
        status: (if (is-eq new-balance u0) status-paid status-active)
      }
    ))
    
    ;; Add to payment history
    (add-payment-to-history loan-id payment-id)
    
    ;; Update counter
    (var-set total-payments-processed (+ (var-get total-payments-processed) u1))
    
    (ok payment-id)
  )
)

;; Pay off entire loan early
(define-public (payoff-loan (loan-id uint))
  (let
    (
      (loan (unwrap! (map-get? loans loan-id) err-loan-not-found))
      (outstanding (get outstanding-balance loan))
      (interest-due (calculate-interest outstanding (get interest-rate loan)))
      (total-payoff (+ outstanding interest-due))
    )
    (asserts! (is-eq (get borrower loan) tx-sender) err-not-authorized)
    (asserts! (is-eq (get status loan) status-active) err-loan-not-active)
    (asserts! (> outstanding u0) err-loan-already-paid)
    
    ;; Make final payment
    (make-payment loan-id total-payoff)
  )
)

;; Mark loan as defaulted (lender or admin only)
(define-public (mark-loan-defaulted (loan-id uint))
  (let
    (
      (loan (unwrap! (map-get? loans loan-id) err-loan-not-found))
    )
    (asserts! (or (is-eq tx-sender (get lender loan)) (is-eq tx-sender contract-owner)) err-not-authorized)
    (asserts! (is-eq (get status loan) status-active) err-invalid-loan-status)
    (asserts! (is-loan-overdue loan-id) err-invalid-loan-status)
    
    (map-set loans loan-id (merge loan { status: status-defaulted }))
    (ok true)
  )
)

;; Cancel a pending loan (lender only, before activation)
(define-public (cancel-loan (loan-id uint))
  (let
    (
      (loan (unwrap! (map-get? loans loan-id) err-loan-not-found))
    )
    (asserts! (is-eq tx-sender (get lender loan)) err-not-authorized)
    (asserts! (is-eq (get status loan) status-pending) err-invalid-loan-status)
    
    (map-set loans loan-id (merge loan { status: status-cancelled }))
    (ok true)
  )
)

;; Admin function: Update platform fee
(define-public (update-platform-fee (new-fee-percentage uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee-percentage u1000) err-invalid-amount) ;; Max 10%
    (var-set platform-fee-percentage new-fee-percentage)
    (ok true)
  )
)

;; Admin function: Update grace period
(define-public (update-grace-period (new-days uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-days u90) err-invalid-grace-period) ;; Max 90 days
    (var-set grace-period-days new-days)
    (ok true)
  )
)

;; Read-only Functions

;; Get loan details
(define-read-only (get-loan (loan-id uint))
  (map-get? loans loan-id)
)

;; Get payment details
(define-read-only (get-payment (payment-id uint))
  (map-get? payments payment-id)
)

;; Get borrower's loans
(define-read-only (get-borrower-loans (borrower principal))
  (default-to (list) (map-get? borrower-loans borrower))
)

;; Get lender's loans
(define-read-only (get-lender-loans (lender principal))
  (default-to (list) (map-get? lender-loans lender))
)

;; Get loan payment history
(define-read-only (get-loan-payments (loan-id uint))
  (default-to (list) (map-get? loan-payment-history loan-id))
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-loans: (var-get total-loans-originated),
    total-payments: (var-get total-payments-processed),
    platform-fees: (var-get accumulated-platform-fees),
    current-fee-rate: (var-get platform-fee-percentage),
    grace-period: (var-get grace-period-days)
  }
)

;; Check if loan is overdue (public)
(define-read-only (check-loan-status (loan-id uint))
  (match (map-get? loans loan-id)
    loan
    (ok {
      status: (get status loan),
      is-overdue: (is-loan-overdue loan-id),
      payments-made: (get payments-made loan),
      payments-required: (get total-payments-required loan),
      outstanding-balance: (get outstanding-balance loan)
    })
    err-loan-not-found
  )
)

;; Calculate remaining payments
(define-read-only (get-remaining-payments (loan-id uint))
  (match (map-get? loans loan-id)
    loan
    (ok {
      payments-remaining: (- (get total-payments-required loan) (get payments-made loan)),
      outstanding-balance: (get outstanding-balance loan),
      monthly-payment: (get monthly-payment loan),
      estimated-payoff-amount: (+ (get outstanding-balance loan) 
        (calculate-interest (get outstanding-balance loan) (get interest-rate loan)))
    })
    err-loan-not-found
  )
)

;; title: student-loan-manager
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

