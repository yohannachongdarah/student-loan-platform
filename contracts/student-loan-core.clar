;; Student Loan Platform with Income Sharing Agreement (ISA)
;; A DeFi solution for educational financing based on future income sharing

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-LOAN-NOT-FOUND (err u101))
(define-constant ERR-INVALID-AMOUNT (err u102))
(define-constant ERR-INVALID-PERCENTAGE (err u103))
(define-constant ERR-INVALID-STATUS (err u104))
(define-constant ERR-INSUFFICIENT-BALANCE (err u105))
(define-constant ERR-ALREADY-FUNDED (err u106))
(define-constant ERR-NOT-FUNDED (err u107))
(define-constant ERR-LOAN-COMPLETED (err u108))
(define-constant ERR-BELOW-MINIMUM (err u109))
(define-constant ERR-ABOVE-MAXIMUM (err u110))
(define-constant ERR-INVALID-TERM (err u111))
(define-constant ERR-NO-BALANCE (err u112))
(define-constant ERR-TRANSFER-FAILED (err u113))

;; Loan status types
(define-constant STATUS-REQUESTED u1)
(define-constant STATUS-FUNDED u2)
(define-constant STATUS-ACTIVE u3)
(define-constant STATUS-COMPLETED u4)
(define-constant STATUS-DEFAULTED u5)

;; Platform configuration
(define-data-var platform-fee-percentage uint u200) ;; 2% in basis points (200/10000)
(define-data-var min-loan-amount uint u1000000000) ;; 1000 STX minimum
(define-data-var max-loan-amount uint u100000000000) ;; 100000 STX maximum
(define-data-var min-income-share-percentage uint u500) ;; 5% minimum (500/10000)
(define-data-var max-income-share-percentage uint u2000) ;; 20% maximum (2000/10000)
(define-data-var min-repayment-term uint u36) ;; 36 months minimum
(define-data-var max-repayment-term uint u120) ;; 120 months maximum
(define-data-var minimum-income-threshold uint u2000000000) ;; $20,000 threshold
(define-data-var platform-fee-balance uint u0)
(define-data-var next-loan-id uint u1)

;; Data structures
(define-map loans
  uint
  {
    borrower: principal,
    lender: (optional principal),
    amount: uint,
    income-share-percentage: uint,
    repayment-term-months: uint,
    maximum-repayment: uint,
    total-repaid: uint,
    status: uint,
    requested-at: uint,
    funded-at: uint,
    activated-at: uint,
    completed-at: uint,
    current-income: uint,
    last-payment-block: uint
  }
)

(define-map lender-balances principal uint)
(define-map borrower-loan-count principal uint)
(define-map lender-loan-count principal uint)

;; Private helper functions

(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

(define-private (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-percentage)) u10000)
)

(define-private (calculate-repayment-amount (income uint) (share-percentage uint))
  (/ (* income share-percentage) u10000)
)

(define-private (get-loan-or-fail (loan-id uint))
  (ok (unwrap! (map-get? loans loan-id) ERR-LOAN-NOT-FOUND))
)

(define-private (increment-borrower-count (borrower principal))
  (let
    (
      (current-count (default-to u0 (map-get? borrower-loan-count borrower)))
    )
    (map-set borrower-loan-count borrower (+ current-count u1))
  )
)

(define-private (increment-lender-count (lender principal))
  (let
    (
      (current-count (default-to u0 (map-get? lender-loan-count lender)))
    )
    (map-set lender-loan-count lender (+ current-count u1))
  )
)

(define-private (add-lender-balance (lender principal) (amount uint))
  (let
    (
      (current-balance (default-to u0 (map-get? lender-balances lender)))
    )
    (map-set lender-balances lender (+ current-balance amount))
  )
)

(define-private (subtract-lender-balance (lender principal) (amount uint))
  (let
    (
      (current-balance (default-to u0 (map-get? lender-balances lender)))
    )
    (if (>= current-balance amount)
      (begin
        (map-set lender-balances lender (- current-balance amount))
        (ok true)
      )
      ERR-INSUFFICIENT-BALANCE
    )
  )
)

;; Public functions

;; Request a new loan
(define-public (request-loan 
  (amount uint) 
  (income-share-percentage uint) 
  (repayment-term-months uint)
  (maximum-repayment-multiplier uint)
)
  (let
    (
      (loan-id (var-get next-loan-id))
      (max-repayment (* amount maximum-repayment-multiplier))
    )
    ;; Validation checks
    (asserts! (>= amount (var-get min-loan-amount)) ERR-BELOW-MINIMUM)
    (asserts! (<= amount (var-get max-loan-amount)) ERR-ABOVE-MAXIMUM)
    (asserts! (>= income-share-percentage (var-get min-income-share-percentage)) ERR-INVALID-PERCENTAGE)
    (asserts! (<= income-share-percentage (var-get max-income-share-percentage)) ERR-INVALID-PERCENTAGE)
    (asserts! (>= repayment-term-months (var-get min-repayment-term)) ERR-INVALID-TERM)
    (asserts! (<= repayment-term-months (var-get max-repayment-term)) ERR-INVALID-TERM)
    (asserts! (>= maximum-repayment-multiplier u1) ERR-INVALID-AMOUNT)
    (asserts! (<= maximum-repayment-multiplier u5) ERR-INVALID-AMOUNT)
    
    ;; Create loan record
    (map-set loans loan-id {
      borrower: tx-sender,
      lender: none,
      amount: amount,
      income-share-percentage: income-share-percentage,
      repayment-term-months: repayment-term-months,
      maximum-repayment: max-repayment,
      total-repaid: u0,
      status: STATUS-REQUESTED,
      requested-at: stacks-block-height,
      funded-at: u0,
      activated-at: u0,
      completed-at: u0,
      current-income: u0,
      last-payment-block: u0
    })
    
    (increment-borrower-count tx-sender)
    (var-set next-loan-id (+ loan-id u1))
    (ok loan-id)
  )
)

;; Fund a loan request
(define-public (fund-loan (loan-id uint))
  (let
    (
      (loan (try! (get-loan-or-fail loan-id)))
      (loan-amount (get amount loan))
    )
    ;; Validation
    (asserts! (is-eq (get status loan) STATUS-REQUESTED) ERR-INVALID-STATUS)
    (asserts! (not (is-eq tx-sender (get borrower loan))) ERR-NOT-AUTHORIZED)
    
    ;; Transfer funds to contract
    (try! (stx-transfer? loan-amount tx-sender (as-contract tx-sender)))
    
    ;; Update loan record
    (map-set loans loan-id (merge loan {
      lender: (some tx-sender),
      status: STATUS-FUNDED,
      funded-at: stacks-block-height
    }))
    
    (increment-lender-count tx-sender)
    (ok true)
  )
)

;; Accept funding and activate loan
(define-public (accept-funding (loan-id uint))
  (let
    (
      (loan (try! (get-loan-or-fail loan-id)))
      (loan-amount (get amount loan))
    )
    ;; Validation
    (asserts! (is-eq tx-sender (get borrower loan)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status loan) STATUS-FUNDED) ERR-INVALID-STATUS)
    
    ;; Transfer funds to borrower
    (try! (as-contract (stx-transfer? loan-amount tx-sender (get borrower loan))))
    
    ;; Update loan status
    (map-set loans loan-id (merge loan {
      status: STATUS-ACTIVE,
      activated-at: stacks-block-height
    }))
    
    (ok true)
  )
)

;; Report current income
(define-public (report-income (loan-id uint) (current-income uint))
  (let
    (
      (loan (try! (get-loan-or-fail loan-id)))
    )
    ;; Validation
    (asserts! (is-eq tx-sender (get borrower loan)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status loan) STATUS-ACTIVE) ERR-INVALID-STATUS)
    
    ;; Update income
    (map-set loans loan-id (merge loan {
      current-income: current-income
    }))
    
    (ok true)
  )
)

;; Make a repayment
(define-public (make-repayment (loan-id uint) (payment-amount uint))
  (let
    (
      (loan (try! (get-loan-or-fail loan-id)))
      (lender (unwrap! (get lender loan) ERR-NOT-FUNDED))
      (platform-fee (calculate-platform-fee payment-amount))
      (lender-payment (- payment-amount platform-fee))
      (new-total-repaid (+ (get total-repaid loan) payment-amount))
    )
    ;; Validation
    (asserts! (is-eq tx-sender (get borrower loan)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status loan) STATUS-ACTIVE) ERR-INVALID-STATUS)
    (asserts! (> payment-amount u0) ERR-INVALID-AMOUNT)
    
    ;; Transfer payment to contract
    (try! (stx-transfer? payment-amount tx-sender (as-contract tx-sender)))
    
    ;; Update lender balance and platform fees
    (add-lender-balance lender lender-payment)
    (var-set platform-fee-balance (+ (var-get platform-fee-balance) platform-fee))
    
    ;; Check if loan should be completed
    (let
      (
        (should-complete (>= new-total-repaid (get maximum-repayment loan)))
      )
      (map-set loans loan-id (merge loan {
        total-repaid: new-total-repaid,
        status: (if should-complete STATUS-COMPLETED (get status loan)),
        completed-at: (if should-complete stacks-block-height (get completed-at loan)),
        last-payment-block: stacks-block-height
      }))
    )
    
    (ok true)
  )
)

;; Withdraw repayments (for lenders)
(define-public (withdraw-repayment (amount uint))
  (let
    (
      (lender-balance (default-to u0 (map-get? lender-balances tx-sender)))
    )
    ;; Validation
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (>= lender-balance amount) ERR-INSUFFICIENT-BALANCE)
    
    ;; Update balance
    (try! (subtract-lender-balance tx-sender amount))
    
    ;; Transfer funds
    (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
    
    (ok true)
  )
)

;; Mark loan as defaulted (by lender)
(define-public (mark-as-defaulted (loan-id uint))
  (let
    (
      (loan (try! (get-loan-or-fail loan-id)))
      (lender (unwrap! (get lender loan) ERR-NOT-FUNDED))
    )
    ;; Validation
    (asserts! (is-eq tx-sender lender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status loan) STATUS-ACTIVE) ERR-INVALID-STATUS)
    
    ;; Update status
    (map-set loans loan-id (merge loan {
      status: STATUS-DEFAULTED,
      completed-at: stacks-block-height
    }))
    
    (ok true)
  )
)

;; Administrative functions

(define-public (update-platform-fee (new-fee-percentage uint))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-fee-percentage u1000) ERR-INVALID-PERCENTAGE) ;; Max 10%
    (var-set platform-fee-percentage new-fee-percentage)
    (ok true)
  )
)

(define-public (update-loan-limits (new-min uint) (new-max uint))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (< new-min new-max) ERR-INVALID-AMOUNT)
    (var-set min-loan-amount new-min)
    (var-set max-loan-amount new-max)
    (ok true)
  )
)

(define-public (update-income-share-limits (new-min uint) (new-max uint))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (< new-min new-max) ERR-INVALID-PERCENTAGE)
    (asserts! (<= new-max u3000) ERR-INVALID-PERCENTAGE) ;; Max 30%
    (var-set min-income-share-percentage new-min)
    (var-set max-income-share-percentage new-max)
    (ok true)
  )
)

(define-public (update-term-limits (new-min uint) (new-max uint))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (< new-min new-max) ERR-INVALID-TERM)
    (var-set min-repayment-term new-min)
    (var-set max-repayment-term new-max)
    (ok true)
  )
)

(define-public (update-minimum-income-threshold (new-threshold uint))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (var-set minimum-income-threshold new-threshold)
    (ok true)
  )
)

(define-public (withdraw-platform-fees (amount uint))
  (let
    (
      (current-balance (var-get platform-fee-balance))
    )
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (>= current-balance amount) ERR-INSUFFICIENT-BALANCE)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    
    (var-set platform-fee-balance (- current-balance amount))
    (try! (as-contract (stx-transfer? amount tx-sender CONTRACT-OWNER)))
    (ok true)
  )
)

;; Read-only functions

(define-read-only (get-loan-details (loan-id uint))
  (ok (unwrap! (map-get? loans loan-id) ERR-LOAN-NOT-FOUND))
)

(define-read-only (get-lender-balance (lender principal))
  (ok (default-to u0 (map-get? lender-balances lender)))
)

(define-read-only (get-borrower-loan-count (borrower principal))
  (ok (default-to u0 (map-get? borrower-loan-count borrower)))
)

(define-read-only (get-lender-loan-count (lender principal))
  (ok (default-to u0 (map-get? lender-loan-count lender)))
)

(define-read-only (get-platform-fee-percentage)
  (ok (var-get platform-fee-percentage))
)

(define-read-only (get-platform-fee-balance)
  (ok (var-get platform-fee-balance))
)

(define-read-only (get-loan-limits)
  (ok {
    min-amount: (var-get min-loan-amount),
    max-amount: (var-get max-loan-amount)
  })
)

(define-read-only (get-income-share-limits)
  (ok {
    min-percentage: (var-get min-income-share-percentage),
    max-percentage: (var-get max-income-share-percentage)
  })
)

(define-read-only (get-repayment-term-limits)
  (ok {
    min-term: (var-get min-repayment-term),
    max-term: (var-get max-repayment-term)
  })
)

(define-read-only (get-minimum-income-threshold)
  (ok (var-get minimum-income-threshold))
)

(define-read-only (get-next-loan-id)
  (ok (var-get next-loan-id))
)

(define-read-only (calculate-monthly-payment (loan-id uint) (monthly-income uint))
  (let
    (
      (loan (unwrap! (map-get? loans loan-id) ERR-LOAN-NOT-FOUND))
      (income-threshold (var-get minimum-income-threshold))
    )
    (if (< monthly-income income-threshold)
      (ok u0)
      (ok (calculate-repayment-amount monthly-income (get income-share-percentage loan)))
    )
  )
)

(define-read-only (get-loan-status (loan-id uint))
  (let
    (
      (loan (unwrap! (map-get? loans loan-id) ERR-LOAN-NOT-FOUND))
    )
    (ok {
      status: (get status loan),
      total-repaid: (get total-repaid loan),
      maximum-repayment: (get maximum-repayment loan),
      remaining: (- (get maximum-repayment loan) (get total-repaid loan)),
      percentage-complete: (/ (* (get total-repaid loan) u10000) (get maximum-repayment loan))
    })
  )
)

(define-read-only (is-loan-eligible-for-repayment (loan-id uint) (income uint))
  (let
    (
      (loan (unwrap! (map-get? loans loan-id) ERR-LOAN-NOT-FOUND))
    )
    (ok (and 
      (is-eq (get status loan) STATUS-ACTIVE)
      (>= income (var-get minimum-income-threshold))
    ))
  )
)

;; title: student-loan-core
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

