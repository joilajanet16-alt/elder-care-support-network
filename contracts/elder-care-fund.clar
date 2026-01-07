;; Elder Care Support Token Network
;; A transparent system for families to collaboratively fund elderly care

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-fund-not-found (err u102))
(define-constant err-insufficient-balance (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-already-registered (err u105))
(define-constant err-not-contributor (err u106))
(define-constant err-not-coordinator (err u107))
(define-constant err-invalid-category (err u108))
(define-constant err-insufficient-category-funds (err u109))
(define-constant err-already-approved (err u110))
(define-constant err-disbursement-not-found (err u111))
(define-constant err-insufficient-approvals (err u112))
(define-constant err-already-exists (err u113))
(define-constant err-inactive-fund (err u114))
(define-constant err-minimum-not-met (err u115))

;; Care category constants
(define-constant category-medical u1)
(define-constant category-housing u2)
(define-constant category-daily-living u3)
(define-constant category-emergency u4)
(define-constant category-recreation u5)

;; Configuration constants
(define-constant minimum-contribution u1000000) ;; 1 STX in micro-STX
(define-constant large-disbursement-threshold u50000000) ;; 50 STX
(define-constant required-approvals-for-large u2)

;; Data Variables
(define-data-var next-fund-id uint u1)
(define-data-var next-disbursement-id uint u1)
(define-data-var total-funds-managed uint u0)
(define-data-var total-elders-supported uint u0)

;; Data Maps

;; Elder care fund structure
(define-map elder-care-funds
  { fund-id: uint }
  {
    elder-principal: principal,
    care-coordinator: principal,
    total-balance: uint,
    medical-budget: uint,
    housing-budget: uint,
    daily-living-budget: uint,
    emergency-budget: uint,
    recreation-budget: uint,
    total-contributions: uint,
    total-disbursements: uint,
    contributor-count: uint,
    created-at: uint,
    is-active: bool,
    monthly-allowance: uint,
    last-allowance-block: uint
  }
)

;; Track elder principal to fund ID mapping
(define-map elder-to-fund
  { elder: principal }
  { fund-id: uint }
)

;; Family contributor tracking
(define-map fund-contributors
  { fund-id: uint, contributor: principal }
  {
    total-contributed: uint,
    contribution-count: uint,
    registered-at: uint,
    is-active: bool,
    last-contribution-block: uint
  }
)

;; Contribution history
(define-map contribution-history
  { fund-id: uint, contribution-index: uint }
  {
    contributor: principal,
    amount: uint,
    block-height: uint,
    timestamp: uint
  }
)

(define-map fund-contribution-counter
  { fund-id: uint }
  { count: uint }
)

;; Disbursement requests
(define-map disbursement-requests
  { disbursement-id: uint }
  {
    fund-id: uint,
    requester: principal,
    recipient: principal,
    amount: uint,
    category: uint,
    description: (string-ascii 256),
    created-at: uint,
    approval-count: uint,
    is-executed: bool,
    is-cancelled: bool
  }
)

;; Track approvals for disbursements
(define-map disbursement-approvals
  { disbursement-id: uint, approver: principal }
  { approved-at: uint }
)

;; Category spending tracking
(define-map category-spending
  { fund-id: uint, category: uint }
  {
    total-spent: uint,
    transaction-count: uint,
    last-transaction-block: uint
  }
)

;; Coordinator permissions
(define-map coordinator-permissions
  { fund-id: uint, coordinator: principal }
  { granted-at: uint, granted-by: principal }
)

;; Read-only functions

(define-read-only (get-fund-details (fund-id uint))
  (map-get? elder-care-funds { fund-id: fund-id })
)

(define-read-only (get-elder-fund-id (elder principal))
  (map-get? elder-to-fund { elder: elder })
)

(define-read-only (get-contributor-info (fund-id uint) (contributor principal))
  (map-get? fund-contributors { fund-id: fund-id, contributor: contributor })
)

(define-read-only (get-disbursement-details (disbursement-id uint))
  (map-get? disbursement-requests { disbursement-id: disbursement-id })
)

(define-read-only (get-category-spending (fund-id uint) (category uint))
  (map-get? category-spending { fund-id: fund-id, category: category })
)

(define-read-only (has-approved-disbursement (disbursement-id uint) (approver principal))
  (is-some (map-get? disbursement-approvals { disbursement-id: disbursement-id, approver: approver }))
)

(define-read-only (get-total-funds-managed)
  (var-get total-funds-managed)
)

(define-read-only (get-total-elders-supported)
  (var-get total-elders-supported)
)

(define-read-only (is-coordinator (fund-id uint) (address principal))
  (match (map-get? elder-care-funds { fund-id: fund-id })
    fund (is-eq (get care-coordinator fund) address)
    false
  )
)

(define-read-only (is-contributor (fund-id uint) (address principal))
  (match (map-get? fund-contributors { fund-id: fund-id, contributor: address })
    contributor-info (get is-active contributor-info)
    false
  )
)

(define-read-only (get-fund-balance (fund-id uint))
  (match (map-get? elder-care-funds { fund-id: fund-id })
    fund (ok (get total-balance fund))
    err-fund-not-found
  )
)

(define-read-only (get-category-budget (fund-id uint) (category uint))
  (match (map-get? elder-care-funds { fund-id: fund-id })
    fund 
      (if (is-eq category category-medical)
        (ok (get medical-budget fund))
        (if (is-eq category category-housing)
          (ok (get housing-budget fund))
          (if (is-eq category category-daily-living)
            (ok (get daily-living-budget fund))
            (if (is-eq category category-emergency)
              (ok (get emergency-budget fund))
              (if (is-eq category category-recreation)
                (ok (get recreation-budget fund))
                err-invalid-category
              )
            )
          )
        )
      )
    err-fund-not-found
  )
)

;; Public functions

;; Create a new elder care fund
(define-public (create-care-fund (elder principal) (coordinator principal) (monthly-allowance uint))
  (let
    (
      (fund-id (var-get next-fund-id))
      (existing-fund (map-get? elder-to-fund { elder: elder }))
    )
    (asserts! (is-none existing-fund) err-already-exists)
    (asserts! (> monthly-allowance u0) err-invalid-amount)
    
    (map-set elder-care-funds
      { fund-id: fund-id }
      {
        elder-principal: elder,
        care-coordinator: coordinator,
        total-balance: u0,
        medical-budget: u0,
        housing-budget: u0,
        daily-living-budget: u0,
        emergency-budget: u0,
        recreation-budget: u0,
        total-contributions: u0,
        total-disbursements: u0,
        contributor-count: u0,
        created-at: stacks-block-height,
        is-active: true,
        monthly-allowance: monthly-allowance,
        last-allowance-block: stacks-block-height
      }
    )
    
    (map-set elder-to-fund
      { elder: elder }
      { fund-id: fund-id }
    )
    
    (map-set coordinator-permissions
      { fund-id: fund-id, coordinator: coordinator }
      { granted-at: stacks-block-height, granted-by: tx-sender }
    )
    
    (map-set fund-contribution-counter
      { fund-id: fund-id }
      { count: u0 }
    )
    
    (var-set next-fund-id (+ fund-id u1))
    (var-set total-elders-supported (+ (var-get total-elders-supported) u1))
    
    (ok fund-id)
  )
)

;; Register as a contributor to a fund
(define-public (register-contributor (fund-id uint))
  (let
    (
      (fund (unwrap! (map-get? elder-care-funds { fund-id: fund-id }) err-fund-not-found))
      (existing-contributor (map-get? fund-contributors { fund-id: fund-id, contributor: tx-sender }))
    )
    (asserts! (get is-active fund) err-inactive-fund)
    (asserts! (is-none existing-contributor) err-already-registered)
    
    (map-set fund-contributors
      { fund-id: fund-id, contributor: tx-sender }
      {
        total-contributed: u0,
        contribution-count: u0,
        registered-at: stacks-block-height,
        is-active: true,
        last-contribution-block: u0
      }
    )
    
    (map-set elder-care-funds
      { fund-id: fund-id }
      (merge fund { contributor-count: (+ (get contributor-count fund) u1) })
    )
    
    (ok true)
  )
)

;; Make a contribution to a care fund
(define-public (contribute-to-fund (fund-id uint) (amount uint))
  (let
    (
      (fund (unwrap! (map-get? elder-care-funds { fund-id: fund-id }) err-fund-not-found))
      (contributor-info (unwrap! (map-get? fund-contributors { fund-id: fund-id, contributor: tx-sender }) err-not-contributor))
      (contribution-counter (unwrap! (map-get? fund-contribution-counter { fund-id: fund-id }) err-fund-not-found))
      (contribution-index (get count contribution-counter))
    )
    (asserts! (get is-active fund) err-inactive-fund)
    (asserts! (get is-active contributor-info) err-not-contributor)
    (asserts! (>= amount minimum-contribution) err-minimum-not-met)
    
    ;; Transfer STX to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update contributor info
    (map-set fund-contributors
      { fund-id: fund-id, contributor: tx-sender }
      (merge contributor-info
        {
          total-contributed: (+ (get total-contributed contributor-info) amount),
          contribution-count: (+ (get contribution-count contributor-info) u1),
          last-contribution-block: stacks-block-height
        }
      )
    )
    
    ;; Record contribution history
    (map-set contribution-history
      { fund-id: fund-id, contribution-index: contribution-index }
      {
        contributor: tx-sender,
        amount: amount,
        block-height: stacks-block-height,
        timestamp: stacks-block-height
      }
    )
    
    (map-set fund-contribution-counter
      { fund-id: fund-id }
      { count: (+ contribution-index u1) }
    )
    
    ;; Update fund totals
    (map-set elder-care-funds
      { fund-id: fund-id }
      (merge fund
        {
          total-balance: (+ (get total-balance fund) amount),
          total-contributions: (+ (get total-contributions fund) amount)
        }
      )
    )
    
    (var-set total-funds-managed (+ (var-get total-funds-managed) amount))
    
    (ok true)
  )
)

;; Allocate funds to budget categories
(define-public (allocate-budget (fund-id uint) (medical uint) (housing uint) (daily-living uint) (emergency uint) (recreation uint))
  (let
    (
      (fund (unwrap! (map-get? elder-care-funds { fund-id: fund-id }) err-fund-not-found))
      (total-allocation (+ medical (+ housing (+ daily-living (+ emergency recreation)))))
    )
    (asserts! (is-eq tx-sender (get care-coordinator fund)) err-not-coordinator)
    (asserts! (get is-active fund) err-inactive-fund)
    (asserts! (<= total-allocation (get total-balance fund)) err-insufficient-balance)
    
    (map-set elder-care-funds
      { fund-id: fund-id }
      (merge fund
        {
          medical-budget: medical,
          housing-budget: housing,
          daily-living-budget: daily-living,
          emergency-budget: emergency,
          recreation-budget: recreation
        }
      )
    )
    
    (ok true)
  )
)

;; Create a disbursement request
(define-public (create-disbursement-request (fund-id uint) (recipient principal) (amount uint) (category uint) (description (string-ascii 256)))
  (let
    (
      (fund (unwrap! (map-get? elder-care-funds { fund-id: fund-id }) err-fund-not-found))
      (disbursement-id (var-get next-disbursement-id))
      (category-budget (unwrap! (get-category-budget fund-id category) err-invalid-category))
    )
    (asserts! (is-eq tx-sender (get care-coordinator fund)) err-not-coordinator)
    (asserts! (get is-active fund) err-inactive-fund)
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (<= amount category-budget) err-insufficient-category-funds)
    
    (map-set disbursement-requests
      { disbursement-id: disbursement-id }
      {
        fund-id: fund-id,
        requester: tx-sender,
        recipient: recipient,
        amount: amount,
        category: category,
        description: description,
        created-at: stacks-block-height,
        approval-count: u0,
        is-executed: false,
        is-cancelled: false
      }
    )
    
    (var-set next-disbursement-id (+ disbursement-id u1))
    
    (ok disbursement-id)
  )
)

;; Approve a disbursement request
(define-public (approve-disbursement (disbursement-id uint))
  (let
    (
      (disbursement (unwrap! (map-get? disbursement-requests { disbursement-id: disbursement-id }) err-disbursement-not-found))
      (fund-id (get fund-id disbursement))
      (contributor-info (unwrap! (map-get? fund-contributors { fund-id: fund-id, contributor: tx-sender }) err-not-contributor))
      (existing-approval (map-get? disbursement-approvals { disbursement-id: disbursement-id, approver: tx-sender }))
    )
    (asserts! (is-none existing-approval) err-already-approved)
    (asserts! (not (get is-executed disbursement)) err-already-approved)
    (asserts! (not (get is-cancelled disbursement)) err-disbursement-not-found)
    (asserts! (get is-active contributor-info) err-not-contributor)
    
    (map-set disbursement-approvals
      { disbursement-id: disbursement-id, approver: tx-sender }
      { approved-at: stacks-block-height }
    )
    
    (map-set disbursement-requests
      { disbursement-id: disbursement-id }
      (merge disbursement
        { approval-count: (+ (get approval-count disbursement) u1) }
      )
    )
    
    (ok true)
  )
)

;; Execute approved disbursement
(define-public (execute-disbursement (disbursement-id uint))
  (let
    (
      (disbursement (unwrap! (map-get? disbursement-requests { disbursement-id: disbursement-id }) err-disbursement-not-found))
      (fund-id (get fund-id disbursement))
      (fund (unwrap! (map-get? elder-care-funds { fund-id: fund-id }) err-fund-not-found))
      (amount (get amount disbursement))
      (category (get category disbursement))
      (recipient (get recipient disbursement))
      (category-budget (unwrap! (get-category-budget fund-id category) err-invalid-category))
      (spending-info (default-to 
        { total-spent: u0, transaction-count: u0, last-transaction-block: u0 }
        (map-get? category-spending { fund-id: fund-id, category: category })
      ))
      (required-approvals (if (>= amount large-disbursement-threshold) required-approvals-for-large u1))
    )
    (asserts! (is-eq tx-sender (get care-coordinator fund)) err-not-coordinator)
    (asserts! (not (get is-executed disbursement)) err-already-approved)
    (asserts! (not (get is-cancelled disbursement)) err-disbursement-not-found)
    (asserts! (>= (get approval-count disbursement) required-approvals) err-insufficient-approvals)
    (asserts! (>= (get total-balance fund) amount) err-insufficient-balance)
    (asserts! (>= category-budget amount) err-insufficient-category-funds)
    
    ;; Transfer funds from contract to recipient
    (try! (as-contract (stx-transfer? amount tx-sender recipient)))
    
    ;; Update disbursement status
    (map-set disbursement-requests
      { disbursement-id: disbursement-id }
      (merge disbursement { is-executed: true })
    )
    
    ;; Update category spending
    (map-set category-spending
      { fund-id: fund-id, category: category }
      {
        total-spent: (+ (get total-spent spending-info) amount),
        transaction-count: (+ (get transaction-count spending-info) u1),
        last-transaction-block: stacks-block-height
      }
    )
    
    ;; Update fund balances and budgets
    (let
      (
        (updated-fund (merge fund
          {
            total-balance: (- (get total-balance fund) amount),
            total-disbursements: (+ (get total-disbursements fund) amount)
          }
        ))
      )
      (if (is-eq category category-medical)
        (map-set elder-care-funds { fund-id: fund-id } (merge updated-fund { medical-budget: (- (get medical-budget fund) amount) }))
        (if (is-eq category category-housing)
          (map-set elder-care-funds { fund-id: fund-id } (merge updated-fund { housing-budget: (- (get housing-budget fund) amount) }))
          (if (is-eq category category-daily-living)
            (map-set elder-care-funds { fund-id: fund-id } (merge updated-fund { daily-living-budget: (- (get daily-living-budget fund) amount) }))
            (if (is-eq category category-emergency)
              (map-set elder-care-funds { fund-id: fund-id } (merge updated-fund { emergency-budget: (- (get emergency-budget fund) amount) }))
              (map-set elder-care-funds { fund-id: fund-id } (merge updated-fund { recreation-budget: (- (get recreation-budget fund) amount) }))
            )
          )
        )
      )
    )
    
    (ok true)
  )
)

;; Deactivate a care fund
(define-public (deactivate-fund (fund-id uint))
  (let
    (
      (fund (unwrap! (map-get? elder-care-funds { fund-id: fund-id }) err-fund-not-found))
    )
    (asserts! (or (is-eq tx-sender (get elder-principal fund)) (is-eq tx-sender (get care-coordinator fund))) err-not-authorized)
    (asserts! (get is-active fund) err-inactive-fund)
    
    (map-set elder-care-funds
      { fund-id: fund-id }
      (merge fund { is-active: false })
    )
    
    (ok true)
  )
)

;; Reactivate a care fund
(define-public (reactivate-fund (fund-id uint))
  (let
    (
      (fund (unwrap! (map-get? elder-care-funds { fund-id: fund-id }) err-fund-not-found))
    )
    (asserts! (or (is-eq tx-sender (get elder-principal fund)) (is-eq tx-sender (get care-coordinator fund))) err-not-authorized)
    (asserts! (not (get is-active fund)) err-already-exists)
    
    (map-set elder-care-funds
      { fund-id: fund-id }
      (merge fund { is-active: true })
    )
    
    (ok true)
  )
)

;; Update care coordinator
(define-public (update-coordinator (fund-id uint) (new-coordinator principal))
  (let
    (
      (fund (unwrap! (map-get? elder-care-funds { fund-id: fund-id }) err-fund-not-found))
    )
    (asserts! (is-eq tx-sender (get elder-principal fund)) err-not-authorized)
    
    (map-set elder-care-funds
      { fund-id: fund-id }
      (merge fund { care-coordinator: new-coordinator })
    )
    
    (map-set coordinator-permissions
      { fund-id: fund-id, coordinator: new-coordinator }
      { granted-at: stacks-block-height, granted-by: tx-sender }
    )
    
    (ok true)
  )
)

;; Cancel disbursement request
(define-public (cancel-disbursement (disbursement-id uint))
  (let
    (
      (disbursement (unwrap! (map-get? disbursement-requests { disbursement-id: disbursement-id }) err-disbursement-not-found))
      (fund-id (get fund-id disbursement))
      (fund (unwrap! (map-get? elder-care-funds { fund-id: fund-id }) err-fund-not-found))
    )
    (asserts! (is-eq tx-sender (get care-coordinator fund)) err-not-coordinator)
    (asserts! (not (get is-executed disbursement)) err-already-approved)
    
    (map-set disbursement-requests
      { disbursement-id: disbursement-id }
      (merge disbursement { is-cancelled: true })
    )
    
    (ok true)
  )
)

;; title: elder-care-fund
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

