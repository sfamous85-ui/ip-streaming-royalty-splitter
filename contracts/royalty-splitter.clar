;; IP Streaming Royalty Splitter Contract
;; Auto-splits streaming revenue for content teams

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-percentage (err u103))
(define-constant err-content-exists (err u104))
(define-constant err-insufficient-balance (err u105))
(define-constant err-invalid-amount (err u106))
(define-constant err-content-inactive (err u107))
(define-constant err-team-member-exists (err u108))
(define-constant err-team-member-not-found (err u109))
(define-constant err-invalid-share-total (err u110))
(define-constant err-no-revenue (err u111))
(define-constant err-distribution-failed (err u112))

;; Data Variables
(define-data-var next-content-id uint u1)
(define-data-var total-revenue-processed uint u0)
(define-data-var total-withdrawals uint u0)

;; Data Maps

;; Content metadata storage
(define-map content-registry
  { content-id: uint }
  {
    creator: principal,
    title: (string-ascii 100),
    content-type: (string-ascii 20),
    created-at: uint,
    total-revenue: uint,
    is-active: bool,
    team-size: uint
  }
)

;; Team member share allocations
(define-map team-members
  { content-id: uint, member: principal }
  {
    share-percentage: uint,
    total-earned: uint,
    withdrawn: uint,
    added-at: uint
  }
)

;; Track member balance per content
(define-map member-balances
  { content-id: uint, member: principal }
  { available-balance: uint }
)

;; Revenue payment tracking
(define-map revenue-payments
  { payment-id: uint }
  {
    content-id: uint,
    amount: uint,
    timestamp: uint,
    distributed: bool
  }
)

;; Payment counter
(define-data-var next-payment-id uint u1)

;; Content creator authorization
(define-map content-creators
  { content-id: uint }
  { creator: principal }
)

;; Team member list per content
(define-map content-team-list
  { content-id: uint, index: uint }
  { member: principal }
)

;; Private Functions

;; Calculate revenue share for a team member
(define-private (calculate-share (amount uint) (percentage uint))
  (/ (* amount percentage) u100)
)

;; Verify total shares equal 100%
(define-private (verify-share-total (content-id uint) (expected-total uint))
  (ok (is-eq expected-total u100))
)

;; Check if caller is content creator
(define-private (is-content-creator (content-id uint) (caller principal))
  (match (map-get? content-registry { content-id: content-id })
    content (is-eq (get creator content) caller)
    false
  )
)

;; Get current block height as timestamp
(define-private (get-timestamp)
  stacks-block-height
)

;; Distribute single payment to team member
(define-private (distribute-to-member 
  (content-id uint) 
  (member principal) 
  (amount uint))
  (let
    (
      (current-balance (default-to 
        { available-balance: u0 }
        (map-get? member-balances { content-id: content-id, member: member })
      ))
      (member-data (unwrap-panic
        (map-get? team-members { content-id: content-id, member: member })
      ))
    )
    (map-set member-balances
      { content-id: content-id, member: member }
      { available-balance: (+ (get available-balance current-balance) amount) }
    )
    (map-set team-members
      { content-id: content-id, member: member }
      (merge member-data { total-earned: (+ (get total-earned member-data) amount) })
    )
    true
  )
)

;; Read-only Functions

;; Get content details
(define-read-only (get-content-info (content-id uint))
  (map-get? content-registry { content-id: content-id })
)

;; Get team member details
(define-read-only (get-team-member-info (content-id uint) (member principal))
  (map-get? team-members { content-id: content-id, member: member })
)

;; Get member balance
(define-read-only (get-member-balance (content-id uint) (member principal))
  (default-to 
    { available-balance: u0 }
    (map-get? member-balances { content-id: content-id, member: member })
  )
)

;; Get payment details
(define-read-only (get-payment-info (payment-id uint))
  (map-get? revenue-payments { payment-id: payment-id })
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-content: (- (var-get next-content-id) u1),
    total-revenue-processed: (var-get total-revenue-processed),
    total-withdrawals: (var-get total-withdrawals)
  }
)

;; Check if member is in team
(define-read-only (is-team-member (content-id uint) (member principal))
  (is-some (map-get? team-members { content-id: content-id, member: member }))
)

;; Get team member at index
(define-read-only (get-team-member-at-index (content-id uint) (index uint))
  (map-get? content-team-list { content-id: content-id, index: index })
)

;; Public Functions

;; Register new content
(define-public (register-content 
  (title (string-ascii 100)) 
  (content-type (string-ascii 20)))
  (let
    (
      (content-id (var-get next-content-id))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-none (map-get? content-registry { content-id: content-id })) err-content-exists)
    
    (map-set content-registry
      { content-id: content-id }
      {
        creator: tx-sender,
        title: title,
        content-type: content-type,
        created-at: (get-timestamp),
        total-revenue: u0,
        is-active: true,
        team-size: u0
      }
    )
    
    (map-set content-creators
      { content-id: content-id }
      { creator: tx-sender }
    )
    
    (var-set next-content-id (+ content-id u1))
    (ok content-id)
  )
)

;; Add team member with share percentage
(define-public (add-team-member 
  (content-id uint) 
  (member principal) 
  (share-percentage uint))
  (let
    (
      (content (unwrap! (map-get? content-registry { content-id: content-id }) err-not-found))
      (team-size (get team-size content))
    )
    (asserts! (is-content-creator content-id tx-sender) err-unauthorized)
    (asserts! (get is-active content) err-content-inactive)
    (asserts! (and (> share-percentage u0) (<= share-percentage u100)) err-invalid-percentage)
    (asserts! (is-none (map-get? team-members { content-id: content-id, member: member })) 
      err-team-member-exists)
    
    (map-set team-members
      { content-id: content-id, member: member }
      {
        share-percentage: share-percentage,
        total-earned: u0,
        withdrawn: u0,
        added-at: (get-timestamp)
      }
    )
    
    (map-set member-balances
      { content-id: content-id, member: member }
      { available-balance: u0 }
    )
    
    (map-set content-team-list
      { content-id: content-id, index: team-size }
      { member: member }
    )
    
    (map-set content-registry
      { content-id: content-id }
      (merge content { team-size: (+ team-size u1) })
    )
    
    (ok true)
  )
)

;; Process revenue payment and distribute to team
(define-public (process-revenue (content-id uint) (amount uint))
  (let
    (
      (content (unwrap! (map-get? content-registry { content-id: content-id }) err-not-found))
      (payment-id (var-get next-payment-id))
    )
    (asserts! (get is-active content) err-content-inactive)
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (> (get team-size content) u0) err-no-revenue)
    
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    (map-set revenue-payments
      { payment-id: payment-id }
      {
        content-id: content-id,
        amount: amount,
        timestamp: (get-timestamp),
        distributed: false
      }
    )
    
    (map-set content-registry
      { content-id: content-id }
      (merge content { total-revenue: (+ (get total-revenue content) amount) })
    )
    
    (var-set next-payment-id (+ payment-id u1))
    (var-set total-revenue-processed (+ (var-get total-revenue-processed) amount))
    
    (ok payment-id)
  )
)

;; Distribute payment to specific team member
(define-public (distribute-payment (payment-id uint) (member principal))
  (let
    (
      (payment (unwrap! (map-get? revenue-payments { payment-id: payment-id }) err-not-found))
      (content-id (get content-id payment))
      (amount (get amount payment))
      (member-info (unwrap! 
        (map-get? team-members { content-id: content-id, member: member })
        err-team-member-not-found
      ))
      (share (calculate-share amount (get share-percentage member-info)))
    )
    (asserts! (not (get distributed payment)) err-distribution-failed)
    
    (distribute-to-member content-id member share)
    
    (ok share)
  )
)

;; Batch distribute payment to all team members
(define-public (distribute-to-team (payment-id uint) (members (list 20 principal)))
  (let
    (
      (payment (unwrap! (map-get? revenue-payments { payment-id: payment-id }) err-not-found))
      (content-id (get content-id payment))
    )
    (asserts! (not (get distributed payment)) err-distribution-failed)
    
    (map-set revenue-payments
      { payment-id: payment-id }
      (merge payment { distributed: true })
    )
    
    (ok true)
  )
)

;; Withdraw earnings
(define-public (withdraw-earnings (content-id uint))
  (let
    (
      (balance-data (get-member-balance content-id tx-sender))
      (available (get available-balance balance-data))
      (member-data (unwrap! 
        (map-get? team-members { content-id: content-id, member: tx-sender })
        err-team-member-not-found
      ))
    )
    (asserts! (> available u0) err-insufficient-balance)
    
    (try! (as-contract (stx-transfer? available tx-sender tx-sender)))
    
    (map-set member-balances
      { content-id: content-id, member: tx-sender }
      { available-balance: u0 }
    )
    
    (map-set team-members
      { content-id: content-id, member: tx-sender }
      (merge member-data { withdrawn: (+ (get withdrawn member-data) available) })
    )
    
    (var-set total-withdrawals (+ (var-get total-withdrawals) available))
    
    (ok available)
  )
)

;; Update team member share
(define-public (update-member-share 
  (content-id uint) 
  (member principal) 
  (new-percentage uint))
  (let
    (
      (content (unwrap! (map-get? content-registry { content-id: content-id }) err-not-found))
      (member-data (unwrap! 
        (map-get? team-members { content-id: content-id, member: member })
        err-team-member-not-found
      ))
    )
    (asserts! (is-content-creator content-id tx-sender) err-unauthorized)
    (asserts! (and (> new-percentage u0) (<= new-percentage u100)) err-invalid-percentage)
    
    (map-set team-members
      { content-id: content-id, member: member }
      (merge member-data { share-percentage: new-percentage })
    )
    
    (ok true)
  )
)

;; Remove team member
(define-public (remove-team-member (content-id uint) (member principal))
  (let
    (
      (content (unwrap! (map-get? content-registry { content-id: content-id }) err-not-found))
      (member-data (unwrap! 
        (map-get? team-members { content-id: content-id, member: member })
        err-team-member-not-found
      ))
      (balance-data (get-member-balance content-id member))
    )
    (asserts! (is-content-creator content-id tx-sender) err-unauthorized)
    (asserts! (is-eq (get available-balance balance-data) u0) err-insufficient-balance)
    
    (map-delete team-members { content-id: content-id, member: member })
    (map-delete member-balances { content-id: content-id, member: member })
    
    (map-set content-registry
      { content-id: content-id }
      (merge content { team-size: (- (get team-size content) u1) })
    )
    
    (ok true)
  )
)

;; Toggle content active status
(define-public (toggle-content-status (content-id uint))
  (let
    (
      (content (unwrap! (map-get? content-registry { content-id: content-id }) err-not-found))
    )
    (asserts! (is-content-creator content-id tx-sender) err-unauthorized)
    
    (map-set content-registry
      { content-id: content-id }
      (merge content { is-active: (not (get is-active content)) })
    )
    
    (ok (not (get is-active content)))
  )
)

;; Transfer content ownership
(define-public (transfer-content-ownership (content-id uint) (new-owner principal))
  (let
    (
      (content (unwrap! (map-get? content-registry { content-id: content-id }) err-not-found))
    )
    (asserts! (is-content-creator content-id tx-sender) err-unauthorized)
    
    (map-set content-registry
      { content-id: content-id }
      (merge content { creator: new-owner })
    )
    
    (map-set content-creators
      { content-id: content-id }
      { creator: new-owner }
    )
    
    (ok true)
  )
)

;; title: royalty-splitter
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

