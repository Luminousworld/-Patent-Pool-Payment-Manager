;; Patent Pool Payment Manager Smart Contract
;; Manages patent licensing fees, royalty distributions, and pool membership

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-amount (err u105))
(define-constant err-invalid-share (err u106))
(define-constant err-pool-inactive (err u107))
(define-constant err-already-claimed (err u108))
(define-constant err-nothing-to-claim (err u109))

;; Data Variables
(define-data-var pool-active bool true)
(define-data-var total-patents uint u0)
(define-data-var total-members uint u0)
(define-data-var distribution-cycle uint u0)
(define-data-var total-revenue uint u0)
(define-data-var treasury-balance uint u0)
(define-data-var admin-fee-percentage uint u5) ;; 5% admin fee

;; Data Maps

;; Patent information
(define-map patents
  { patent-id: uint }
  {
    owner: principal,
    title: (string-ascii 100),
    royalty-share: uint, ;; percentage share (1-100)
    total-earned: uint,
    active: bool,
    registered-cycle: uint
  }
)

;; Pool members (patent holders)
(define-map members
  { member: principal }
  {
    patent-count: uint,
    total-share: uint,
    total-earned: uint,
    joined-cycle: uint,
    active: bool
  }
)

;; Licensee payments tracking
(define-map licensees
  { licensee: principal }
  {
    total-paid: uint,
    patent-licenses: (list 20 uint), ;; list of licensed patent IDs
    active-license: bool,
    last-payment-cycle: uint
  }
)

;; Distribution records per cycle
(define-map cycle-distributions
  { cycle: uint }
  {
    total-amount: uint,
    distributed: bool,
    admin-fee: uint,
    timestamp: uint
  }
)

;; Member claims per cycle
(define-map member-claims
  { member: principal, cycle: uint }
  {
    amount: uint,
    claimed: bool
  }
)

;; Payment transactions
(define-map payment-records
  { payment-id: uint }
  {
    payer: principal,
    amount: uint,
    patent-id: uint,
    cycle: uint,
    timestamp: uint
  }
)

(define-data-var payment-nonce uint u0)

;; Read-only functions

(define-read-only (get-pool-status)
  {
    active: (var-get pool-active),
    total-patents: (var-get total-patents),
    total-members: (var-get total-members),
    current-cycle: (var-get distribution-cycle),
    total-revenue: (var-get total-revenue),
    treasury-balance: (var-get treasury-balance),
    admin-fee: (var-get admin-fee-percentage)
  }
)

(define-read-only (get-patent-info (patent-id uint))
  (map-get? patents { patent-id: patent-id })
)

(define-read-only (get-member-info (member principal))
  (map-get? members { member: member })
)

(define-read-only (get-licensee-info (licensee principal))
  (map-get? licensees { licensee: licensee })
)

(define-read-only (get-cycle-distribution (cycle uint))
  (map-get? cycle-distributions { cycle: cycle })
)

(define-read-only (get-member-claim (member principal) (cycle uint))
  (map-get? member-claims { member: member, cycle: cycle })
)

(define-read-only (calculate-member-share (member principal))
  (let
    (
      (member-data (unwrap! (map-get? members { member: member }) (err err-not-found)))
      (total-share (get total-share member-data))
    )
    (ok total-share)
  )
)

;; Private functions

(define-private (is-contract-owner)
  (is-eq tx-sender contract-owner)
)

(define-private (increment-nonce)
  (let
    ((current-nonce (var-get payment-nonce)))
    (var-set payment-nonce (+ current-nonce u1))
    current-nonce
  )
)

;; Public functions

;; Register a new patent in the pool
(define-public (register-patent (patent-id uint) (title (string-ascii 100)) (royalty-share uint))
  (let
    (
      (current-cycle (var-get distribution-cycle))
      (existing-patent (map-get? patents { patent-id: patent-id }))
      (member-data (map-get? members { member: tx-sender }))
    )
    (asserts! (var-get pool-active) err-pool-inactive)
    (asserts! (is-none existing-patent) err-already-exists)
    (asserts! (and (> royalty-share u0) (<= royalty-share u100)) err-invalid-share)
    
    ;; Create or update member record
    (match member-data
      existing-member
        (map-set members
          { member: tx-sender }
          {
            patent-count: (+ (get patent-count existing-member) u1),
            total-share: (+ (get total-share existing-member) royalty-share),
            total-earned: (get total-earned existing-member),
            joined-cycle: (get joined-cycle existing-member),
            active: true
          }
        )
      ;; New member
      (begin
        (map-set members
          { member: tx-sender }
          {
            patent-count: u1,
            total-share: royalty-share,
            total-earned: u0,
            joined-cycle: current-cycle,
            active: true
          }
        )
        (var-set total-members (+ (var-get total-members) u1))
      )
    )
    
    ;; Register patent
    (map-set patents
      { patent-id: patent-id }
      {
        owner: tx-sender,
        title: title,
        royalty-share: royalty-share,
        total-earned: u0,
        active: true,
        registered-cycle: current-cycle
      }
    )
    
    (var-set total-patents (+ (var-get total-patents) u1))
    (ok patent-id)
  )
)

;; Make a licensing payment
(define-public (make-payment (patent-id uint) (amount uint))
  (let
    (
      (patent-data (unwrap! (map-get? patents { patent-id: patent-id }) err-not-found))
      (current-cycle (var-get distribution-cycle))
      (payment-id (increment-nonce))
      (admin-fee (/ (* amount (var-get admin-fee-percentage)) u100))
      (net-amount (- amount admin-fee))
    )
    (asserts! (var-get pool-active) err-pool-inactive)
    (asserts! (get active patent-data) err-not-found)
    (asserts! (> amount u0) err-invalid-amount)
    
    ;; Transfer payment to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update treasury and revenue
    (var-set treasury-balance (+ (var-get treasury-balance) net-amount))
    (var-set total-revenue (+ (var-get total-revenue) amount))
    
    ;; Update patent earnings
    (map-set patents
      { patent-id: patent-id }
      (merge patent-data { total-earned: (+ (get total-earned patent-data) net-amount) })
    )
    
    ;; Record payment
    (map-set payment-records
      { payment-id: payment-id }
      {
        payer: tx-sender,
        amount: amount,
        patent-id: patent-id,
        cycle: current-cycle,
        timestamp: u0 ;; Would use block-height or timestamp in production
      }
    )
    
    ;; Update or create licensee record
    (match (map-get? licensees { licensee: tx-sender })
      existing-licensee
        (map-set licensees
          { licensee: tx-sender }
          {
            total-paid: (+ (get total-paid existing-licensee) amount),
            patent-licenses: (get patent-licenses existing-licensee),
            active-license: true,
            last-payment-cycle: current-cycle
          }
        )
      ;; New licensee
      (map-set licensees
        { licensee: tx-sender }
        {
          total-paid: amount,
          patent-licenses: (list patent-id),
          active-license: true,
          last-payment-cycle: current-cycle
        }
      )
    )
    
    (ok payment-id)
  )
)

;; Advance to next distribution cycle
(define-public (advance-cycle)
  (let
    (
      (current-cycle (var-get distribution-cycle))
      (treasury (var-get treasury-balance))
    )
    (asserts! (is-contract-owner) err-owner-only)
    
    ;; Record cycle distribution info
    (map-set cycle-distributions
      { cycle: current-cycle }
      {
        total-amount: treasury,
        distributed: false,
        admin-fee: (/ (* treasury (var-get admin-fee-percentage)) u100),
        timestamp: u0
      }
    )
    
    ;; Advance cycle
    (var-set distribution-cycle (+ current-cycle u1))
    (ok (+ current-cycle u1))
  )
)

;; Calculate and set claimable amount for a member
(define-public (calculate-distribution (member principal) (cycle uint))
  (let
    (
      (member-data (unwrap! (map-get? members { member: member }) err-not-found))
      (cycle-data (unwrap! (map-get? cycle-distributions { cycle: cycle }) err-not-found))
      (total-amount (get total-amount cycle-data))
      (member-share (get total-share member-data))
    )
    (asserts! (is-contract-owner) err-owner-only)
    
    ;; Calculate member's distribution amount based on their share
    (let
      ((distribution-amount (/ (* total-amount member-share) u100)))
      
      (map-set member-claims
        { member: member, cycle: cycle }
        {
          amount: distribution-amount,
          claimed: false
        }
      )
      (ok distribution-amount)
    )
  )
)

;; Claim distribution for a specific cycle
(define-public (claim-distribution (cycle uint))
  (let
    (
      (claim-data (unwrap! (map-get? member-claims { member: tx-sender, cycle: cycle }) err-not-found))
      (claim-amount (get amount claim-data))
    )
    (asserts! (not (get claimed claim-data)) err-already-claimed)
    (asserts! (> claim-amount u0) err-nothing-to-claim)
    (asserts! (>= (var-get treasury-balance) claim-amount) err-insufficient-funds)
    
    ;; Transfer distribution to member
    (try! (as-contract (stx-transfer? claim-amount tx-sender tx-sender)))
    
    ;; Update treasury
    (var-set treasury-balance (- (var-get treasury-balance) claim-amount))
    
    ;; Mark as claimed
    (map-set member-claims
      { member: tx-sender, cycle: cycle }
      {
        amount: claim-amount,
        claimed: true
      }
    )
    
    ;; Update member total earned
    (let
      (
        (member-data (unwrap! (map-get? members { member: tx-sender }) err-not-found))
      )
      (map-set members
        { member: tx-sender }
        (merge member-data { total-earned: (+ (get total-earned member-data) claim-amount) })
      )
      (ok claim-amount)
    )
  )
)

;; Deactivate a patent
(define-public (deactivate-patent (patent-id uint))
  (let
    (
      (patent-data (unwrap! (map-get? patents { patent-id: patent-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner patent-data)) err-unauthorized)
    
    (map-set patents
      { patent-id: patent-id }
      (merge patent-data { active: false })
    )
    (ok true)
  )
)

;; Admin function to set admin fee
(define-public (set-admin-fee (new-fee uint))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (<= new-fee u20) err-invalid-amount) ;; Max 20% fee
    (var-set admin-fee-percentage new-fee)
    (ok new-fee)
  )
)

;; Admin function to toggle pool status
(define-public (toggle-pool-status)
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (var-set pool-active (not (var-get pool-active)))
    (ok (var-get pool-active))
  )
)

;; Withdraw admin fees
(define-public (withdraw-admin-fees (amount uint))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (<= amount (var-get treasury-balance)) err-insufficient-funds)
    
    (try! (as-contract (stx-transfer? amount tx-sender contract-owner)))
    (var-set treasury-balance (- (var-get treasury-balance) amount))
    (ok amount)
  )
)