;; Automated Rent Distribution Contract
;; Smart contract system for automatic rental income distribution to token holders

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u201))
(define-constant ERR-NOT-FOUND (err u202))
(define-constant ERR-INVALID-AMOUNT (err u203))
(define-constant ERR-INSUFFICIENT-FUNDS (err u204))
(define-constant ERR-PROPERTY-NOT-EXISTS (err u205))
(define-constant ERR-DISTRIBUTION-FAILED (err u206))
(define-constant ERR-ALREADY-DISTRIBUTED (err u207))
(define-constant ERR-INVALID-PERIOD (err u208))
(define-constant ERR-NO-TOKENS (err u209))

;; Distribution frequency constants
(define-constant BLOCKS-PER-MONTH u4320) ;; Approximate blocks in 30 days (10 min block time)

;; Data Variables
(define-data-var next-distribution-id uint u1)
(define-data-var contract-paused bool false)
(define-data-var minimum-distribution-amount uint u1000000) ;; 1 STX minimum

;; Property rental pools
(define-map property-rental-pools
  { property-id: uint }
  {
    total-collected: uint,
    available-balance: uint,
    last-distribution-block: uint,
    distribution-frequency: uint,
    property-manager: principal,
    is-active: bool
  }
)

;; Distribution history
(define-map distributions
  { distribution-id: uint }
  {
    property-id: uint,
    amount: uint,
    block-height: uint,
    recipients-count: uint,
    distribution-manager: principal
  }
)

;; Recipient claims tracking
(define-map distribution-claims
  { distribution-id: uint, recipient: principal }
  {
    amount: uint,
    claimed: bool,
    claim-block: (optional uint)
  }
)

;; Rental collection records
(define-map rental-collections
  { property-id: uint, collection-id: uint }
  {
    amount: uint,
    collector: principal,
    collection-date: uint,
    notes: (string-ascii 256)
  }
)

;; Property collection counters
(define-map property-collection-counters
  { property-id: uint }
  { next-collection-id: uint }
)

;; Read-only functions

;; Get rental pool information
(define-read-only (get-rental-pool (property-id uint))
  (map-get? property-rental-pools { property-id: property-id })
)

;; Get distribution information
(define-read-only (get-distribution (distribution-id uint))
  (map-get? distributions { distribution-id: distribution-id })
)

;; Check if recipient can claim from distribution
(define-read-only (get-distribution-claim (distribution-id uint) (recipient principal))
  (map-get? distribution-claims { distribution-id: distribution-id, recipient: recipient })
)

;; Get rental collection
(define-read-only (get-rental-collection (property-id uint) (collection-id uint))
  (map-get? rental-collections { property-id: property-id, collection-id: collection-id })
)

;; Calculate pending distribution amount for property
(define-read-only (calculate-pending-distribution (property-id uint))
  (match (get-rental-pool property-id)
    pool-info (some (get available-balance pool-info))
    none
  )
)

;; Check if distribution is due
(define-read-only (is-distribution-due (property-id uint))
  (match (get-rental-pool property-id)
    pool-info
      (let
        (
          (last-distribution (get last-distribution-block pool-info))
          (frequency (get distribution-frequency pool-info))
          (current-block stacks-block-height)
        )
        (>= (- current-block last-distribution) frequency)
      )
    false
  )
)

;; Get next distribution ID
(define-read-only (get-next-distribution-id)
  (var-get next-distribution-id)
)

;; Check if contract is paused
(define-read-only (is-contract-paused)
  (var-get contract-paused)
)

;; Get minimum distribution amount
(define-read-only (get-minimum-distribution-amount)
  (var-get minimum-distribution-amount)
)

;; Private functions

;; Check if caller is contract owner
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

;; Check if property rental pool exists
(define-private (pool-exists (property-id uint))
  (is-some (get-rental-pool property-id))
)

;; Get or initialize collection counter
(define-private (get-next-collection-id (property-id uint))
  (match (map-get? property-collection-counters { property-id: property-id })
    counter (get next-collection-id counter)
    u1
  )
)

;; Increment collection counter
(define-private (increment-collection-counter (property-id uint))
  (let
    (
      (current-id (get-next-collection-id property-id))
      (next-id (+ current-id u1))
    )
    (map-set property-collection-counters
      { property-id: property-id }
      { next-collection-id: next-id }
    )
    current-id
  )
)

;; Calculate recipient share based on token ownership
(define-private (calculate-recipient-share (property-id uint) (recipient principal) (total-amount uint) (total-supply uint))
  (let
    (
      ;; For this example, we assume equal distribution - in practice would call tokenization contract
      (recipient-balance u100) ;; Simplified for compilation
    )
    (if (> total-supply u0)
      (/ (* total-amount recipient-balance) total-supply)
      u0
    )
  )
)

;; Public functions

;; Initialize rental pool for a property
(define-public (initialize-rental-pool
    (property-id uint)
    (property-manager principal)
    (distribution-frequency uint)
  )
  (begin
    ;; Check if contract is paused
    (asserts! (not (var-get contract-paused)) ERR-UNAUTHORIZED)
    ;; Check if pool doesn't already exist
    (asserts! (not (pool-exists property-id)) ERR-PROPERTY-NOT-EXISTS)
    ;; Validate frequency (must be positive)
    (asserts! (> distribution-frequency u0) ERR-INVALID-PERIOD)
    ;; Validate property exists in tokenization contract
    (asserts! (> property-id u0) ERR-PROPERTY-NOT-EXISTS) ;; Basic property validation
    
    ;; Create rental pool
    (map-set property-rental-pools
      { property-id: property-id }
      {
        total-collected: u0,
        available-balance: u0,
        last-distribution-block: stacks-block-height,
        distribution-frequency: distribution-frequency,
        property-manager: property-manager,
        is-active: true
      }
    )
    
    ;; Initialize collection counter
    (map-set property-collection-counters
      { property-id: property-id }
      { next-collection-id: u1 }
    )
    
    ;; Emit initialization event
    (print {
      event: "rental-pool-initialized",
      property-id: property-id,
      property-manager: property-manager,
      distribution-frequency: distribution-frequency,
      block-height: stacks-block-height
    })
    
    (ok true)
  )
)

;; Collect rental income for a property
(define-public (collect-rental-income
    (property-id uint)
    (amount uint)
    (notes (string-ascii 256))
  )
  (let
    (
      (pool-info (unwrap! (get-rental-pool property-id) ERR-NOT-FOUND))
      (collection-id (increment-collection-counter property-id))
    )
    ;; Check if contract is paused
    (asserts! (not (var-get contract-paused)) ERR-UNAUTHORIZED)
    ;; Check if pool is active
    (asserts! (get is-active pool-info) ERR-UNAUTHORIZED)
    ;; Validate amount
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    ;; Check if sender is property manager or contract owner
    (asserts! (or
      (is-eq tx-sender (get property-manager pool-info))
      (is-contract-owner)
    ) ERR-UNAUTHORIZED)
    
    ;; Record rental collection
    (map-set rental-collections
      { property-id: property-id, collection-id: collection-id }
      {
        amount: amount,
        collector: tx-sender,
        collection-date: stacks-block-height,
        notes: notes
      }
    )
    
    ;; Update pool balances
    (map-set property-rental-pools
      { property-id: property-id }
      {
        total-collected: (+ (get total-collected pool-info) amount),
        available-balance: (+ (get available-balance pool-info) amount),
        last-distribution-block: (get last-distribution-block pool-info),
        distribution-frequency: (get distribution-frequency pool-info),
        property-manager: (get property-manager pool-info),
        is-active: (get is-active pool-info)
      }
    )
    
    ;; Emit collection event
    (print {
      event: "rental-income-collected",
      property-id: property-id,
      collection-id: collection-id,
      amount: amount,
      collector: tx-sender,
      block-height: stacks-block-height
    })
    
    (ok collection-id)
  )
)

;; Distribute rental income to token holders
(define-public (distribute-rental-income (property-id uint))
  (let
    (
      (pool-info (unwrap! (get-rental-pool property-id) ERR-NOT-FOUND))
      (distribution-id (var-get next-distribution-id))
      (available-amount (get available-balance pool-info))
      (total-supply u1000) ;; Simplified total supply for compilation
    )
    ;; Check if contract is paused
    (asserts! (not (var-get contract-paused)) ERR-UNAUTHORIZED)
    ;; Check if pool is active
    (asserts! (get is-active pool-info) ERR-UNAUTHORIZED)
    ;; Check if distribution is due
    (asserts! (is-distribution-due property-id) ERR-INVALID-PERIOD)
    ;; Check minimum distribution amount
    (asserts! (>= available-amount (var-get minimum-distribution-amount)) ERR-INSUFFICIENT-FUNDS)
    ;; Check if there are tokens to distribute to
    (asserts! (> total-supply u0) ERR-NO-TOKENS)
    ;; Only property manager or contract owner can trigger distribution
    (asserts! (or
      (is-eq tx-sender (get property-manager pool-info))
      (is-contract-owner)
    ) ERR-UNAUTHORIZED)
    
    ;; Create distribution record
    (map-set distributions
      { distribution-id: distribution-id }
      {
        property-id: property-id,
        amount: available-amount,
        block-height: stacks-block-height,
        recipients-count: u0, ;; Will be updated as claims are made
        distribution-manager: tx-sender
      }
    )
    
    ;; Update pool - reset available balance and update last distribution
    (map-set property-rental-pools
      { property-id: property-id }
      {
        total-collected: (get total-collected pool-info),
        available-balance: u0,
        last-distribution-block: stacks-block-height,
        distribution-frequency: (get distribution-frequency pool-info),
        property-manager: (get property-manager pool-info),
        is-active: (get is-active pool-info)
      }
    )
    
    ;; Increment next distribution ID
    (var-set next-distribution-id (+ distribution-id u1))
    
    ;; Emit distribution created event
    (print {
      event: "distribution-created",
      distribution-id: distribution-id,
      property-id: property-id,
      amount: available-amount,
      total-supply: total-supply,
      block-height: stacks-block-height
    })
    
    (ok distribution-id)
  )
)

;; Claim rental income from a distribution
(define-public (claim-rental-income (distribution-id uint))
  (let
    (
      (distribution-info (unwrap! (get-distribution distribution-id) ERR-NOT-FOUND))
      (property-id (get property-id distribution-info))
      (total-amount (get amount distribution-info))
      (total-supply u1000) ;; Simplified total supply for compilation
      (recipient-share (calculate-recipient-share property-id tx-sender total-amount total-supply))
    )
    ;; Check if contract is paused
    (asserts! (not (var-get contract-paused)) ERR-UNAUTHORIZED)
    ;; Check if recipient has tokens
    (asserts! (> recipient-share u0) ERR-NO-TOKENS)
    ;; Check if already claimed
    (asserts! (is-none (get-distribution-claim distribution-id tx-sender)) ERR-ALREADY-DISTRIBUTED)
    
    ;; Record the claim
    (map-set distribution-claims
      { distribution-id: distribution-id, recipient: tx-sender }
      {
        amount: recipient-share,
        claimed: true,
        claim-block: (some stacks-block-height)
      }
    )
    
    ;; Transfer the claim amount (in practice, this would transfer STX or tokens)
    ;; For this example, we emit an event that would trigger off-chain payment
    
    ;; Emit claim event
    (print {
      event: "rental-income-claimed",
      distribution-id: distribution-id,
      property-id: property-id,
      recipient: tx-sender,
      amount: recipient-share,
      block-height: stacks-block-height
    })
    
    (ok recipient-share)
  )
)

;; Administrative functions

;; Pause/unpause contract
(define-public (set-contract-paused (paused bool))
  (begin
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    (var-set contract-paused paused)
    (print { event: "contract-pause-state-changed", paused: paused })
    (ok true)
  )
)

;; Update minimum distribution amount
(define-public (set-minimum-distribution-amount (new-amount uint))
  (begin
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    (asserts! (> new-amount u0) ERR-INVALID-AMOUNT)
    (var-set minimum-distribution-amount new-amount)
    (print { event: "minimum-distribution-amount-updated", new-amount: new-amount })
    (ok true)
  )
)

;; Update property manager
(define-public (update-property-manager (property-id uint) (new-manager principal))
  (let
    (
      (pool-info (unwrap! (get-rental-pool property-id) ERR-NOT-FOUND))
    )
    ;; Only current manager or contract owner can update
    (asserts! (or
      (is-eq tx-sender (get property-manager pool-info))
      (is-contract-owner)
    ) ERR-UNAUTHORIZED)
    
    ;; Update property manager
    (map-set property-rental-pools
      { property-id: property-id }
      {
        total-collected: (get total-collected pool-info),
        available-balance: (get available-balance pool-info),
        last-distribution-block: (get last-distribution-block pool-info),
        distribution-frequency: (get distribution-frequency pool-info),
        property-manager: new-manager,
        is-active: (get is-active pool-info)
      }
    )
    
    (print {
      event: "property-manager-updated",
      property-id: property-id,
      old-manager: (get property-manager pool-info),
      new-manager: new-manager
    })
    
    (ok true)
  )
)

;; Deactivate/activate rental pool
(define-public (set-pool-status (property-id uint) (is-active bool))
  (let
    (
      (pool-info (unwrap! (get-rental-pool property-id) ERR-NOT-FOUND))
    )
    ;; Only property manager or contract owner can update status
    (asserts! (or
      (is-eq tx-sender (get property-manager pool-info))
      (is-contract-owner)
    ) ERR-UNAUTHORIZED)
    
    ;; Update pool status
    (map-set property-rental-pools
      { property-id: property-id }
      {
        total-collected: (get total-collected pool-info),
        available-balance: (get available-balance pool-info),
        last-distribution-block: (get last-distribution-block pool-info),
        distribution-frequency: (get distribution-frequency pool-info),
        property-manager: (get property-manager pool-info),
        is-active: is-active
      }
    )
    
    (print {
      event: "pool-status-updated",
      property-id: property-id,
      is-active: is-active
    })
    
    (ok true)
  )
)

;; title: automated-rent-distribution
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

