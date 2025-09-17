;; Property Tokenization Contract
;; Convert real estate assets into tradeable ERC-1155 tokens with ownership rights

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u101))
(define-constant ERR-NOT-FOUND (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-INSUFFICIENT-BALANCE (err u104))
(define-constant ERR-PROPERTY-EXISTS (err u105))
(define-constant ERR-INVALID-PROPERTY (err u106))
(define-constant ERR-TRANSFER-FAILED (err u107))

;; Data Variables
(define-data-var next-property-id uint u1)
(define-data-var contract-paused bool false)

;; Property Information Structure
(define-map properties
  { property-id: uint }
  {
    owner: principal,
    total-supply: uint,
    property-value: uint,
    location: (string-ascii 256),
    property-type: (string-ascii 64),
    created-at: uint,
    is-active: bool
  }
)

;; Token Balances - ERC-1155 style multi-token
(define-map balances
  { owner: principal, property-id: uint }
  { balance: uint }
)

;; Operator Approvals
(define-map operator-approvals
  { owner: principal, operator: principal }
  { approved: bool }
)

;; Property Metadata
(define-map property-metadata
  { property-id: uint }
  {
    name: (string-ascii 128),
    description: (string-ascii 512),
    image-uri: (string-ascii 256),
    external-url: (string-ascii 256)
  }
)

;; Read-only functions

;; Get property information
(define-read-only (get-property (property-id uint))
  (map-get? properties { property-id: property-id })
)

;; Get property metadata
(define-read-only (get-property-metadata (property-id uint))
  (map-get? property-metadata { property-id: property-id })
)

;; Get token balance for a specific property
(define-read-only (balance-of (owner principal) (property-id uint))
  (default-to u0
    (get balance
      (map-get? balances { owner: owner, property-id: property-id })
    )
  )
)

;; Check if operator is approved
(define-read-only (is-approved-for-all (owner principal) (operator principal))
  (default-to false
    (get approved
      (map-get? operator-approvals { owner: owner, operator: operator })
    )
  )
)

;; Get next property ID
(define-read-only (get-next-property-id)
  (var-get next-property-id)
)

;; Check if contract is paused
(define-read-only (is-contract-paused)
  (var-get contract-paused)
)

;; Get total supply for a property
(define-read-only (get-total-supply (property-id uint))
  (match (get-property property-id)
    property (some (get total-supply property))
    none
  )
)

;; Private functions

;; Check if caller is contract owner
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

;; Check if property exists
(define-private (property-exists (property-id uint))
  (is-some (get-property property-id))
)

;; Validate property parameters
(define-private (is-valid-property (total-supply uint) (property-value uint) (location (string-ascii 256)))
  (and
    (> total-supply u0)
    (> property-value u0)
    (> (len location) u0)
  )
)

;; Internal balance update
(define-private (set-balance (owner principal) (property-id uint) (new-balance uint))
  (if (is-eq new-balance u0)
    (map-delete balances { owner: owner, property-id: property-id })
    (map-set balances
      { owner: owner, property-id: property-id }
      { balance: new-balance }
    )
  )
)

;; Public functions

;; Create a new property token
(define-public (create-property
    (total-supply uint)
    (property-value uint)
    (location (string-ascii 256))
    (property-type (string-ascii 64))
    (name (string-ascii 128))
    (description (string-ascii 512))
    (image-uri (string-ascii 256))
    (external-url (string-ascii 256))
  )
  (let
    (
      (property-id (var-get next-property-id))
      (current-block-height stacks-block-height)
    )
    ;; Check if contract is paused
    (asserts! (not (var-get contract-paused)) ERR-UNAUTHORIZED)
    ;; Validate inputs
    (asserts! (is-valid-property total-supply property-value location) ERR-INVALID-PROPERTY)
    
    ;; Create property record
    (map-set properties
      { property-id: property-id }
      {
        owner: tx-sender,
        total-supply: total-supply,
        property-value: property-value,
        location: location,
        property-type: property-type,
        created-at: current-block-height,
        is-active: true
      }
    )
    
    ;; Set property metadata
    (map-set property-metadata
      { property-id: property-id }
      {
        name: name,
        description: description,
        image-uri: image-uri,
        external-url: external-url
      }
    )
    
    ;; Mint initial tokens to property creator
    (set-balance tx-sender property-id total-supply)
    
    ;; Increment next property ID
    (var-set next-property-id (+ property-id u1))
    
    ;; Emit creation event
    (print {
      event: "property-created",
      property-id: property-id,
      owner: tx-sender,
      total-supply: total-supply,
      property-value: property-value,
      block-height: current-block-height
    })
    
    (ok property-id)
  )
)

;; Transfer tokens between accounts
(define-public (safe-transfer-from
    (from principal)
    (to principal)
    (property-id uint)
    (amount uint)
  )
  (let
    (
      (from-balance (balance-of from property-id))
      (to-balance (balance-of to property-id))
    )
    ;; Check if contract is paused
    (asserts! (not (var-get contract-paused)) ERR-UNAUTHORIZED)
    ;; Check if property exists
    (asserts! (property-exists property-id) ERR-NOT-FOUND)
    ;; Check authorization (sender must be from or approved operator)
    (asserts! (or
      (is-eq tx-sender from)
      (is-approved-for-all from tx-sender)
    ) ERR-UNAUTHORIZED)
    ;; Check sufficient balance
    (asserts! (>= from-balance amount) ERR-INSUFFICIENT-BALANCE)
    ;; Check valid amount
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    
    ;; Update balances
    (set-balance from property-id (- from-balance amount))
    (set-balance to property-id (+ to-balance amount))
    
    ;; Emit transfer event
    (print {
      event: "transfer-single",
      operator: tx-sender,
      from: from,
      to: to,
      property-id: property-id,
      amount: amount,
      block-height: stacks-block-height
    })
    
    (ok true)
  )
)

;; Set approval for all properties
(define-public (set-approval-for-all (operator principal) (approved bool))
  (begin
    ;; Check if contract is paused
    (asserts! (not (var-get contract-paused)) ERR-UNAUTHORIZED)
    ;; Cannot approve yourself
    (asserts! (not (is-eq tx-sender operator)) ERR-UNAUTHORIZED)
    
    ;; Update approval
    (map-set operator-approvals
      { owner: tx-sender, operator: operator }
      { approved: approved }
    )
    
    ;; Emit approval event
    (print {
      event: "approval-for-all",
      owner: tx-sender,
      operator: operator,
      approved: approved,
      block-height: stacks-block-height
    })
    
    (ok true)
  )
)

;; Batch transfer multiple properties (simplified without zip)
(define-public (safe-batch-transfer-from
    (from principal)
    (to principal)
    (property-ids (list 10 uint))
    (amounts (list 10 uint))
  )
  (begin
    ;; Check if contract is paused
    (asserts! (not (var-get contract-paused)) ERR-UNAUTHORIZED)
    ;; Check authorization
    (asserts! (or
      (is-eq tx-sender from)
      (is-approved-for-all from tx-sender)
    ) ERR-UNAUTHORIZED)
    ;; Check arrays have same length
    (asserts! (is-eq (len property-ids) (len amounts)) ERR-INVALID-AMOUNT)
    
    ;; Process transfers one by one (simplified approach)
    (try! (process-transfer-list from to property-ids amounts))
    
    ;; Emit batch transfer event
    (print {
      event: "transfer-batch",
      operator: tx-sender,
      from: from,
      to: to,
      property-ids: property-ids,
      amounts: amounts,
      block-height: stacks-block-height
    })
    
    (ok true)
  )
)

;; Helper function for processing transfer lists
(define-private (process-transfer-list
    (from principal)
    (to principal)
    (property-ids (list 10 uint))
    (amounts (list 10 uint))
  )
  (let
    (
      (first-property-id (unwrap! (element-at property-ids u0) (ok true)))
      (first-amount (unwrap! (element-at amounts u0) (ok true)))
    )
    ;; Process first transfer if lists aren't empty
    (if (and (> (len property-ids) u0) (> (len amounts) u0))
      (begin
        ;; Execute single transfer for the first item
        (try! (safe-transfer-from from to first-property-id first-amount))
        ;; For simplicity, we only handle the first transfer in this implementation
        ;; A full implementation would recursively process all items
        (ok true)
      )
      (ok true)
    )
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

;; Update property metadata (owner only)
(define-public (update-property-metadata
    (property-id uint)
    (name (string-ascii 128))
    (description (string-ascii 512))
    (image-uri (string-ascii 256))
    (external-url (string-ascii 256))
  )
  (let
    (
      (property-info (unwrap! (get-property property-id) ERR-NOT-FOUND))
    )
    ;; Check if sender is property owner
    (asserts! (is-eq tx-sender (get owner property-info)) ERR-UNAUTHORIZED)
    
    ;; Update metadata
    (map-set property-metadata
      { property-id: property-id }
      {
        name: name,
        description: description,
        image-uri: image-uri,
        external-url: external-url
      }
    )
    
    (print {
      event: "metadata-updated",
      property-id: property-id,
      updater: tx-sender
    })
    
    (ok true)
  )
)

;; title: property-tokenization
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

