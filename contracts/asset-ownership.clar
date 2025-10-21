;; Asset Ownership Contract
;; Manages true ownership of in-game assets with cross-game compatibility and marketplace functionality

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-not-owner (err u100))
(define-constant err-asset-not-found (err u101))
(define-constant err-insufficient-funds (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-asset-locked (err u104))
(define-constant err-invalid-game (err u105))
(define-constant err-marketplace-closed (err u106))
(define-constant err-asset-already-exists (err u107))

;; Data Variables
(define-data-var asset-counter uint u0)
(define-data-var marketplace-enabled bool true)
(define-data-var platform-fee-percentage uint u250) ;; 2.5%
(define-data-var verification-required bool true)

;; Data Maps
(define-map assets
  { asset-id: uint }
  {
    owner: principal,
    creator: principal,
    name: (string-ascii 64),
    description: (string-ascii 256),
    asset-type: (string-ascii 32),
    game-origin: (string-ascii 64),
    rarity: uint,
    transferable: bool,
    verified: bool,
    metadata-uri: (string-ascii 256),
    created-at: uint
  }
)

(define-map asset-prices
  { asset-id: uint }
  { price: uint, listed: bool, seller: principal }
)

(define-map game-compatibility
  { asset-id: uint, game-id: (string-ascii 64) }
  { compatible: bool, last-updated: uint }
)

(define-map user-assets
  { user: principal }
  { asset-count: uint, total-value: uint }
)

(define-map asset-inheritance
  { asset-id: uint }
  { beneficiary: principal, activated: bool }
)

(define-map verified-games
  { game-id: (string-ascii 64) }
  { verified: bool, integration-fee: uint }
)

(define-map asset-transfer-locks
  { asset-id: uint }
  { locked: bool, unlock-height: uint, reason: (string-ascii 128) }
)

;; Public Functions

;; Create a new asset
(define-public (create-asset
  (name (string-ascii 64))
  (description (string-ascii 256))
  (asset-type (string-ascii 32))
  (game-origin (string-ascii 64))
  (rarity uint)
  (metadata-uri (string-ascii 256))
)
  (let
    (
      (asset-id (+ (var-get asset-counter) u1))
      (current-block stacks-block-height)
    )
    (asserts! (> (len name) u0) (err u108))
    (asserts! (<= rarity u5) (err u109))
    
    (map-set assets
      { asset-id: asset-id }
      {
        owner: tx-sender,
        creator: tx-sender,
        name: name,
        description: description,
        asset-type: asset-type,
        game-origin: game-origin,
        rarity: rarity,
        transferable: true,
        verified: false,
        metadata-uri: metadata-uri,
        created-at: current-block
      }
    )
    
    (map-set user-assets
      { user: tx-sender }
      {
        asset-count: (+ (get-user-asset-count tx-sender) u1),
        total-value: u0
      }
    )
    
    (var-set asset-counter asset-id)
    (ok asset-id)
  )
)

;; Transfer asset to another user
(define-public (transfer-asset (asset-id uint) (recipient principal))
  (let
    (
      (asset-data (unwrap! (map-get? assets { asset-id: asset-id }) err-asset-not-found))
      (lock-data (default-to { locked: false, unlock-height: u0, reason: "" }
                             (map-get? asset-transfer-locks { asset-id: asset-id })))
    )
    (asserts! (is-eq tx-sender (get owner asset-data)) err-unauthorized)
    (asserts! (get transferable asset-data) err-asset-locked)
    (asserts! (not (get locked lock-data)) err-asset-locked)
    (asserts! (not (is-eq tx-sender recipient)) (err u110))
    
    ;; Update asset owner
    (map-set assets
      { asset-id: asset-id }
      (merge asset-data { owner: recipient })
    )
    
    ;; Update user asset counts
    (map-set user-assets
      { user: tx-sender }
      {
        asset-count: (- (get-user-asset-count tx-sender) u1),
        total-value: u0
      }
    )
    
    (map-set user-assets
      { user: recipient }
      {
        asset-count: (+ (get-user-asset-count recipient) u1),
        total-value: u0
      }
    )
    
    (ok true)
  )
)

;; List asset for sale
(define-public (list-asset-for-sale (asset-id uint) (price uint))
  (let
    (
      (asset-data (unwrap! (map-get? assets { asset-id: asset-id }) err-asset-not-found))
    )
    (asserts! (is-eq tx-sender (get owner asset-data)) err-unauthorized)
    (asserts! (var-get marketplace-enabled) err-marketplace-closed)
    (asserts! (> price u0) (err u111))
    
    (map-set asset-prices
      { asset-id: asset-id }
      { price: price, listed: true, seller: tx-sender }
    )
    
    (ok true)
  )
)

;; Purchase asset from marketplace
(define-public (purchase-asset (asset-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? assets { asset-id: asset-id }) err-asset-not-found))
      (price-data (unwrap! (map-get? asset-prices { asset-id: asset-id }) (err u112)))
      (platform-fee (/ (* (get price price-data) (var-get platform-fee-percentage)) u10000))
      (seller-amount (- (get price price-data) platform-fee))
    )
    (asserts! (get listed price-data) (err u113))
    (asserts! (not (is-eq tx-sender (get seller price-data))) (err u114))
    
    ;; Transfer STX from buyer to seller and platform
    (try! (stx-transfer? seller-amount tx-sender (get seller price-data)))
    (try! (stx-transfer? platform-fee tx-sender contract-owner))
    
    ;; Transfer asset ownership
    (map-set assets
      { asset-id: asset-id }
      (merge asset-data { owner: tx-sender })
    )
    
    ;; Remove from marketplace
    (map-delete asset-prices { asset-id: asset-id })
    
    ;; Update user asset counts
    (map-set user-assets
      { user: (get seller price-data) }
      {
        asset-count: (- (get-user-asset-count (get seller price-data)) u1),
        total-value: u0
      }
    )
    
    (map-set user-assets
      { user: tx-sender }
      {
        asset-count: (+ (get-user-asset-count tx-sender) u1),
        total-value: u0
      }
    )
    
    (ok true)
  )
)

;; Set game compatibility for asset
(define-public (set-game-compatibility (asset-id uint) (game-id (string-ascii 64)) (compatible bool))
  (let
    (
      (asset-data (unwrap! (map-get? assets { asset-id: asset-id }) err-asset-not-found))
      (game-verified (default-to { verified: false, integration-fee: u0 }
                                 (map-get? verified-games { game-id: game-id })))
    )
    (asserts! (is-eq tx-sender (get owner asset-data)) err-unauthorized)
    (asserts! (get verified game-verified) err-invalid-game)
    
    (map-set game-compatibility
      { asset-id: asset-id, game-id: game-id }
      { compatible: compatible, last-updated: stacks-block-height }
    )
    
    (ok true)
  )
)

;; Set inheritance beneficiary
(define-public (set-inheritance-beneficiary (asset-id uint) (beneficiary principal))
  (let
    (
      (asset-data (unwrap! (map-get? assets { asset-id: asset-id }) err-asset-not-found))
    )
    (asserts! (is-eq tx-sender (get owner asset-data)) err-unauthorized)
    (asserts! (not (is-eq tx-sender beneficiary)) (err u115))
    
    (map-set asset-inheritance
      { asset-id: asset-id }
      { beneficiary: beneficiary, activated: false }
    )
    
    (ok true)
  )
)

;; Admin function to verify game
(define-public (verify-game (game-id (string-ascii 64)) (integration-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    
    (map-set verified-games
      { game-id: game-id }
      { verified: true, integration-fee: integration-fee }
    )
    
    (ok true)
  )
)

;; Admin function to verify asset
(define-public (verify-asset (asset-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? assets { asset-id: asset-id }) err-asset-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    
    (map-set assets
      { asset-id: asset-id }
      (merge asset-data { verified: true })
    )
    
    (ok true)
  )
)

;; Read-only Functions

;; Get asset details
(define-read-only (get-asset (asset-id uint))
  (map-get? assets { asset-id: asset-id })
)

;; Get asset price info
(define-read-only (get-asset-price (asset-id uint))
  (map-get? asset-prices { asset-id: asset-id })
)

;; Get user asset count
(define-read-only (get-user-asset-count (user principal))
  (default-to u0 (get asset-count (map-get? user-assets { user: user })))
)

;; Check game compatibility
(define-read-only (is-asset-compatible (asset-id uint) (game-id (string-ascii 64)))
  (default-to false (get compatible (map-get? game-compatibility { asset-id: asset-id, game-id: game-id })))
)

;; Get inheritance info
(define-read-only (get-inheritance-info (asset-id uint))
  (map-get? asset-inheritance { asset-id: asset-id })
)

;; Get current asset counter
(define-read-only (get-asset-counter)
  (var-get asset-counter)
)

;; Check if marketplace is enabled
(define-read-only (is-marketplace-enabled)
  (var-get marketplace-enabled)
)

;; Get platform fee percentage
(define-read-only (get-platform-fee-percentage)
  (var-get platform-fee-percentage)
)

