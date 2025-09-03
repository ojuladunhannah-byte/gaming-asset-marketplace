;; Gaming Asset Marketplace
;; A decentralized marketplace for virtual game assets with cross-game compatibility

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_ASSET_NOT_FOUND (err u101))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u102))
(define-constant ERR_ASSET_NOT_FOR_SALE (err u103))
(define-constant ERR_ALREADY_LISTED (err u104))
(define-constant ERR_INVALID_PRICE (err u105))
(define-constant ERR_CANNOT_BUY_OWN_ASSET (err u106))
(define-constant ERR_ASSET_TRANSFER_FAILED (err u107))

;; Data Variables
(define-data-var asset-id-counter uint u1)
(define-data-var marketplace-fee-rate uint u250) ;; 2.5%

;; Data Maps
(define-map assets
  { asset-id: uint }
  {
    owner: principal,
    name: (string-ascii 64),
    description: (string-ascii 256),
    game-id: (string-ascii 32),
    asset-type: (string-ascii 32),
    rarity: (string-ascii 16),
    metadata-uri: (optional (string-ascii 128)),
    created-at: uint,
    verified: bool
  }
)

(define-map asset-listings
  { asset-id: uint }
  {
    price: uint,
    listed-at: uint,
    active: bool
  }
)

(define-map user-assets
  { owner: principal, asset-id: uint }
  { owned: bool }
)

(define-map game-compatibility
  { game-id: (string-ascii 32) }
  { verified: bool, name: (string-ascii 64) }
)

;; Private Functions
(define-private (transfer-asset (asset-id uint) (from principal) (to principal))
  (begin
    ;; Remove from previous owner
    (map-delete user-assets { owner: from, asset-id: asset-id })
    ;; Add to new owner
    (map-set user-assets { owner: to, asset-id: asset-id } { owned: true })
    ;; Update asset owner
    (match (map-get? assets { asset-id: asset-id })
      asset-data (begin
        (map-set assets 
          { asset-id: asset-id }
          (merge asset-data { owner: to })
        )
        (ok true)
      )
      ERR_ASSET_NOT_FOUND
    )
  )
)

(define-private (calculate-fee (price uint))
  (/ (* price (var-get marketplace-fee-rate)) u10000)
)

;; Read-only Functions
(define-read-only (get-asset (asset-id uint))
  (map-get? assets { asset-id: asset-id })
)

(define-read-only (get-asset-listing (asset-id uint))
  (map-get? asset-listings { asset-id: asset-id })
)

(define-read-only (is-asset-owner (asset-id uint) (user principal))
  (match (map-get? assets { asset-id: asset-id })
    asset-data (is-eq (get owner asset-data) user)
    false
  )
)

(define-read-only (user-owns-asset (owner principal) (asset-id uint))
  (default-to false
    (get owned (map-get? user-assets { owner: owner, asset-id: asset-id }))
  )
)

(define-read-only (get-next-asset-id)
  (var-get asset-id-counter)
)

(define-read-only (get-game-info (game-id (string-ascii 32)))
  (map-get? game-compatibility { game-id: game-id })
)

(define-read-only (get-marketplace-fee-rate)
  (var-get marketplace-fee-rate)
)

;; Public Functions
(define-public (mint-asset 
  (name (string-ascii 64))
  (description (string-ascii 256))
  (game-id (string-ascii 32))
  (asset-type (string-ascii 32))
  (rarity (string-ascii 16))
  (metadata-uri (optional (string-ascii 128)))
)
  (let
    (
      (asset-id (var-get asset-id-counter))
      (current-block stacks-block-height)
    )
    ;; Create the asset
    (map-set assets
      { asset-id: asset-id }
      {
        owner: tx-sender,
        name: name,
        description: description,
        game-id: game-id,
        asset-type: asset-type,
        rarity: rarity,
        metadata-uri: metadata-uri,
        created-at: current-block,
        verified: false
      }
    )
    ;; Set ownership
    (map-set user-assets
      { owner: tx-sender, asset-id: asset-id }
      { owned: true }
    )
    ;; Increment counter
    (var-set asset-id-counter (+ asset-id u1))
    (ok asset-id)
  )
)

(define-public (list-asset (asset-id uint) (price uint))
  (let
    (
      (asset-data (unwrap! (map-get? assets { asset-id: asset-id }) ERR_ASSET_NOT_FOUND))
      (current-block stacks-block-height)
    )
    ;; Verify ownership
    (asserts! (is-eq (get owner asset-data) tx-sender) ERR_UNAUTHORIZED)
    ;; Verify price is valid
    (asserts! (> price u0) ERR_INVALID_PRICE)
    ;; Check if already listed
    (asserts! (is-none (map-get? asset-listings { asset-id: asset-id })) ERR_ALREADY_LISTED)
    
    ;; Create listing
    (map-set asset-listings
      { asset-id: asset-id }
      {
        price: price,
        listed-at: current-block,
        active: true
      }
    )
    (ok true)
  )
)

(define-public (delist-asset (asset-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? assets { asset-id: asset-id }) ERR_ASSET_NOT_FOUND))
    )
    ;; Verify ownership
    (asserts! (is-eq (get owner asset-data) tx-sender) ERR_UNAUTHORIZED)
    ;; Remove listing
    (map-delete asset-listings { asset-id: asset-id })
    (ok true)
  )
)

(define-public (buy-asset (asset-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? assets { asset-id: asset-id }) ERR_ASSET_NOT_FOUND))
      (listing-data (unwrap! (map-get? asset-listings { asset-id: asset-id }) ERR_ASSET_NOT_FOR_SALE))
      (seller (get owner asset-data))
      (price (get price listing-data))
      (fee (calculate-fee price))
      (seller-amount (- price fee))
    )
    ;; Verify buyer is not the seller
    (asserts! (not (is-eq tx-sender seller)) ERR_CANNOT_BUY_OWN_ASSET)
    ;; Verify listing is active
    (asserts! (get active listing-data) ERR_ASSET_NOT_FOR_SALE)
    
    ;; Transfer payment to seller
    (try! (stx-transfer? seller-amount tx-sender seller))
    ;; Transfer fee to contract owner
    (try! (stx-transfer? fee tx-sender CONTRACT_OWNER))
    
    ;; Transfer asset ownership
    (try! (transfer-asset asset-id seller tx-sender))
    
    ;; Remove listing
    (map-delete asset-listings { asset-id: asset-id })
    
    (ok true)
  )
)

(define-public (update-price (asset-id uint) (new-price uint))
  (let
    (
      (asset-data (unwrap! (map-get? assets { asset-id: asset-id }) ERR_ASSET_NOT_FOUND))
      (listing-data (unwrap! (map-get? asset-listings { asset-id: asset-id }) ERR_ASSET_NOT_FOR_SALE))
    )
    ;; Verify ownership
    (asserts! (is-eq (get owner asset-data) tx-sender) ERR_UNAUTHORIZED)
    ;; Verify price is valid
    (asserts! (> new-price u0) ERR_INVALID_PRICE)
    
    ;; Update listing price
    (map-set asset-listings
      { asset-id: asset-id }
      (merge listing-data { price: new-price })
    )
    (ok true)
  )
)

(define-public (verify-asset (asset-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? assets { asset-id: asset-id }) ERR_ASSET_NOT_FOUND))
    )
    ;; Only contract owner can verify
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    ;; Update verification status
    (map-set assets
      { asset-id: asset-id }
      (merge asset-data { verified: true })
    )
    (ok true)
  )
)

(define-public (add-game-compatibility (game-id (string-ascii 32)) (game-name (string-ascii 64)))
  ;; Only contract owner can add games
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (map-set game-compatibility
      { game-id: game-id }
      { verified: true, name: game-name }
    )
    (ok true)
  )
)

(define-public (set-marketplace-fee (new-rate uint))
  ;; Only contract owner can set fees (max 10%)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (<= new-rate u1000) ERR_INVALID_PRICE)
    (var-set marketplace-fee-rate new-rate)
    (ok true)
  )
)
