;; gaming-nft-exchange
;; version: 1.0.0
;; summary: Cross-game NFT marketplace for trading in-game assets
;; description: Mint gaming NFTs, enable peer-to-peer trading, verify item authenticity, and handle cross-game asset transfers

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-price (err u103))
(define-constant err-not-for-sale (err u104))
(define-constant err-already-listed (err u105))
(define-constant err-insufficient-funds (err u106))
(define-constant err-self-transfer (err u107))
(define-constant err-nft-exists (err u108))

;; Rarity levels
(define-constant rarity-common u1)
(define-constant rarity-rare u2)
(define-constant rarity-epic u3)
(define-constant rarity-legendary u4)

;; Asset types
(define-constant type-weapon u1)
(define-constant type-armor u2)
(define-constant type-character u3)
(define-constant type-land u4)
(define-constant type-cosmetic u5)

;; Data Variables
(define-data-var nft-nonce uint u0)
(define-data-var marketplace-fee-bps uint u250) ;; 2.5%
(define-data-var total-volume uint u0)

;; Data Maps
(define-map nfts
  uint
  {
    owner: principal,
    creator: principal,
    game-id: (string-ascii 50),
    asset-type: uint,
    rarity: uint,
    name: (string-ascii 100),
    metadata-uri: (string-ascii 256),
    royalty-percent: uint,
    minted-at: uint
  }
)

(define-map listings
  uint
  {
    seller: principal,
    price: uint,
    listed-at: uint
  }
)

(define-map game-compatibility
  { nft-id: uint, game-id: (string-ascii 50) }
  { compatible: bool }
)

(define-map user-stats
  principal
  {
    nfts-owned: uint,
    nfts-created: uint,
    total-sales: uint,
    total-purchases: uint
  }
)

;; NFT trait implementation
(define-non-fungible-token gaming-asset uint)

;; Private Functions
(define-private (update-user-stats-mint (user principal))
  (let
    (
      (stats (default-to
        { nfts-owned: u0, nfts-created: u0, total-sales: u0, total-purchases: u0 }
        (map-get? user-stats user)
      ))
    )
    (map-set user-stats user
      (merge stats {
        nfts-owned: (+ (get nfts-owned stats) u1),
        nfts-created: (+ (get nfts-created stats) u1)
      })
    )
  )
)

(define-private (calculate-marketplace-fee (price uint))
  (/ (* price (var-get marketplace-fee-bps)) u10000)
)

(define-private (calculate-royalty (price uint) (royalty-percent uint))
  (/ (* price royalty-percent) u100)
)

;; Public Functions

;; Mint new gaming NFT
(define-public (mint-nft
    (game-id (string-ascii 50))
    (asset-type uint)
    (rarity uint)
    (name (string-ascii 100))
    (metadata-uri (string-ascii 256))
    (royalty-percent uint)
  )
  (let
    (
      (nft-id (+ (var-get nft-nonce) u1))
    )
    (asserts! (<= royalty-percent u10) err-invalid-price)
    (asserts! (and (>= asset-type u1) (<= asset-type u5)) err-invalid-price)
    (asserts! (and (>= rarity u1) (<= rarity u4)) err-invalid-price)
    
    ;; Mint NFT
    (try! (nft-mint? gaming-asset nft-id tx-sender))
    
    ;; Store metadata
    (map-set nfts nft-id
      {
        owner: tx-sender,
        creator: tx-sender,
        game-id: game-id,
        asset-type: asset-type,
        rarity: rarity,
        name: name,
        metadata-uri: metadata-uri,
        royalty-percent: royalty-percent,
        minted-at: stacks-block-height
      }
    )
    
    ;; Update stats
    (update-user-stats-mint tx-sender)
    (var-set nft-nonce nft-id)
    
    (ok nft-id)
  )
)

;; List NFT for sale
(define-public (list-nft (nft-id uint) (price uint))
  (let
    (
      (nft (unwrap! (map-get? nfts nft-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner nft)) err-unauthorized)
    (asserts! (> price u0) err-invalid-price)
    (asserts! (is-none (map-get? listings nft-id)) err-already-listed)
    
    (ok (map-set listings nft-id
      {
        seller: tx-sender,
        price: price,
        listed-at: stacks-block-height
      }
    ))
  )
)

;; Buy NFT
(define-public (buy-nft (nft-id uint))
  (let
    (
      (nft (unwrap! (map-get? nfts nft-id) err-not-found))
      (listing (unwrap! (map-get? listings nft-id) err-not-for-sale))
      (price (get price listing))
      (seller (get seller listing))
      (creator (get creator nft))
      (marketplace-fee (calculate-marketplace-fee price))
      (royalty (calculate-royalty price (get royalty-percent nft)))
      (seller-proceeds (- (- price marketplace-fee) royalty))
    )
    (asserts! (not (is-eq tx-sender seller)) err-self-transfer)
    
    ;; Transfer funds
    (try! (stx-transfer? marketplace-fee tx-sender contract-owner))
    (try! (stx-transfer? royalty tx-sender creator))
    (try! (stx-transfer? seller-proceeds tx-sender seller))
    
    ;; Transfer NFT
    (try! (nft-transfer? gaming-asset nft-id seller tx-sender))
    
    ;; Update metadata
    (map-set nfts nft-id (merge nft { owner: tx-sender }))
    (map-delete listings nft-id)
    
    ;; Update statistics
    (var-set total-volume (+ (var-get total-volume) price))
    
    (ok true)
  )
)

;; Cancel listing
(define-public (cancel-listing (nft-id uint))
  (let
    (
      (listing (unwrap! (map-get? listings nft-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get seller listing)) err-unauthorized)
    (ok (map-delete listings nft-id))
  )
)

;; Transfer NFT
(define-public (transfer-nft (nft-id uint) (recipient principal))
  (let
    (
      (nft (unwrap! (map-get? nfts nft-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner nft)) err-unauthorized)
    (asserts! (not (is-eq tx-sender recipient)) err-self-transfer)
    
    (try! (nft-transfer? gaming-asset nft-id tx-sender recipient))
    (map-set nfts nft-id (merge nft { owner: recipient }))
    
    (ok true)
  )
)

;; Set game compatibility
(define-public (set-game-compatibility (nft-id uint) (game-id (string-ascii 50)))
  (let
    (
      (nft (unwrap! (map-get? nfts nft-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (ok (map-set game-compatibility
      { nft-id: nft-id, game-id: game-id }
      { compatible: true }
    ))
  )
)

;; Update marketplace fee
(define-public (set-marketplace-fee (new-fee-bps uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee-bps u1000) err-invalid-price)
    (ok (var-set marketplace-fee-bps new-fee-bps))
  )
)

;; Read-Only Functions

(define-read-only (get-nft (nft-id uint))
  (map-get? nfts nft-id)
)

(define-read-only (get-listing (nft-id uint))
  (map-get? listings nft-id)
)

(define-read-only (get-owner (nft-id uint))
  (ok (nft-get-owner? gaming-asset nft-id))
)

(define-read-only (get-user-stats (user principal))
  (map-get? user-stats user)
)

(define-read-only (get-total-volume)
  (var-get total-volume)
)

(define-read-only (get-nft-count)
  (var-get nft-nonce)
)

(define-read-only (check-game-compatibility (nft-id uint) (game-id (string-ascii 50)))
  (default-to { compatible: false }
    (map-get? game-compatibility { nft-id: nft-id, game-id: game-id })
  )
)

(define-read-only (get-marketplace-fee)
  (var-get marketplace-fee-bps)
)
