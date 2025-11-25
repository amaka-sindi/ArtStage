;; title: ArtStage
;; version: 1.0.0
;; summary: Protocol for minting live performance art and theatrical work ownership on-chain
;; description: This contract allows creators to mint NFTs representing live performances,
;;              theatrical works, and performance art with detailed metadata including
;;              performance dates, venues, and ownership tracking.

;; traits
;; Define NFT trait locally for SIP-009 compatibility
(define-trait nft-trait
  (
    ;; Last token ID, limited to uint range
    (get-last-token-id () (response uint uint))

    ;; URI for metadata associated with the token
    (get-token-uri (uint) (response (optional (string-ascii 256)) uint))

    ;; Owner of a given token identifier
    (get-owner (uint) (response (optional principal) uint))

    ;; Transfer from the sender to a new principal
    (transfer (uint principal principal) (response bool uint))
  )
)

;; token definitions
;; Define the ArtStage NFT
(define-non-fungible-token art-stage-nft uint)

;; constants
;; Contract owner
(define-constant contract-owner tx-sender)

;; Error codes
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-token-exists (err u102))
(define-constant err-token-not-found (err u103))
(define-constant err-invalid-metadata (err u104))
(define-constant err-transfer-failed (err u105))
(define-constant err-unauthorized (err u106))

;; data vars
;; Counter for NFT IDs
(define-data-var last-token-id uint u0)

;; Total number of performances minted
(define-data-var total-performances uint u0)

;; Contract pause state for emergency situations
(define-data-var contract-paused bool false)

;; data maps
;; Map token ID to performance metadata URI (IPFS or other decentralized storage)
(define-map token-metadata-uri uint (string-ascii 256))

;; Map token ID to performance title
(define-map performance-title uint (string-utf8 100))

;; Map token ID to artist/creator
(define-map performance-artist uint principal)

;; Map token ID to performance venue
(define-map performance-venue uint (string-utf8 100))

;; Map token ID to performance date (timestamp)
(define-map performance-date uint uint)

;; Map token ID to performance type (theater, dance, music, etc.)
(define-map performance-type uint (string-ascii 50))

;; Map token ID to royalty percentage (in basis points, e.g., 500 = 5%)
(define-map token-royalty uint uint)

;; Map to track approved operators for each owner
(define-map operator-approvals {owner: principal, operator: principal} bool)

;; public functions

;; Mint a new performance NFT
;; @param title: The title of the performance
;; @param venue: The venue where the performance took place
;; @param performance-date-timestamp: Unix timestamp of the performance
;; @param perf-type: Type of performance (e.g., "theater", "dance", "music")
;; @param metadata-uri: URI to detailed metadata (IPFS hash, etc.)
;; @param royalty-basis-points: Royalty percentage in basis points (e.g., 500 = 5%)
(define-public (mint-performance
    (title (string-utf8 100))
    (venue (string-utf8 100))
    (performance-date-timestamp uint)
    (perf-type (string-ascii 50))
    (metadata-uri (string-ascii 256))
    (royalty-basis-points uint))
  (let
    (
      (token-id (+ (var-get last-token-id) u1))
    )
    ;; Check if contract is paused
    (asserts! (not (var-get contract-paused)) err-unauthorized)

    ;; Validate inputs
    (asserts! (> (len title) u0) err-invalid-metadata)
    (asserts! (> (len venue) u0) err-invalid-metadata)
    (asserts! (> (len metadata-uri) u0) err-invalid-metadata)
    (asserts! (<= royalty-basis-points u10000) err-invalid-metadata) ;; Max 100%

    ;; Mint the NFT to the caller
    (try! (nft-mint? art-stage-nft token-id tx-sender))

    ;; Store metadata
    (map-set token-metadata-uri token-id metadata-uri)
    (map-set performance-title token-id title)
    (map-set performance-artist token-id tx-sender)
    (map-set performance-venue token-id venue)
    (map-set performance-date token-id performance-date-timestamp)
    (map-set performance-type token-id perf-type)
    (map-set token-royalty token-id royalty-basis-points)

    ;; Update counters
    (var-set last-token-id token-id)
    (var-set total-performances (+ (var-get total-performances) u1))

    ;; Return the token ID
    (ok token-id)
  )
)

;; Transfer a performance NFT
;; @param token-id: The ID of the token to transfer
;; @param sender: The current owner
;; @param recipient: The new owner
(define-public (transfer (token-id uint) (sender principal) (recipient principal))
  (begin
    ;; Verify ownership and authorization
    (asserts! (or (is-eq tx-sender sender) (is-approved-operator sender tx-sender)) err-not-token-owner)

    ;; Transfer the NFT
    (try! (nft-transfer? art-stage-nft token-id sender recipient))

    (ok true)
  )
)

;; Set an operator to manage all of caller's tokens
;; @param operator: The principal to approve/revoke
;; @param approved: True to approve, false to revoke
(define-public (set-approval-for-all (operator principal) (approved bool))
  (ok (map-set operator-approvals {owner: tx-sender, operator: operator} approved))
)

;; Burn a performance NFT (only owner can burn)
;; @param token-id: The ID of the token to burn
(define-public (burn (token-id uint))
  (let
    (
      (owner (unwrap! (nft-get-owner? art-stage-nft token-id) err-token-not-found))
    )
    ;; Only the owner can burn their token
    (asserts! (is-eq tx-sender owner) err-not-token-owner)

    ;; Burn the NFT
    (try! (nft-burn? art-stage-nft token-id owner))

    ;; Clean up metadata
    (map-delete token-metadata-uri token-id)
    (map-delete performance-title token-id)
    (map-delete performance-venue token-id)
    (map-delete performance-date token-id)
    (map-delete performance-type token-id)
    (map-delete token-royalty token-id)

    (ok true)
  )
)

;; Update metadata URI (only token owner)
;; @param token-id: The ID of the token
;; @param new-uri: The new metadata URI
(define-public (update-token-uri (token-id uint) (new-uri (string-ascii 256)))
  (let
    (
      (owner (unwrap! (nft-get-owner? art-stage-nft token-id) err-token-not-found))
    )
    ;; Only the owner can update metadata
    (asserts! (is-eq tx-sender owner) err-not-token-owner)
    (asserts! (> (len new-uri) u0) err-invalid-metadata)

    ;; Update the URI
    (ok (map-set token-metadata-uri token-id new-uri))
  )
)

;; Emergency pause/unpause (only contract owner)
;; @param paused: True to pause, false to unpause
(define-public (set-contract-paused (paused bool))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (var-set contract-paused paused))
  )
)

;; read only functions

;; Get the last minted token ID
(define-read-only (get-last-token-id)
  (ok (var-get last-token-id))
)

;; Get total number of performances minted
(define-read-only (get-total-performances)
  (ok (var-get total-performances))
)

;; Get the owner of a specific token (SIP-009 compliance)
;; @param token-id: The ID of the token
(define-read-only (get-owner (token-id uint))
  (ok (nft-get-owner? art-stage-nft token-id))
)

;; Get token URI (SIP-009 compliance)
;; @param token-id: The ID of the token
(define-read-only (get-token-uri (token-id uint))
  (ok (map-get? token-metadata-uri token-id))
)

;; Get performance title
;; @param token-id: The ID of the token
(define-read-only (get-performance-title (token-id uint))
  (ok (map-get? performance-title token-id))
)

;; Get performance artist
;; @param token-id: The ID of the token
(define-read-only (get-performance-artist (token-id uint))
  (ok (map-get? performance-artist token-id))
)

;; Get performance venue
;; @param token-id: The ID of the token
(define-read-only (get-performance-venue (token-id uint))
  (ok (map-get? performance-venue token-id))
)

;; Get performance date
;; @param token-id: The ID of the token
(define-read-only (get-performance-date (token-id uint))
  (ok (map-get? performance-date token-id))
)

;; Get performance type
;; @param token-id: The ID of the token
(define-read-only (get-performance-type (token-id uint))
  (ok (map-get? performance-type token-id))
)

;; Get token royalty percentage in basis points
;; @param token-id: The ID of the token
(define-read-only (get-token-royalty (token-id uint))
  (ok (map-get? token-royalty token-id))
)

;; Check if an operator is approved for all tokens of an owner
;; @param owner: The token owner
;; @param operator: The operator to check
(define-read-only (is-approved-operator (owner principal) (operator principal))
  (default-to false (map-get? operator-approvals {owner: owner, operator: operator}))
)

;; Check if contract is paused
(define-read-only (is-contract-paused)
  (ok (var-get contract-paused))
)

;; Get complete performance metadata
;; @param token-id: The ID of the token
(define-read-only (get-performance-metadata (token-id uint))
  (ok {
    title: (map-get? performance-title token-id),
    artist: (map-get? performance-artist token-id),
    venue: (map-get? performance-venue token-id),
    date: (map-get? performance-date token-id),
    type: (map-get? performance-type token-id),
    metadata-uri: (map-get? token-metadata-uri token-id),
    royalty: (map-get? token-royalty token-id),
    owner: (nft-get-owner? art-stage-nft token-id)
  })
)

;; private functions
;; (none currently needed)
