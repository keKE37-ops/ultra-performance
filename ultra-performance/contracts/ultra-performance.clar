;; UltraPerformance - Performance Rights Management

;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-WORK-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-REGISTERED (err u102))
(define-constant ERR-INSUFFICIENT-TOKENS (err u103))
(define-constant ERR-INVALID-PARAMS (err u104))
(define-constant ERR-NFT-NOT-FOUND (err u105))
(define-constant ERR-LICENSE-EXPIRED (err u106))

;; Platform fee: 2.5% (25 out of 1000)
(define-constant PLATFORM-FEE-RATE u25)
(define-constant FEE-DENOMINATOR u1000)

;; ============================================================
;; DATA VARS
;; ============================================================

(define-data-var next-work-id uint u1)
(define-data-var next-nft-id uint u1)
(define-data-var platform-revenue uint u0)

;; ============================================================
;; FUNGIBLE TOKEN: Performance Token (PERF)
;; Used by venues to purchase performance rights
;; ============================================================

(define-fungible-token performance-token)

;; ============================================================
;; NON-FUNGIBLE TOKEN: Performance Rights NFT
;; Represents a minted creative work with embedded licensing
;; ============================================================

(define-non-fungible-token performance-rights-nft uint)

;; ============================================================
;; DATA MAPS
;; ============================================================

;; Creative work registry
;; Stores Performance DNA fingerprint and royalty configuration
(define-map creative-works
  { work-id: uint }
  {
    ;; Performance DNA: cryptographic fingerprint fields
    content-hash: (buff 32),
    creator: principal,
    registered-at: uint,
    title: (string-ascii 128),
    ;; Royalty configuration
    royalty-rate: uint,        ;; out of 1000
    total-earned: uint,
    is-active: bool
  }
)

;; Collaborator splits for a given work
;; Each collaborator entry stores their share (out of 1000)
(define-map collaborator-splits
  { work-id: uint, collaborator: principal }
  { share: uint }
)

;; List of collaborators per work (up to 10)
(define-map work-collaborators
  { work-id: uint }
  { collaborators: (list 10 principal) }
)

;; NFT metadata: links an NFT token to a work and licensing terms
(define-map nft-licenses
  { nft-id: uint }
  {
    work-id: uint,
    territory: (string-ascii 64),
    license-type: (string-ascii 32),   ;; e.g. "exclusive" or "non-exclusive"
    expires-at: uint,                  ;; block height, 0 = perpetual
    is-valid: bool
  }
)

;; Venue performance tokens balance tracking (mirrors FT but adds context)
(define-map venue-licenses
  { venue: principal, work-id: uint }
  {
    tokens-deposited: uint,
    licensed-until: uint,    ;; block height
    usage-count: uint
  }
)

;; Infringement claims raised by the AI Content Recognition Engine (oracle)
(define-map infringement-claims
  { claim-id: uint }
  {
    work-id: uint,
    infringing-party: principal,
    detected-at: uint,
    claim-amount: uint,
    resolved: bool
  }
)

(define-data-var next-claim-id uint u1)

;; ============================================================
;; PRIVATE HELPERS
;; ============================================================

;; Compute platform fee from an amount
(define-private (calc-platform-fee (amount uint))
  (/ (* amount PLATFORM-FEE-RATE) FEE-DENOMINATOR)
)

;; Compute creator/collaborator payout after platform fee
(define-private (calc-net-amount (amount uint))
  (- amount (calc-platform-fee amount))
)

;; ============================================================
;; PUBLIC: CREATOR FUNCTIONS
;; ============================================================

;; Register a new creative work and generate its Performance DNA
(define-public (register-work
    (content-hash (buff 32))
    (title (string-ascii 128))
    (royalty-rate uint))
  (let (
    (work-id (var-get next-work-id))
  )
    (asserts! (<= royalty-rate u1000) ERR-INVALID-PARAMS)
    (map-set creative-works
      { work-id: work-id }
      {
        content-hash: content-hash,
        creator: tx-sender,
        registered-at: block-height,
        title: title,
        royalty-rate: royalty-rate,
        total-earned: u0,
        is-active: true
      }
    )
    (var-set next-work-id (+ work-id u1))
    (ok work-id)
  )
)

;; Add collaborators with revenue splits to a work
;; Caller must be the work creator
;; Pass up to 10 collaborators and a matching list of shares (out of 1000)
(define-public (set-collaborators
    (work-id uint)
    (collaborators (list 10 principal))
    (shares (list 10 uint)))
  (let (
    (work (unwrap! (map-get? creative-works { work-id: work-id }) ERR-WORK-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get creator work)) ERR-NOT-AUTHORIZED)
    ;; Store the collaborator list for enumeration
    (map-set work-collaborators { work-id: work-id } { collaborators: collaborators })
    ;; Store each collaborator split by explicit index access
    (store-split-at work-id collaborators shares u0)
    (store-split-at work-id collaborators shares u1)
    (store-split-at work-id collaborators shares u2)
    (store-split-at work-id collaborators shares u3)
    (store-split-at work-id collaborators shares u4)
    (store-split-at work-id collaborators shares u5)
    (store-split-at work-id collaborators shares u6)
    (store-split-at work-id collaborators shares u7)
    (store-split-at work-id collaborators shares u8)
    (store-split-at work-id collaborators shares u9)
    (ok true)
  )
)

;; Mint a Performance Rights NFT for a registered work
;; Embeds territory and licensing terms on-chain
(define-public (mint-performance-nft
    (work-id uint)
    (territory (string-ascii 64))
    (license-type (string-ascii 32))
    (expires-at uint))
  (let (
    (work (unwrap! (map-get? creative-works { work-id: work-id }) ERR-WORK-NOT-FOUND))
    (nft-id (var-get next-nft-id))
  )
    (asserts! (is-eq tx-sender (get creator work)) ERR-NOT-AUTHORIZED)
    (asserts! (get is-active work) ERR-NOT-AUTHORIZED)
    (try! (nft-mint? performance-rights-nft nft-id tx-sender))
    (map-set nft-licenses
      { nft-id: nft-id }
      {
        work-id: work-id,
        territory: territory,
        license-type: license-type,
        expires-at: expires-at,
        is-valid: true
      }
    )
    (var-set next-nft-id (+ nft-id u1))
    (ok nft-id)
  )
)

;; ============================================================
;; PUBLIC: VENUE FUNCTIONS
;; ============================================================

;; Venue deposits Performance Tokens to license a work for a number of blocks
(define-public (purchase-venue-license
    (work-id uint)
    (token-amount uint)
    (duration-blocks uint))
  (let (
    (work (unwrap! (map-get? creative-works { work-id: work-id }) ERR-WORK-NOT-FOUND))
    (fee (calc-platform-fee token-amount))
    (net (calc-net-amount token-amount))
    (creator (get creator work))
    (existing (default-to
      { tokens-deposited: u0, licensed-until: u0, usage-count: u0 }
      (map-get? venue-licenses { venue: tx-sender, work-id: work-id })
    ))
  )
    (asserts! (get is-active work) ERR-NOT-AUTHORIZED)
    (asserts! (> token-amount u0) ERR-INVALID-PARAMS)
    ;; Transfer tokens from venue to contract (platform fee) and creator (net)
    (try! (ft-transfer? performance-token fee tx-sender (as-contract tx-sender)))
    (try! (ft-transfer? performance-token net tx-sender creator))
    ;; Accumulate platform revenue
    (var-set platform-revenue (+ (var-get platform-revenue) fee))
    ;; Update work earnings
    (map-set creative-works { work-id: work-id }
      (merge work { total-earned: (+ (get total-earned work) net) })
    )
    ;; Record venue license
    (map-set venue-licenses
      { venue: tx-sender, work-id: work-id }
      {
        tokens-deposited: (+ (get tokens-deposited existing) token-amount),
        licensed-until: (+ block-height duration-blocks),
        usage-count: (get usage-count existing)
      }
    )
    (ok true)
  )
)

;; Record a venue usage event (e.g. IoT sensor confirmation or QR scan)
(define-public (record-usage (work-id uint))
  (let (
    (license (unwrap! (map-get? venue-licenses { venue: tx-sender, work-id: work-id }) ERR-WORK-NOT-FOUND))
  )
    (asserts! (>= (get licensed-until license) block-height) ERR-LICENSE-EXPIRED)
    (map-set venue-licenses
      { venue: tx-sender, work-id: work-id }
      (merge license { usage-count: (+ (get usage-count license) u1) })
    )
    (ok true)
  )
)

;; ============================================================
;; PUBLIC: PERFORMANCE TOKEN MANAGEMENT
;; ============================================================

;; Mint performance tokens (only contract owner, e.g. via platform sale)
(define-public (mint-performance-tokens (recipient principal) (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (ft-mint? performance-token amount recipient)
  )
)

;; Transfer performance tokens between principals
(define-public (transfer-performance-tokens (amount uint) (recipient principal))
  (ft-transfer? performance-token amount tx-sender recipient)
)

;; ============================================================
;; PUBLIC: INFRINGEMENT CLAIMS
;; ============================================================

;; Submit an infringement claim (callable by contract owner acting as oracle)
;; Represents the AI Content Recognition Engine raising a claim
(define-public (raise-infringement-claim
    (work-id uint)
    (infringing-party principal)
    (claim-amount uint))
  (let (
    (claim-id (var-get next-claim-id))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? creative-works { work-id: work-id })) ERR-WORK-NOT-FOUND)
    (map-set infringement-claims
      { claim-id: claim-id }
      {
        work-id: work-id,
        infringing-party: infringing-party,
        detected-at: block-height,
        claim-amount: claim-amount,
        resolved: false
      }
    )
    (var-set next-claim-id (+ claim-id u1))
    (ok claim-id)
  )
)

;; Resolve an infringement claim (owner marks resolved after settlement)
(define-public (resolve-claim (claim-id uint))
  (let (
    (claim (unwrap! (map-get? infringement-claims { claim-id: claim-id }) ERR-WORK-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (map-set infringement-claims
      { claim-id: claim-id }
      (merge claim { resolved: true })
    )
    (ok true)
  )
)

;; ============================================================
;; PUBLIC: NFT TRANSFER WITH LICENSE VALIDATION
;; ============================================================

;; Transfer a Performance Rights NFT; validates license is still active
(define-public (transfer-nft (nft-id uint) (recipient principal))
  (let (
    (license (unwrap! (map-get? nft-licenses { nft-id: nft-id }) ERR-NFT-NOT-FOUND))
    (owner (unwrap! (nft-get-owner? performance-rights-nft nft-id) ERR-NFT-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender owner) ERR-NOT-AUTHORIZED)
    (asserts! (get is-valid license) ERR-LICENSE-EXPIRED)
    ;; Check expiry (0 = perpetual)
    (asserts!
      (or (is-eq (get expires-at license) u0) (>= (get expires-at license) block-height))
      ERR-LICENSE-EXPIRED
    )
    (nft-transfer? performance-rights-nft nft-id tx-sender recipient)
  )
)

;; Invalidate an NFT license (creator or owner action)
(define-public (invalidate-nft-license (nft-id uint))
  (let (
    (license (unwrap! (map-get? nft-licenses { nft-id: nft-id }) ERR-NFT-NOT-FOUND))
    (work (unwrap! (map-get? creative-works { work-id: (get work-id license) }) ERR-WORK-NOT-FOUND))
    (nft-owner (unwrap! (nft-get-owner? performance-rights-nft nft-id) ERR-NFT-NOT-FOUND))
  )
    (asserts!
      (or (is-eq tx-sender (get creator work)) (is-eq tx-sender nft-owner))
      ERR-NOT-AUTHORIZED
    )
    (map-set nft-licenses { nft-id: nft-id } (merge license { is-valid: false }))
    (ok true)
  )
)

;; ============================================================
;; READ-ONLY FUNCTIONS
;; ============================================================

(define-read-only (get-work (work-id uint))
  (map-get? creative-works { work-id: work-id })
)

(define-read-only (get-nft-license (nft-id uint))
  (map-get? nft-licenses { nft-id: nft-id })
)

(define-read-only (get-venue-license (venue principal) (work-id uint))
  (map-get? venue-licenses { venue: venue, work-id: work-id })
)

(define-read-only (get-claim (claim-id uint))
  (map-get? infringement-claims { claim-id: claim-id })
)

(define-read-only (get-collaborator-split (work-id uint) (collaborator principal))
  (map-get? collaborator-splits { work-id: work-id, collaborator: collaborator })
)

(define-read-only (get-platform-revenue)
  (var-get platform-revenue)
)

(define-read-only (get-performance-token-balance (account principal))
  (ft-get-balance performance-token account)
)

(define-read-only (get-nft-owner (nft-id uint))
  (nft-get-owner? performance-rights-nft nft-id)
)

;; Check whether a venue currently holds a valid license for a work
(define-read-only (is-venue-licensed (venue principal) (work-id uint))
  (match (map-get? venue-licenses { venue: venue, work-id: work-id })
    license (>= (get licensed-until license) block-height)
    false
  )
)

;; ============================================================
;; PRIVATE HELPER: store a collaborator split at a given index
;; Only writes if an entry exists at that index in both lists
;; ============================================================

(define-private (store-split-at
    (work-id uint)
    (collaborators (list 10 principal))
    (shares (list 10 uint))
    (idx uint))
  (match (element-at collaborators idx)
    collaborator
      (match (element-at shares idx)
        share
          (map-set collaborator-splits
            { work-id: work-id, collaborator: collaborator }
            { share: share }
          )
        false
      )
    false
  )
)
