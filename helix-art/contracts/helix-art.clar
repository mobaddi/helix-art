;; Helix Art - Digital Art Provenance and Royalty Platform
;; A blockchain-based platform for tracking art provenance and managing royalties

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-percentage (err u104))
(define-constant err-insufficient-funds (err u105))

;; Data Variables
(define-data-var platform-fee-percentage uint u250) ;; 2.5% (basis points)
(define-data-var next-artwork-id uint u1)

;; Data Maps
;; Artwork Registry - stores core artwork information
(define-map artworks
  { artwork-id: uint }
  {
    creator: principal,
    title: (string-ascii 256),
    metadata-uri: (string-ascii 512),
    creation-timestamp: uint,
    creation-metadata-hash: (buff 32),
    is-active: bool
  }
)

;; Provenance Chain - tracks ownership history
(define-map provenance-chain
  { artwork-id: uint, sequence: uint }
  {
    previous-owner: principal,
    current-owner: principal,
    transfer-timestamp: uint,
    transaction-hash: (buff 32)
  }
)

;; Royalty Configuration - defines royalty splits
(define-map royalty-config
  { artwork-id: uint }
  {
    creator-percentage: uint,
    total-royalty-percentage: uint,
    royalty-vault-balance: uint
  }
)

;; Licensing Terms - manages artwork licensing
(define-map licensing-terms
  { artwork-id: uint }
  {
    license-type: (string-ascii 64),
    commercial-use: bool,
    derivative-works: bool,
    time-locked-until: (optional uint)
  }
)

;; Creative Lineage - tracks derivative works
(define-map creative-lineage
  { artwork-id: uint }
  {
    parent-artwork-id: (optional uint),
    derivative-count: uint
  }
)

;; Ownership tracking
(define-map artwork-ownership
  { artwork-id: uint }
  { owner: principal }
)

;; Provenance sequence counter
(define-map provenance-sequence
  { artwork-id: uint }
  { sequence: uint }
)

;; Read-only functions

(define-read-only (get-artwork (artwork-id uint))
  (map-get? artworks { artwork-id: artwork-id })
)

(define-read-only (get-artwork-owner (artwork-id uint))
  (match (map-get? artwork-ownership { artwork-id: artwork-id })
    ownership (some (get owner ownership))
    none
  )
)

(define-read-only (get-provenance-entry (artwork-id uint) (sequence uint))
  (map-get? provenance-chain { artwork-id: artwork-id, sequence: sequence })
)

(define-read-only (get-royalty-config (artwork-id uint))
  (map-get? royalty-config { artwork-id: artwork-id })
)

(define-read-only (get-licensing-terms (artwork-id uint))
  (map-get? licensing-terms { artwork-id: artwork-id })
)

(define-read-only (get-creative-lineage (artwork-id uint))
  (map-get? creative-lineage { artwork-id: artwork-id })
)

(define-read-only (get-platform-fee)
  (var-get platform-fee-percentage)
)

;; Public functions

;; Register new artwork
(define-public (register-artwork 
    (title (string-ascii 256))
    (metadata-uri (string-ascii 512))
    (creation-metadata-hash (buff 32))
    (royalty-percentage uint)
    (parent-artwork-id (optional uint)))
  (let
    (
      (artwork-id (var-get next-artwork-id))
      (creator tx-sender)
    )
    ;; Validate royalty percentage (max 50%)
    (asserts! (<= royalty-percentage u5000) err-invalid-percentage)
    
    ;; Register artwork
    (map-set artworks
      { artwork-id: artwork-id }
      {
        creator: creator,
        title: title,
        metadata-uri: metadata-uri,
        creation-timestamp: block-height,
        creation-metadata-hash: creation-metadata-hash,
        is-active: true
      }
    )
    
    ;; Set initial ownership
    (map-set artwork-ownership
      { artwork-id: artwork-id }
      { owner: creator }
    )
    
    ;; Initialize provenance chain
    (map-set provenance-chain
      { artwork-id: artwork-id, sequence: u0 }
      {
        previous-owner: creator,
        current-owner: creator,
        transfer-timestamp: block-height,
        transaction-hash: 0x00
      }
    )
    
    ;; Set provenance sequence
    (map-set provenance-sequence
      { artwork-id: artwork-id }
      { sequence: u0 }
    )
    
    ;; Configure royalties
    (map-set royalty-config
      { artwork-id: artwork-id }
      {
        creator-percentage: royalty-percentage,
        total-royalty-percentage: royalty-percentage,
        royalty-vault-balance: u0
      }
    )
    
    ;; Set default licensing
    (map-set licensing-terms
      { artwork-id: artwork-id }
      {
        license-type: "standard",
        commercial-use: false,
        derivative-works: false,
        time-locked-until: none
      }
    )
    
    ;; Setup creative lineage
    (map-set creative-lineage
      { artwork-id: artwork-id }
      {
        parent-artwork-id: parent-artwork-id,
        derivative-count: u0
      }
    )
    
    ;; Update parent's derivative count if applicable
    (match parent-artwork-id
      parent-id
        (match (map-get? creative-lineage { artwork-id: parent-id })
          parent-lineage
            (map-set creative-lineage
              { artwork-id: parent-id }
              (merge parent-lineage { derivative-count: (+ (get derivative-count parent-lineage) u1) })
            )
          false
        )
      true
    )
    
    ;; Increment artwork ID counter
    (var-set next-artwork-id (+ artwork-id u1))
    
    (ok artwork-id)
  )
)

;; Transfer artwork ownership
(define-public (transfer-artwork (artwork-id uint) (new-owner principal))
  (let
    (
      (artwork (unwrap! (map-get? artworks { artwork-id: artwork-id }) err-not-found))
      (current-owner-data (unwrap! (map-get? artwork-ownership { artwork-id: artwork-id }) err-not-found))
      (current-owner (get owner current-owner-data))
      (seq-data (unwrap! (map-get? provenance-sequence { artwork-id: artwork-id }) err-not-found))
      (next-seq (+ (get sequence seq-data) u1))
    )
    ;; Verify caller is current owner
    (asserts! (is-eq tx-sender current-owner) err-unauthorized)
    
    ;; Update ownership
    (map-set artwork-ownership
      { artwork-id: artwork-id }
      { owner: new-owner }
    )
    
    ;; Add provenance entry
    (map-set provenance-chain
      { artwork-id: artwork-id, sequence: next-seq }
      {
        previous-owner: current-owner,
        current-owner: new-owner,
        transfer-timestamp: block-height,
        transaction-hash: 0x00
      }
    )
    
    ;; Update sequence counter
    (map-set provenance-sequence
      { artwork-id: artwork-id }
      { sequence: next-seq }
    )
    
    (ok true)
  )
)

;; Update licensing terms
(define-public (update-licensing
    (artwork-id uint)
    (license-type (string-ascii 64))
    (commercial-use bool)
    (derivative-works bool)
    (time-locked-until (optional uint)))
  (let
    (
      (artwork (unwrap! (map-get? artworks { artwork-id: artwork-id }) err-not-found))
      (owner-data (unwrap! (map-get? artwork-ownership { artwork-id: artwork-id }) err-not-found))
    )
    ;; Verify caller is owner or creator
    (asserts! (or (is-eq tx-sender (get owner owner-data)) 
                   (is-eq tx-sender (get creator artwork))) 
              err-unauthorized)
    
    ;; Update licensing terms
    (map-set licensing-terms
      { artwork-id: artwork-id }
      {
        license-type: license-type,
        commercial-use: commercial-use,
        derivative-works: derivative-works,
        time-locked-until: time-locked-until
      }
    )
    
    (ok true)
  )
)

;; Deposit to royalty vault
(define-public (deposit-royalty (artwork-id uint) (amount uint))
  (let
    (
      (artwork (unwrap! (map-get? artworks { artwork-id: artwork-id }) err-not-found))
      (royalty-data (unwrap! (map-get? royalty-config { artwork-id: artwork-id }) err-not-found))
    )
    ;; Transfer STX to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update royalty vault balance
    (map-set royalty-config
      { artwork-id: artwork-id }
      (merge royalty-data 
        { royalty-vault-balance: (+ (get royalty-vault-balance royalty-data) amount) }
      )
    )
    
    (ok true)
  )
)

;; Withdraw royalties (creator only)
(define-public (withdraw-royalty (artwork-id uint) (amount uint))
  (let
    (
      (artwork (unwrap! (map-get? artworks { artwork-id: artwork-id }) err-not-found))
      (royalty-data (unwrap! (map-get? royalty-config { artwork-id: artwork-id }) err-not-found))
      (vault-balance (get royalty-vault-balance royalty-data))
    )
    ;; Verify caller is creator
    (asserts! (is-eq tx-sender (get creator artwork)) err-unauthorized)
    
    ;; Verify sufficient funds
    (asserts! (<= amount vault-balance) err-insufficient-funds)
    
    ;; Transfer STX from contract to creator
    (try! (as-contract (stx-transfer? amount tx-sender (get creator artwork))))
    
    ;; Update vault balance
    (map-set royalty-config
      { artwork-id: artwork-id }
      (merge royalty-data 
        { royalty-vault-balance: (- vault-balance amount) }
      )
    )
    
    (ok true)
  )
)

;; Admin: Update platform fee
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u1000) err-invalid-percentage) ;; Max 10%
    (var-set platform-fee-percentage new-fee)
    (ok true)
  )
)