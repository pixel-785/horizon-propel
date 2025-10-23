;; Horizon Propel - Decentralized Performance Rights Management
;; A smart contract for dynamic licensing and real-time royalty distribution

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-percentage (err u104))
(define-constant err-insufficient-funds (err u105))

;; Data Variables
(define-data-var last-work-id uint u0)
(define-data-var platform-fee-percentage uint u5) ;; 5% platform fee

;; Data Maps

;; Work Registry - NFT-based IP registration
(define-map works
  { work-id: uint }
  {
    creator: principal,
    title: (string-ascii 100),
    fingerprint-hash: (buff 32),
    base-royalty-rate: uint, ;; basis points (1-10000)
    created-at: uint,
    is-active: bool
  }
)

;; Performance Tracking
(define-map performance-metrics
  { work-id: uint }
  {
    total-plays: uint,
    total-revenue: uint,
    last-updated: uint,
    dynamic-multiplier: uint ;; basis points multiplier
  }
)

;; Collaborative Creation Tokens - Split contracts
(define-map collaborators
  { work-id: uint, collaborator: principal }
  {
    ownership-percentage: uint, ;; basis points (1-10000)
    earnings: uint
  }
)

;; Usage Tracking
(define-map usage-records
  { work-id: uint, venue: principal, timestamp: uint }
  {
    usage-count: uint,
    amount-paid: uint
  }
)

;; Licensing Agreements
(define-map licenses
  { work-id: uint, licensee: principal }
  {
    license-type: (string-ascii 50),
    rate: uint,
    is-active: bool,
    expiry: uint
  }
)

;; Read-only functions

(define-read-only (get-work (work-id uint))
  (map-get? works { work-id: work-id })
)

(define-read-only (get-performance-metrics (work-id uint))
  (map-get? performance-metrics { work-id: work-id })
)

(define-read-only (get-collaborator-share (work-id uint) (collaborator principal))
  (map-get? collaborators { work-id: work-id, collaborator: collaborator })
)

(define-read-only (get-license (work-id uint) (licensee principal))
  (map-get? licenses { work-id: work-id, licensee: licensee })
)

(define-read-only (calculate-dynamic-royalty (work-id uint) (base-amount uint))
  (let
    (
      (work-data (unwrap! (get-work work-id) (err u0)))
      (metrics (default-to 
        { total-plays: u0, total-revenue: u0, last-updated: u0, dynamic-multiplier: u10000 }
        (get-performance-metrics work-id)))
      (base-rate (get base-royalty-rate work-data))
      (multiplier (get dynamic-multiplier metrics))
    )
    (ok (/ (* (* base-amount base-rate) multiplier) u100000000))
  )
)

;; Public functions

;; Register a new creative work
(define-public (register-work 
  (title (string-ascii 100))
  (fingerprint-hash (buff 32))
  (base-royalty-rate uint))
  (let
    (
      (new-work-id (+ (var-get last-work-id) u1))
    )
    (asserts! (<= base-royalty-rate u10000) err-invalid-percentage)
    (asserts! (> base-royalty-rate u0) err-invalid-percentage)
    
    (map-set works
      { work-id: new-work-id }
      {
        creator: tx-sender,
        title: title,
        fingerprint-hash: fingerprint-hash,
        base-royalty-rate: base-royalty-rate,
        created-at: block-height,
        is-active: true
      }
    )
    
    (map-set performance-metrics
      { work-id: new-work-id }
      {
        total-plays: u0,
        total-revenue: u0,
        last-updated: block-height,
        dynamic-multiplier: u10000 ;; 1.0x multiplier initially
      }
    )
    
    ;; Creator gets 100% initially
    (map-set collaborators
      { work-id: new-work-id, collaborator: tx-sender }
      {
        ownership-percentage: u10000,
        earnings: u0
      }
    )
    
    (var-set last-work-id new-work-id)
    (ok new-work-id)
  )
)

;; Add collaborator with ownership percentage
(define-public (add-collaborator 
  (work-id uint)
  (collaborator principal)
  (ownership-percentage uint))
  (let
    (
      (work-data (unwrap! (get-work work-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get creator work-data)) err-unauthorized)
    (asserts! (<= ownership-percentage u10000) err-invalid-percentage)
    (asserts! (> ownership-percentage u0) err-invalid-percentage)
    
    (asserts! (is-none (get-collaborator-share work-id collaborator)) err-already-exists)
    
    (map-set collaborators
      { work-id: work-id, collaborator: collaborator }
      {
        ownership-percentage: ownership-percentage,
        earnings: u0
      }
    )
    (ok true)
  )
)

;; Track usage and process payment
(define-public (record-usage-and-pay (work-id uint) (amount uint))
  (let
    (
      (work-data (unwrap! (get-work work-id) err-not-found))
      (metrics (unwrap! (get-performance-metrics work-id) err-not-found))
      (platform-fee (/ (* amount (var-get platform-fee-percentage)) u100))
      (net-amount (- amount platform-fee))
    )
    (asserts! (get is-active work-data) err-unauthorized)
    
    ;; Update performance metrics
    (map-set performance-metrics
      { work-id: work-id }
      {
        total-plays: (+ (get total-plays metrics) u1),
        total-revenue: (+ (get total-revenue metrics) net-amount),
        last-updated: block-height,
        dynamic-multiplier: (get dynamic-multiplier metrics)
      }
    )
    
    ;; Record usage
    (map-set usage-records
      { work-id: work-id, venue: tx-sender, timestamp: block-height }
      {
        usage-count: u1,
        amount-paid: amount
      }
    )
    
    ;; Distribute to collaborators
    (try! (distribute-royalties work-id net-amount))
    
    (ok true)
  )
)

;; Distribute royalties to all collaborators
(define-private (distribute-royalties (work-id uint) (amount uint))
  (let
    (
      (work-data (unwrap! (get-work work-id) err-not-found))
      (creator (get creator work-data))
      (creator-share-data (unwrap! (get-collaborator-share work-id creator) err-not-found))
      (creator-percentage (get ownership-percentage creator-share-data))
      (creator-amount (/ (* amount creator-percentage) u10000))
    )
    ;; Update creator earnings
    (map-set collaborators
      { work-id: work-id, collaborator: creator }
      {
        ownership-percentage: creator-percentage,
        earnings: (+ (get earnings creator-share-data) creator-amount)
      }
    )
    (ok true)
  )
)

;; Withdraw earnings for a collaborator
(define-public (withdraw-earnings (work-id uint))
  (let
    (
      (collaborator-data (unwrap! (get-collaborator-share work-id tx-sender) err-not-found))
      (earnings (get earnings collaborator-data))
    )
    (asserts! (> earnings u0) err-insufficient-funds)
    
    ;; Reset earnings to 0
    (map-set collaborators
      { work-id: work-id, collaborator: tx-sender }
      {
        ownership-percentage: (get ownership-percentage collaborator-data),
        earnings: u0
      }
    )
    
    (ok earnings)
  )
)

;; Update dynamic multiplier based on performance
(define-public (update-dynamic-multiplier (work-id uint) (new-multiplier uint))
  (let
    (
      (work-data (unwrap! (get-work work-id) err-not-found))
      (metrics (unwrap! (get-performance-metrics work-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get creator work-data)) err-unauthorized)
    (asserts! (<= new-multiplier u50000) err-invalid-percentage) ;; Max 5x multiplier
    
    (map-set performance-metrics
      { work-id: work-id }
      (merge metrics { dynamic-multiplier: new-multiplier })
    )
    (ok true)
  )
)

;; Create a license agreement
(define-public (create-license
  (work-id uint)
  (licensee principal)
  (license-type (string-ascii 50))
  (rate uint)
  (duration uint))
  (let
    (
      (work-data (unwrap! (get-work work-id) err-not-found))
      (expiry (+ block-height duration))
    )
    (asserts! (is-eq tx-sender (get creator work-data)) err-unauthorized)
    
    (map-set licenses
      { work-id: work-id, licensee: licensee }
      {
        license-type: license-type,
        rate: rate,
        is-active: true,
        expiry: expiry
      }
    )
    (ok true)
  )
)

;; Deactivate a work
(define-public (deactivate-work (work-id uint))
  (let
    (
      (work-data (unwrap! (get-work work-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get creator work-data)) err-unauthorized)
    
    (map-set works
      { work-id: work-id }
      (merge work-data { is-active: false })
    )
    (ok true)
  )
)

;; Update platform fee (owner only)
(define-public (update-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u20) err-invalid-percentage) ;; Max 20% fee
    (var-set platform-fee-percentage new-fee)
    (ok true)
  )
)
