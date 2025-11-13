;; Decentralized Carbon Offset Verification Contract
;; Ingests IoT and satellite data, calculates carbon sequestration,
;; mints verified offset tokens, and maintains retirement registry

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-data (err u104))
(define-constant err-insufficient-credits (err u105))
(define-constant err-already-retired (err u106))
(define-constant err-not-verified (err u107))

;; Data Variables
(define-data-var total-projects uint u0)
(define-data-var total-credits-minted uint u0)
(define-data-var total-credits-retired uint u0)
(define-data-var verification-threshold uint u3) ;; Min data points for verification

;; Data Maps
(define-map carbon-projects
  { project-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 100),
    project-type: (string-ascii 50),
    total-area: uint, ;; in hectares
    registered-at: uint,
    is-active: bool,
    total-credits-issued: uint,
    verification-count: uint
  }
)

(define-map verification-data
  { data-id: uint }
  {
    project-id: uint,
    data-source: (string-ascii 50), ;; "satellite" or "iot-sensor"
    carbon-amount: uint, ;; in kg CO2
    timestamp: uint,
    data-hash: (buff 32),
    verifier: principal,
    is-validated: bool
  }
)

(define-map carbon-credits
  { credit-id: uint }
  {
    project-id: uint,
    owner: principal,
    amount: uint, ;; in kg CO2
    minted-at: uint,
    vintage: uint, ;; year of sequestration
    is-retired: bool,
    metadata-uri: (string-ascii 256)
  }
)

(define-map retirement-registry
  { retirement-id: uint }
  {
    credit-id: uint,
    retired-by: principal,
    retired-at: uint,
    reason: (string-ascii 200)
  }
)

(define-map user-credit-balances
  { owner: principal, project-id: uint }
  { balance: uint }
)

(define-map authorized-verifiers
  { verifier: principal }
  { is-authorized: bool, verification-count: uint }
)

(define-map project-data-counts
  { project-id: uint }
  { satellite-count: uint, iot-count: uint }
)

;; Private Functions
(define-private (calculate-carbon-credits (data-points uint) (total-area uint))
  ;; Simplified calculation: data-points * total-area * 100 kg CO2
  (* (* data-points total-area) u100)
)

;; Read-only Functions
(define-read-only (get-project (project-id uint))
  (map-get? carbon-projects { project-id: project-id })
)

(define-read-only (get-verification-data (data-id uint))
  (map-get? verification-data { data-id: data-id })
)

(define-read-only (get-carbon-credit (credit-id uint))
  (map-get? carbon-credits { credit-id: credit-id })
)

(define-read-only (get-retirement-info (retirement-id uint))
  (map-get? retirement-registry { retirement-id: retirement-id })
)

(define-read-only (get-user-balance (owner principal) (project-id uint))
  (default-to { balance: u0 } 
    (map-get? user-credit-balances { owner: owner, project-id: project-id })
  )
)

(define-read-only (get-total-credits-minted)
  (ok (var-get total-credits-minted))
)

(define-read-only (get-total-credits-retired)
  (ok (var-get total-credits-retired))
)

(define-read-only (is-authorized-verifier (verifier principal))
  (default-to false 
    (get is-authorized (map-get? authorized-verifiers { verifier: verifier }))
  )
)

(define-read-only (get-project-data-count (project-id uint))
  (default-to { satellite-count: u0, iot-count: u0 }
    (map-get? project-data-counts { project-id: project-id })
  )
)

;; Public Functions - Project Management
(define-public (register-project
  (name (string-ascii 100))
  (location (string-ascii 100))
  (project-type (string-ascii 50))
  (total-area uint)
)
  (let
    (
      (project-id (+ (var-get total-projects) u1))
    )
    (asserts! (> total-area u0) err-invalid-data)
    (map-set carbon-projects
      { project-id: project-id }
      {
        owner: tx-sender,
        name: name,
        location: location,
        project-type: project-type,
        total-area: total-area,
        registered-at: stacks-block-height,
        is-active: true,
        total-credits-issued: u0,
        verification-count: u0
      }
    )
    (map-set project-data-counts
      { project-id: project-id }
      { satellite-count: u0, iot-count: u0 }
    )
    (var-set total-projects project-id)
    (ok project-id)
  )
)

(define-public (submit-verification-data
  (project-id uint)
  (data-source (string-ascii 50))
  (carbon-amount uint)
  (data-hash (buff 32))
)
  (let
    (
      (project (unwrap! (map-get? carbon-projects { project-id: project-id }) err-not-found))
      (data-id (+ (var-get total-credits-minted) u1))
      (data-counts (get-project-data-count project-id))
    )
    (asserts! (is-authorized-verifier tx-sender) err-unauthorized)
    (asserts! (get is-active project) err-invalid-data)
    (asserts! (> carbon-amount u0) err-invalid-data)
    
    ;; Record verification data
    (map-set verification-data
      { data-id: data-id }
      {
        project-id: project-id,
        data-source: data-source,
        carbon-amount: carbon-amount,
        timestamp: stacks-block-height,
        data-hash: data-hash,
        verifier: tx-sender,
        is-validated: true
      }
    )
    
    ;; Update data counts
    (if (is-eq data-source "satellite")
      (map-set project-data-counts
        { project-id: project-id }
        { satellite-count: (+ (get satellite-count data-counts) u1),
          iot-count: (get iot-count data-counts) }
      )
      (map-set project-data-counts
        { project-id: project-id }
        { satellite-count: (get satellite-count data-counts),
          iot-count: (+ (get iot-count data-counts) u1) }
      )
    )
    
    ;; Update project verification count
    (map-set carbon-projects
      { project-id: project-id }
      (merge project {
        verification-count: (+ (get verification-count project) u1)
      })
    )
    
    (ok data-id)
  )
)

(define-public (mint-carbon-credits
  (project-id uint)
  (vintage uint)
  (metadata-uri (string-ascii 256))
)
  (let
    (
      (project (unwrap! (map-get? carbon-projects { project-id: project-id }) err-not-found))
      (data-counts (get-project-data-count project-id))
      (total-data-points (+ (get satellite-count data-counts) (get iot-count data-counts)))
      (credit-amount (calculate-carbon-credits total-data-points (get total-area project)))
      (credit-id (+ (var-get total-credits-minted) u1))
      (project-owner (get owner project))
    )
    (asserts! (is-eq tx-sender project-owner) err-unauthorized)
    (asserts! (>= total-data-points (var-get verification-threshold)) err-not-verified)
    (asserts! (> credit-amount u0) err-invalid-data)
    
    ;; Mint carbon credit
    (map-set carbon-credits
      { credit-id: credit-id }
      {
        project-id: project-id,
        owner: tx-sender,
        amount: credit-amount,
        minted-at: stacks-block-height,
        vintage: vintage,
        is-retired: false,
        metadata-uri: metadata-uri
      }
    )
    
    ;; Update user balance
    (let
      (
        (current-balance (get balance (get-user-balance tx-sender project-id)))
      )
      (map-set user-credit-balances
        { owner: tx-sender, project-id: project-id }
        { balance: (+ current-balance credit-amount) }
      )
    )
    
    ;; Update project stats
    (map-set carbon-projects
      { project-id: project-id }
      (merge project {
        total-credits-issued: (+ (get total-credits-issued project) credit-amount)
      })
    )
    
    (var-set total-credits-minted credit-id)
    (ok credit-id)
  )
)

(define-public (transfer-credits
  (project-id uint)
  (amount uint)
  (recipient principal)
)
  (let
    (
      (sender-balance (get balance (get-user-balance tx-sender project-id)))
      (recipient-balance (get balance (get-user-balance recipient project-id)))
    )
    (asserts! (>= sender-balance amount) err-insufficient-credits)
    (asserts! (> amount u0) err-invalid-data)
    
    ;; Update sender balance
    (map-set user-credit-balances
      { owner: tx-sender, project-id: project-id }
      { balance: (- sender-balance amount) }
    )
    
    ;; Update recipient balance
    (map-set user-credit-balances
      { owner: recipient, project-id: project-id }
      { balance: (+ recipient-balance amount) }
    )
    
    (ok true)
  )
)

(define-public (retire-credits
  (credit-id uint)
  (reason (string-ascii 200))
)
  (let
    (
      (credit (unwrap! (map-get? carbon-credits { credit-id: credit-id }) err-not-found))
      (project-id (get project-id credit))
      (amount (get amount credit))
      (user-balance (get balance (get-user-balance tx-sender project-id)))
      (retirement-id (+ (var-get total-credits-retired) u1))
    )
    (asserts! (not (get is-retired credit)) err-already-retired)
    (asserts! (is-eq tx-sender (get owner credit)) err-unauthorized)
    (asserts! (>= user-balance amount) err-insufficient-credits)
    
    ;; Mark credit as retired
    (map-set carbon-credits
      { credit-id: credit-id }
      (merge credit { is-retired: true })
    )
    
    ;; Record retirement
    (map-set retirement-registry
      { retirement-id: retirement-id }
      {
        credit-id: credit-id,
        retired-by: tx-sender,
        retired-at: stacks-block-height,
        reason: reason
      }
    )
    
    ;; Update user balance
    (map-set user-credit-balances
      { owner: tx-sender, project-id: project-id }
      { balance: (- user-balance amount) }
    )
    
    (var-set total-credits-retired (+ (var-get total-credits-retired) amount))
    (ok retirement-id)
  )
)

;; Admin Functions
(define-public (authorize-verifier (verifier principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set authorized-verifiers
      { verifier: verifier }
      { is-authorized: true, verification-count: u0 }
    )
    (ok true)
  )
)

(define-public (revoke-verifier (verifier principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set authorized-verifiers
      { verifier: verifier }
      { is-authorized: false, verification-count: u0 }
    )
    (ok true)
  )
)

(define-public (update-verification-threshold (new-threshold uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> new-threshold u0) err-invalid-data)
    (var-set verification-threshold new-threshold)
    (ok true)
  )
)

(define-public (deactivate-project (project-id uint))
  (let
    (
      (project (unwrap! (map-get? carbon-projects { project-id: project-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner project)) err-unauthorized)
    (map-set carbon-projects
      { project-id: project-id }
      (merge project { is-active: false })
    )
    (ok true)
  )
)

;; title: carbon-verifier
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

