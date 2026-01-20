;; Weave Spectra - Decentralized Identity & Reputation System
;; A spectrum-based attestation model for professional credentials

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-insufficient-stake (err u105))

;; Minimum stake required to become a validator (in microSTX)
(define-constant min-validator-stake u1000000)

;; Data Variables
(define-data-var next-credential-id uint u0)
(define-data-var next-attestation-id uint u0)

;; Data Maps

;; Validator Registry - tracks who can issue attestations
(define-map validators
  principal
  {
    stake: uint,
    reputation-score: uint,
    total-attestations: uint,
    disputed-attestations: uint,
    active: bool
  }
)

;; Credentials - main credential records
(define-map credentials
  uint ;; credential-id
  {
    owner: principal,
    credential-type: (string-ascii 64),
    spectrum-score: uint, ;; 0-1000 representing confidence level
    created-at: uint,
    updated-at: uint,
    total-attestations: uint
  }
)

;; Attestations - individual validator attestations
(define-map attestations
  uint ;; attestation-id
  {
    credential-id: uint,
    validator: principal,
    weight: uint, ;; 0-100 representing validator's confidence
    stake-amount: uint,
    timestamp: uint,
    disputed: bool
  }
)

;; User Credentials Index - allows lookup of all credentials for a user
(define-map user-credentials
  { user: principal, index: uint }
  uint ;; credential-id
)

(define-map user-credential-count
  principal
  uint
)

;; Read-only functions

(define-read-only (get-validator (validator principal))
  (map-get? validators validator)
)

(define-read-only (get-credential (credential-id uint))
  (map-get? credentials credential-id)
)

(define-read-only (get-attestation (attestation-id uint))
  (map-get? attestations attestation-id)
)

(define-read-only (get-user-credential-count (user principal))
  (default-to u0 (map-get? user-credential-count user))
)

(define-read-only (get-user-credential-by-index (user principal) (index uint))
  (map-get? user-credentials { user: user, index: index })
)

;; Public functions

;; Register as a validator by staking tokens
(define-public (register-validator (stake-amount uint))
  (let
    (
      (existing-validator (map-get? validators tx-sender))
    )
    (asserts! (is-none existing-validator) err-already-exists)
    (asserts! (>= stake-amount min-validator-stake) err-insufficient-stake)
    
    ;; In production, would transfer STX to contract here
    ;; (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    
    (ok (map-set validators tx-sender {
      stake: stake-amount,
      reputation-score: u100, ;; Start with base score of 100
      total-attestations: u0,
      disputed-attestations: u0,
      active: true
    }))
  )
)

;; Create a new credential
(define-public (create-credential (credential-type (string-ascii 64)))
  (let
    (
      (credential-id (var-get next-credential-id))
      (user-count (get-user-credential-count tx-sender))
    )
    (map-set credentials credential-id {
      owner: tx-sender,
      credential-type: credential-type,
      spectrum-score: u0,
      created-at: block-height,
      updated-at: block-height,
      total-attestations: u0
    })
    
    (map-set user-credentials 
      { user: tx-sender, index: user-count }
      credential-id
    )
    
    (map-set user-credential-count tx-sender (+ user-count u1))
    (var-set next-credential-id (+ credential-id u1))
    
    (ok credential-id)
  )
)

;; Add an attestation to a credential
(define-public (add-attestation 
    (credential-id uint) 
    (weight uint) 
    (stake-amount uint))
  (let
    (
      (credential (unwrap! (map-get? credentials credential-id) err-not-found))
      (validator-data (unwrap! (map-get? validators tx-sender) err-unauthorized))
      (attestation-id (var-get next-attestation-id))
    )
    ;; Verify validator is active
    (asserts! (get active validator-data) err-unauthorized)
    
    ;; Verify weight is valid (0-100)
    (asserts! (<= weight u100) err-invalid-amount)
    
    ;; Verify stake amount doesn't exceed validator's stake
    (asserts! (<= stake-amount (get stake validator-data)) err-insufficient-stake)
    
    ;; Create attestation
    (map-set attestations attestation-id {
      credential-id: credential-id,
      validator: tx-sender,
      weight: weight,
      stake-amount: stake-amount,
      timestamp: block-height,
      disputed: false
    })
    
    ;; Update credential spectrum score
    (let
      (
        (current-score (get spectrum-score credential))
        (current-attestations (get total-attestations credential))
        (new-attestations (+ current-attestations u1))
        ;; Simple weighted average calculation
        (new-score (/ (+ (* current-score current-attestations) (* weight u10)) new-attestations))
      )
      (map-set credentials credential-id (merge credential {
        spectrum-score: new-score,
        updated-at: block-height,
        total-attestations: new-attestations
      }))
    )
    
    ;; Update validator stats
    (map-set validators tx-sender (merge validator-data {
      total-attestations: (+ (get total-attestations validator-data) u1)
    }))
    
    (var-set next-attestation-id (+ attestation-id u1))
    (ok attestation-id)
  )
)

;; Dispute an attestation
(define-public (dispute-attestation (attestation-id uint))
  (let
    (
      (attestation (unwrap! (map-get? attestations attestation-id) err-not-found))
      (credential (unwrap! (map-get? credentials (get credential-id attestation)) err-not-found))
      (validator-principal (get validator attestation))
      (validator-data (unwrap! (map-get? validators validator-principal) err-not-found))
    )
    ;; Only credential owner can dispute
    (asserts! (is-eq tx-sender (get owner credential)) err-unauthorized)
    
    ;; Mark attestation as disputed
    (map-set attestations attestation-id (merge attestation {
      disputed: true
    }))
    
    ;; Penalize validator reputation
    (map-set validators validator-principal (merge validator-data {
      disputed-attestations: (+ (get disputed-attestations validator-data) u1),
      reputation-score: (if (> (get reputation-score validator-data) u10)
        (- (get reputation-score validator-data) u10)
        u0
      )
    }))
    
    (ok true)
  )
)

;; Deactivate validator (only owner can call)
(define-public (deactivate-validator (validator principal))
  (let
    (
      (validator-data (unwrap! (map-get? validators validator) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (ok (map-set validators validator (merge validator-data {
      active: false
    })))
  )
)