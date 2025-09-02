;; Property Insurance Claims Smart Contract
;; Handles damage assessment, photo documentation, repair estimates, contractor coordination, and claim settlement

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-insufficient-funds (err u105))

;; Claim status constants
(define-constant status-submitted u1)
(define-constant status-under-review u2)
(define-constant status-approved u3)
(define-constant status-rejected u4)
(define-constant status-settled u5)

;; Data Variables
(define-data-var next-claim-id uint u1)
(define-data-var contract-balance uint u0)

;; Data Maps
(define-map claims
  uint
  {
    policy-holder: principal,
    property-address: (string-ascii 200),
    damage-description: (string-ascii 500),
    photo-hash: (string-ascii 64),
    claim-amount: uint,
    repair-estimate: uint,
    contractor: (optional principal),
    status: uint,
    submission-block: uint,
    assessor: (optional principal)
  }
)

(define-map repair-estimates
  uint
  {
    claim-id: uint,
    contractor: principal,
    estimate-amount: uint,
    description: (string-ascii 300),
    estimated-duration: uint,
    submission-block: uint
  }
)

(define-map authorized-assessors principal bool)
(define-map authorized-contractors principal bool)

;; Public Functions

;; Submit a new insurance claim
(define-public (submit-claim 
    (property-address (string-ascii 200))
    (damage-description (string-ascii 500))
    (photo-hash (string-ascii 64))
    (claim-amount uint))
  (let
    (
      (claim-id (var-get next-claim-id))
    )
    (map-set claims claim-id
      {
        policy-holder: tx-sender,
        property-address: property-address,
        damage-description: damage-description,
        photo-hash: photo-hash,
        claim-amount: claim-amount,
        repair-estimate: u0,
        contractor: none,
        status: status-submitted,
        submission-block: stacks-block-height,
        assessor: none
      }
    )
    (var-set next-claim-id (+ claim-id u1))
    (print {event: "claim-submitted", claim-id: claim-id, policy-holder: tx-sender})
    (ok claim-id)
  )
)

;; Assign an assessor to evaluate a claim (owner only)
(define-public (assign-assessor (claim-id uint) (assessor principal))
  (let
    (
      (claim (unwrap! (map-get? claims claim-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status claim) status-submitted) err-invalid-status)
    (map-set claims claim-id (merge claim {assessor: (some assessor), status: status-under-review}))
    (print {event: "assessor-assigned", claim-id: claim-id, assessor: assessor})
    (ok true)
  )
)

;; Submit repair estimate (authorized contractors only)
(define-public (submit-repair-estimate
    (claim-id uint)
    (estimate-amount uint)
    (description (string-ascii 300))
    (estimated-duration uint))
  (let
    (
      (claim (unwrap! (map-get? claims claim-id) err-not-found))
      (estimate-id (var-get next-claim-id))
    )
    (asserts! (default-to false (map-get? authorized-contractors tx-sender)) err-unauthorized)
    (asserts! (is-eq (get status claim) status-under-review) err-invalid-status)
    (map-set repair-estimates estimate-id
      {
        claim-id: claim-id,
        contractor: tx-sender,
        estimate-amount: estimate-amount,
        description: description,
        estimated-duration: estimated-duration,
        submission-block: stacks-block-height
      }
    )
    (print {event: "repair-estimate-submitted", claim-id: claim-id, contractor: tx-sender, amount: estimate-amount})
    (ok estimate-id)
  )
)

;; Approve claim and select contractor (assessor only)
(define-public (approve-claim-with-contractor (claim-id uint) (contractor principal) (approved-amount uint))
  (let
    (
      (claim (unwrap! (map-get? claims claim-id) err-not-found))
    )
    (asserts! (is-eq (some tx-sender) (get assessor claim)) err-unauthorized)
    (asserts! (is-eq (get status claim) status-under-review) err-invalid-status)
    (asserts! (default-to false (map-get? authorized-contractors contractor)) err-unauthorized)
    (map-set claims claim-id (merge claim {
      contractor: (some contractor),
      repair-estimate: approved-amount,
      status: status-approved
    }))
    (print {event: "claim-approved", claim-id: claim-id, contractor: contractor, amount: approved-amount})
    (ok true)
  )
)

;; Reject a claim (assessor only)
(define-public (reject-claim (claim-id uint))
  (let
    (
      (claim (unwrap! (map-get? claims claim-id) err-not-found))
    )
    (asserts! (is-eq (some tx-sender) (get assessor claim)) err-unauthorized)
    (asserts! (is-eq (get status claim) status-under-review) err-invalid-status)
    (map-set claims claim-id (merge claim {status: status-rejected}))
    (print {event: "claim-rejected", claim-id: claim-id})
    (ok true)
  )
)

;; Settle approved claim (owner only)
(define-public (settle-claim (claim-id uint))
  (let
    (
      (claim (unwrap! (map-get? claims claim-id) err-not-found))
      (payment-amount (get repair-estimate claim))
      (contractor (unwrap! (get contractor claim) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status claim) status-approved) err-invalid-status)
    (asserts! (>= (var-get contract-balance) payment-amount) err-insufficient-funds)
    
    ;; Update claim status
    (map-set claims claim-id (merge claim {status: status-settled}))
    
    ;; Transfer funds to contractor
    (var-set contract-balance (- (var-get contract-balance) payment-amount))
    (try! (stx-transfer? payment-amount tx-sender contractor))
    
    (print {event: "claim-settled", claim-id: claim-id, contractor: contractor, amount: payment-amount})
    (ok true)
  )
)

;; Add authorized assessor (owner only)
(define-public (add-authorized-assessor (assessor principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set authorized-assessors assessor true)
    (print {event: "assessor-authorized", assessor: assessor})
    (ok true)
  )
)

;; Add authorized contractor (owner only)
(define-public (add-authorized-contractor (contractor principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set authorized-contractors contractor true)
    (print {event: "contractor-authorized", contractor: contractor})
    (ok true)
  )
)

;; Fund the contract (owner only)
(define-public (fund-contract (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set contract-balance (+ (var-get contract-balance) amount))
    (print {event: "contract-funded", amount: amount})
    (ok true)
  )
)

;; Read-only Functions

;; Get claim details
(define-read-only (get-claim (claim-id uint))
  (map-get? claims claim-id)
)

;; Get repair estimate details
(define-read-only (get-repair-estimate (estimate-id uint))
  (map-get? repair-estimates estimate-id)
)

;; Check if principal is authorized assessor
(define-read-only (is-authorized-assessor (assessor principal))
  (default-to false (map-get? authorized-assessors assessor))
)

;; Check if principal is authorized contractor
(define-read-only (is-authorized-contractor (contractor principal))
  (default-to false (map-get? authorized-contractors contractor))
)

;; Get contract balance
(define-read-only (get-contract-balance)
  (var-get contract-balance)
)

;; Get next claim ID
(define-read-only (get-next-claim-id)
  (var-get next-claim-id)
)

;; Get contract owner
(define-read-only (get-contract-owner)
  contract-owner
)
