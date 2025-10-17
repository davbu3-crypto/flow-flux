;; FlowFlux - Decentralized Social Impact Platform
;; A continuous funding platform for social initiatives with outcome-based streams

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-already-exists (err u105))
(define-constant err-inactive (err u106))

;; Data Variables
(define-data-var platform-fee-percent uint u2) ;; 2% platform fee
(define-data-var min-stake-amount uint u1000000) ;; 1 STX minimum
(define-data-var total-projects uint u0)

;; Data Maps

;; Projects registry
(define-map projects
  { project-id: uint }
  {
    creator: principal,
    name: (string-ascii 50),
    description: (string-ascii 500),
    funding-goal: uint,
    total-raised: uint,
    reputation-score: uint,
    is-active: bool,
    created-at: uint
  }
)

;; Impact Flow Tokens (IFT) - stakeholder ownership
(define-map project-tokens
  { project-id: uint, holder: principal }
  { balance: uint }
)

;; Funding streams - continuous contributions
(define-map funding-streams
  { stream-id: uint }
  {
    funder: principal,
    project-id: uint,
    amount-per-block: uint,
    start-block: uint,
    end-block: uint,
    total-streamed: uint,
    is-active: bool
  }
)

(define-data-var stream-counter uint u0)

;; Impact metrics from oracles
(define-map impact-metrics
  { project-id: uint, metric-id: uint }
  {
    value: uint,
    verified: bool,
    timestamp: uint,
    reporter: principal
  }
)

;; Reputation tracking for accurate predictions
(define-map user-reputation
  { user: principal }
  { score: uint, successful-predictions: uint, total-predictions: uint }
)

;; Milestone tracking for graduated releases
(define-map project-milestones
  { project-id: uint, milestone-id: uint }
  {
    description: (string-ascii 200),
    required-impact: uint,
    release-amount: uint,
    completed: bool,
    verified: bool
  }
)

;; Read-only functions

(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-token-balance (project-id uint) (holder principal))
  (default-to { balance: u0 }
    (map-get? project-tokens { project-id: project-id, holder: holder }))
)

(define-read-only (get-funding-stream (stream-id uint))
  (map-get? funding-streams { stream-id: stream-id })
)

(define-read-only (get-impact-metric (project-id uint) (metric-id uint))
  (map-get? impact-metrics { project-id: project-id, metric-id: metric-id })
)

(define-read-only (get-user-reputation (user principal))
  (default-to { score: u0, successful-predictions: u0, total-predictions: u0 }
    (map-get? user-reputation { user: user }))
)

(define-read-only (get-milestone (project-id uint) (milestone-id uint))
  (map-get? project-milestones { project-id: project-id, milestone-id: milestone-id })
)

(define-read-only (get-platform-fee)
  (var-get platform-fee-percent)
)

;; Public functions

;; Create a new social impact project
(define-public (create-project (name (string-ascii 50)) (description (string-ascii 500)) (funding-goal uint))
  (let
    (
      (project-id (+ (var-get total-projects) u1))
    )
    (asserts! (> funding-goal u0) err-invalid-amount)
    (map-set projects
      { project-id: project-id }
      {
        creator: tx-sender,
        name: name,
        description: description,
        funding-goal: funding-goal,
        total-raised: u0,
        reputation-score: u100,
        is-active: true,
        created-at: block-height
      }
    )
    (var-set total-projects project-id)
    (ok project-id)
  )
)

;; Create a continuous funding stream
(define-public (create-funding-stream (project-id uint) (amount-per-block uint) (duration-blocks uint))
  (let
    (
      (stream-id (+ (var-get stream-counter) u1))
      (project (unwrap! (get-project project-id) err-not-found))
      (total-amount (* amount-per-block duration-blocks))
    )
    (asserts! (get is-active project) err-inactive)
    (asserts! (> amount-per-block u0) err-invalid-amount)
    (asserts! (>= (stx-get-balance tx-sender) total-amount) err-insufficient-funds)
    
    ;; Transfer total amount to contract
    (try! (stx-transfer? total-amount tx-sender (as-contract tx-sender)))
    
    (map-set funding-streams
      { stream-id: stream-id }
      {
        funder: tx-sender,
        project-id: project-id,
        amount-per-block: amount-per-block,
        start-block: block-height,
        end-block: (+ block-height duration-blocks),
        total-streamed: u0,
        is-active: true
      }
    )
    
    ;; Issue Impact Flow Tokens (IFT) to funder
    (mint-tokens project-id tx-sender total-amount)
    
    (var-set stream-counter stream-id)
    (ok stream-id)
  )
)

;; Claim streamed funds for a project
(define-public (claim-stream-funds (stream-id uint))
  (let
    (
      (stream (unwrap! (get-funding-stream stream-id) err-not-found))
      (project (unwrap! (get-project (get project-id stream)) err-not-found))
      (blocks-elapsed (- block-height (get start-block stream)))
      (max-blocks (- (get end-block stream) (get start-block stream)))
      (claimable-blocks (if (> blocks-elapsed max-blocks) max-blocks blocks-elapsed))
      (total-claimable (* (get amount-per-block stream) claimable-blocks))
      (already-streamed (get total-streamed stream))
      (to-claim (- total-claimable already-streamed))
      (platform-fee (/ (* to-claim (var-get platform-fee-percent)) u100))
      (net-amount (- to-claim platform-fee))
    )
    (asserts! (is-eq tx-sender (get creator project)) err-unauthorized)
    (asserts! (get is-active stream) err-inactive)
    (asserts! (> to-claim u0) err-invalid-amount)
    
    ;; Transfer funds from contract to project creator
    (try! (as-contract (stx-transfer? net-amount tx-sender (get creator project))))
    (try! (as-contract (stx-transfer? platform-fee tx-sender contract-owner)))
    
    ;; Update stream
    (map-set funding-streams
      { stream-id: stream-id }
      (merge stream { total-streamed: total-claimable })
    )
    
    ;; Update project total raised
    (map-set projects
      { project-id: (get project-id stream) }
      (merge project { total-raised: (+ (get total-raised project) net-amount) })
    )
    
    (ok net-amount)
  )
)

;; Submit impact metric (Oracle function)
(define-public (submit-impact-metric (project-id uint) (metric-id uint) (value uint))
  (let
    (
      (project (unwrap! (get-project project-id) err-not-found))
    )
    (map-set impact-metrics
      { project-id: project-id, metric-id: metric-id }
      {
        value: value,
        verified: false,
        timestamp: block-height,
        reporter: tx-sender
      }
    )
    (ok true)
  )
)

;; Verify impact metric (Oracle verification)
(define-public (verify-impact-metric (project-id uint) (metric-id uint))
  (let
    (
      (metric (unwrap! (get-impact-metric project-id metric-id) err-not-found))
      (project (unwrap! (get-project project-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set impact-metrics
      { project-id: project-id, metric-id: metric-id }
      (merge metric { verified: true })
    )
    
    ;; Increase reputation for reporter
    (update-reputation (get reporter metric) true)
    
    (ok true)
  )
)

;; Add milestone for graduated funding release
(define-public (add-milestone (project-id uint) (milestone-id uint) (description (string-ascii 200)) (required-impact uint) (release-amount uint))
  (let
    (
      (project (unwrap! (get-project project-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get creator project)) err-unauthorized)
    
    (map-set project-milestones
      { project-id: project-id, milestone-id: milestone-id }
      {
        description: description,
        required-impact: required-impact,
        release-amount: release-amount,
        completed: false,
        verified: false
      }
    )
    (ok true)
  )
)

;; Complete milestone when impact threshold is met
(define-public (complete-milestone (project-id uint) (milestone-id uint) (metric-id uint))
  (let
    (
      (milestone (unwrap! (get-milestone project-id milestone-id) err-not-found))
      (metric (unwrap! (get-impact-metric project-id metric-id) err-not-found))
      (project (unwrap! (get-project project-id) err-not-found))
    )
    (asserts! (get verified metric) err-unauthorized)
    (asserts! (>= (get value metric) (get required-impact milestone)) err-unauthorized)
    (asserts! (not (get completed milestone)) err-already-exists)
    
    (map-set project-milestones
      { project-id: project-id, milestone-id: milestone-id }
      (merge milestone { completed: true, verified: true })
    )
    
    ;; Increase project reputation
    (map-set projects
      { project-id: project-id }
      (merge project { reputation-score: (+ (get reputation-score project) u10) })
    )
    
    (ok true)
  )
)

;; Private functions

;; Mint Impact Flow Tokens to stakeholders
(define-private (mint-tokens (project-id uint) (recipient principal) (amount uint))
  (begin
    (map-set project-tokens
      { project-id: project-id, holder: recipient }
      { balance: (+ (get balance (get-token-balance project-id recipient)) amount) }
    )
    true
  )
)

;; Update user reputation based on predictions
(define-private (update-reputation (user principal) (success bool))
  (let
    (
      (current-rep (get-user-reputation user))
      (new-successful (if success (+ (get successful-predictions current-rep) u1) (get successful-predictions current-rep)))
      (new-total (+ (get total-predictions current-rep) u1))
      (new-score (if (> new-total u0) (/ (* new-successful u100) new-total) u0))
    )
    (map-set user-reputation
      { user: user }
      {
        score: new-score,
        successful-predictions: new-successful,
        total-predictions: new-total
      }
    )
    true
  )
)

;; Transfer Impact Flow Tokens between users
(define-public (transfer-tokens (project-id uint) (amount uint) (recipient principal))
  (let
    (
      (sender-balance (get balance (get-token-balance project-id tx-sender)))
      (recipient-balance (get balance (get-token-balance project-id recipient)))
    )
    (asserts! (>= sender-balance amount) err-insufficient-funds)
    
    (map-set project-tokens
      { project-id: project-id, holder: tx-sender }
      { balance: (- sender-balance amount) }
    )
    
    (map-set project-tokens
      { project-id: project-id, holder: recipient }
      { balance: (+ recipient-balance amount) }
    )
    
    (ok true)
  )
)

;; Admin function to update platform fee
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u10) err-invalid-amount) ;; Max 10%
    (var-set platform-fee-percent new-fee)
    (ok true)
  )
)

;; Deactivate a project
(define-public (deactivate-project (project-id uint))
  (let
    (
      (project (unwrap! (get-project project-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get creator project)) err-unauthorized)
    
    (map-set projects
      { project-id: project-id }
      (merge project { is-active: false })
    )
    (ok true)
  )
)