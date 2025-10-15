;; Driver Governance DAO Contract
;; Enable driver voting on platform policies, manage revenue distribution, handle dispute resolution

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u200))
(define-constant err-not-found (err u201))
(define-constant err-invalid-state (err u202))
(define-constant err-already-voted (err u203))
(define-constant err-proposal-expired (err u204))
(define-constant err-insufficient-stake (err u205))
(define-constant min-proposal-stake u5000000) ;; 5 STX minimum stake
(define-constant voting-period u1440) ;; 1440 blocks (~1 week)
(define-constant quorum-threshold u51) ;; 51% quorum

;; Data Variables
(define-data-var next-proposal-id uint u1)
(define-data-var treasury-balance uint u0)
(define-data-var min-driver-rides uint u10) ;; Minimum rides to vote
(define-data-var revenue-distribution-percentage uint u80) ;; 80% to drivers

;; Data Maps
(define-map proposals uint {
  proposer: principal,
  title: (string-ascii 100),
  description: (string-ascii 500),
  proposal-type: (string-ascii 50),
  target-value: (optional uint),
  votes-for: uint,
  votes-against: uint,
  total-eligible-voters: uint,
  created-at: uint,
  expires-at: uint,
  executed: bool,
  stake-amount: uint
})

(define-map proposal-votes {proposal-id: uint, voter: principal} {
  vote: bool, ;; true for yes, false for no
  voting-power: uint,
  timestamp: uint
})

(define-map driver-stakes principal {
  staked-amount: uint,
  stake-timestamp: uint,
  voting-power: uint
})

(define-map dao-members principal {
  join-date: uint,
  total-votes: uint,
  reputation-score: uint,
  is-active: bool
})

(define-map dispute-cases uint {
  plaintiff: principal,
  defendant: principal,
  case-type: (string-ascii 50),
  description: (string-ascii 300),
  evidence: (string-ascii 200),
  status: (string-ascii 20),
  created-at: uint,
  resolver: (optional principal),
  resolution: (optional (string-ascii 300)),
  compensation: (optional uint)
})

(define-map revenue-distributions uint {
  period-start: uint,
  period-end: uint,
  total-revenue: uint,
  driver-pool: uint,
  platform-pool: uint,
  distributed: bool,
  eligible-drivers: uint
})

;; Public Functions

;; Join DAO as a driver member
(define-public (join-dao (stake-amount uint))
  (begin
    (asserts! (>= stake-amount min-proposal-stake) err-insufficient-stake)
    (asserts! (is-none (map-get? dao-members tx-sender)) err-already-voted)
    
    ;; Transfer stake to contract
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    
    ;; Register member
    (map-set dao-members tx-sender {
      join-date: stacks-block-height,
      total-votes: u0,
      reputation-score: u100,
      is-active: true
    })
    
    ;; Record stake
    (map-set driver-stakes tx-sender {
      staked-amount: stake-amount,
      stake-timestamp: stacks-block-height,
      voting-power: (calculate-voting-power stake-amount u0)
    })
    
    (ok true)
  )
)

;; Create a governance proposal
(define-public (create-proposal 
  (title (string-ascii 100))
  (description (string-ascii 500))
  (proposal-type (string-ascii 50))
  (target-value (optional uint))
  (stake-amount uint))
  (let 
    (
      (proposal-id (var-get next-proposal-id))
      (member (unwrap! (map-get? dao-members tx-sender) err-not-found))
    )
    (asserts! (get is-active member) err-unauthorized)
    (asserts! (>= stake-amount min-proposal-stake) err-insufficient-stake)
    
    ;; Transfer proposal stake
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    
    ;; Create proposal
    (map-set proposals proposal-id {
      proposer: tx-sender,
      title: title,
      description: description,
      proposal-type: proposal-type,
      target-value: target-value,
      votes-for: u0,
      votes-against: u0,
      total-eligible-voters: (get-total-eligible-voters),
      created-at: stacks-block-height,
      expires-at: (+ stacks-block-height voting-period),
      executed: false,
      stake-amount: stake-amount
    })
    
    (var-set next-proposal-id (+ proposal-id u1))
    (ok proposal-id)
  )
)

;; Vote on a proposal
(define-public (vote-on-proposal (proposal-id uint) (vote bool))
  (let 
    (
      (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
      (member (unwrap! (map-get? dao-members tx-sender) err-not-found))
      (stake (unwrap! (map-get? driver-stakes tx-sender) err-not-found))
      (vote-key {proposal-id: proposal-id, voter: tx-sender})
    )
    (asserts! (get is-active member) err-unauthorized)
    (asserts! (< stacks-block-height (get expires-at proposal)) err-proposal-expired)
    (asserts! (is-none (map-get? proposal-votes vote-key)) err-already-voted)
    
    ;; Record vote
    (map-set proposal-votes vote-key {
      vote: vote,
      voting-power: (get voting-power stake),
      timestamp: stacks-block-height
    })
    
    ;; Update proposal vote counts
    (if vote
      (map-set proposals proposal-id (merge proposal {
        votes-for: (+ (get votes-for proposal) (get voting-power stake))
      }))
      (map-set proposals proposal-id (merge proposal {
        votes-against: (+ (get votes-against proposal) (get voting-power stake))
      }))
    )
    
    ;; Update member stats
    (map-set dao-members tx-sender (merge member {
      total-votes: (+ (get total-votes member) u1)
    }))
    
    (ok true)
  )
)

;; Execute a passed proposal
(define-public (execute-proposal (proposal-id uint))
  (let 
    (
      (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
    )
    (asserts! (not (get executed proposal)) err-invalid-state)
    (asserts! (>= stacks-block-height (get expires-at proposal)) err-proposal-expired)
    
    ;; Check if proposal passed
    (let 
      (
        (total-votes (+ (get votes-for proposal) (get votes-against proposal)))
        (quorum-met (>= (* total-votes u100) (* (get total-eligible-voters proposal) quorum-threshold)))
        (proposal-passed (> (get votes-for proposal) (get votes-against proposal)))
      )
      (asserts! (and quorum-met proposal-passed) err-invalid-state)
      
      ;; Execute based on proposal type
      (if (is-eq (get proposal-type proposal) "fee-change")
        (begin
          ;; Update platform fee if target-value is provided
          (match (get target-value proposal)
            new-fee (begin (var-set revenue-distribution-percentage new-fee) true)
            true
          )
        )
        ;; Add more proposal type handling here
        true
      )
      
      ;; Mark as executed and return stake
      (map-set proposals proposal-id (merge proposal {executed: true}))
      (try! (as-contract (stx-transfer? (get stake-amount proposal) tx-sender (get proposer proposal))))
      
      (ok true)
    )
  )
)

;; File a dispute
(define-public (file-dispute 
  (defendant principal)
  (case-type (string-ascii 50))
  (description (string-ascii 300))
  (evidence (string-ascii 200)))
  (let 
    (
      (dispute-id (var-get next-proposal-id))
      (member (unwrap! (map-get? dao-members tx-sender) err-not-found))
    )
    (asserts! (get is-active member) err-unauthorized)
    
    (map-set dispute-cases dispute-id {
      plaintiff: tx-sender,
      defendant: defendant,
      case-type: case-type,
      description: description,
      evidence: evidence,
      status: "pending",
      created-at: stacks-block-height,
      resolver: none,
      resolution: none,
      compensation: none
    })
    
    (var-set next-proposal-id (+ dispute-id u1))
    (ok dispute-id)
  )
)

;; Resolve a dispute (for dispute resolvers)
(define-public (resolve-dispute 
  (dispute-id uint)
  (resolution (string-ascii 300))
  (compensation (optional uint)))
  (let 
    (
      (dispute (unwrap! (map-get? dispute-cases dispute-id) err-not-found))
      (member (unwrap! (map-get? dao-members tx-sender) err-not-found))
    )
    (asserts! (get is-active member) err-unauthorized)
    (asserts! (is-eq (get status dispute) "pending") err-invalid-state)
    
    ;; Update dispute resolution
    (map-set dispute-cases dispute-id (merge dispute {
      status: "resolved",
      resolver: (some tx-sender),
      resolution: (some resolution),
      compensation: compensation
    }))
    
    ;; Handle compensation if specified
    (match compensation
      amount (begin (try! (as-contract (stx-transfer? amount tx-sender (get plaintiff dispute)))) true)
      true
    )
    
    (ok true)
  )
)

;; Distribute revenue to drivers
(define-public (distribute-revenue (period-start uint) (period-end uint) (total-revenue uint))
  (let 
    (
      (distribution-id (var-get next-proposal-id))
      (driver-pool (/ (* total-revenue (var-get revenue-distribution-percentage)) u100))
      (platform-pool (- total-revenue driver-pool))
    )
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    
    (map-set revenue-distributions distribution-id {
      period-start: period-start,
      period-end: period-end,
      total-revenue: total-revenue,
      driver-pool: driver-pool,
      platform-pool: platform-pool,
      distributed: false,
      eligible-drivers: (get-active-drivers-count)
    })
    
    (var-set treasury-balance (+ (var-get treasury-balance) driver-pool))
    (var-set next-proposal-id (+ distribution-id u1))
    (ok distribution-id)
  )
)

;; Read Only Functions

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id)
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? proposal-votes {proposal-id: proposal-id, voter: voter})
)

(define-read-only (get-dao-member (member principal))
  (map-get? dao-members member)
)

(define-read-only (get-driver-stake (driver principal))
  (map-get? driver-stakes driver)
)

(define-read-only (get-dispute (dispute-id uint))
  (map-get? dispute-cases dispute-id)
)

(define-read-only (get-revenue-distribution (distribution-id uint))
  (map-get? revenue-distributions distribution-id)
)

(define-read-only (calculate-voting-power (stake-amount uint) (ride-count uint))
  (+ (* stake-amount u10) (* ride-count u100))
)

(define-read-only (get-total-eligible-voters)
  ;; Simplified calculation - would need to iterate through all members in practice
  u1000 ;; Placeholder
)

(define-read-only (get-active-drivers-count)
  ;; Simplified calculation - would need to count active members
  u500 ;; Placeholder
)

(define-read-only (get-dao-stats)
  {
    next-proposal-id: (var-get next-proposal-id),
    treasury-balance: (var-get treasury-balance),
    min-driver-rides: (var-get min-driver-rides),
    revenue-distribution-percentage: (var-get revenue-distribution-percentage)
  }
)

