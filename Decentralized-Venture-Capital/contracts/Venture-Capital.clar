;; Decentralized Venture Capital Contract
;; Community-driven startup funding with transparent voting

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_PROPOSAL_NOT_FOUND (err u101))
(define-constant ERR_INSUFFICIENT_FUNDS (err u102))
(define-constant ERR_VOTING_ENDED (err u103))
(define-constant ERR_ALREADY_VOTED (err u104))
(define-constant ERR_PROPOSAL_NOT_ACTIVE (err u105))
(define-constant ERR_INVALID_AMOUNT (err u106))
(define-constant ERR_MILESTONE_NOT_FOUND (err u107))
(define-constant ERR_MILESTONE_COMPLETED (err u108))

;; Data Variables
(define-data-var proposal-counter uint u0)
(define-data-var total-pool-funds uint u0)
(define-data-var min-proposal-amount uint u1000000) ;; 1 STX minimum
(define-data-var voting-period uint u1008) ;; ~1 week in blocks

;; Data Maps
(define-map proposals
  { proposal-id: uint }
  {
    founder: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    funding-goal: uint,
    funds-raised: uint,
    votes-for: uint,
    votes-against: uint,
    voting-ends: uint,
    status: (string-ascii 20), ;; "active", "funded", "rejected", "completed"
    milestones-completed: uint,
    total-milestones: uint
  }
)

(define-map user-stakes
  { user: principal }
  { amount: uint, voting-power: uint }
)

(define-map proposal-votes
  { proposal-id: uint, voter: principal }
  { vote: bool, amount: uint }
)

(define-map milestones
  { proposal-id: uint, milestone-id: uint }
  {
    description: (string-ascii 200),
    funding-amount: uint,
    completed: bool,
    votes-for: uint,
    votes-against: uint,
    voting-ends: uint
  }
)

(define-map milestone-votes
  { proposal-id: uint, milestone-id: uint, voter: principal }
  { vote: bool }
)

;; Public Functions

;; Stake STX to gain voting power in the DAO
(define-public (stake-tokens (amount uint))
  (let (
    (current-stake (default-to { amount: u0, voting-power: u0 } 
                   (map-get? user-stakes { user: tx-sender })))
    (new-amount (+ (get amount current-stake) amount))
    (new-voting-power (+ (get voting-power current-stake) amount))
  )
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set user-stakes 
      { user: tx-sender }
      { amount: new-amount, voting-power: new-voting-power }
    )
    (var-set total-pool-funds (+ (var-get total-pool-funds) amount))
    (ok new-voting-power)
  )
)

;; Submit a funding proposal
(define-public (submit-proposal 
  (title (string-ascii 100))
  (description (string-ascii 500))
  (funding-goal uint)
  (total-milestones uint))
  (let (
    (proposal-id (+ (var-get proposal-counter) u1))
    (voting-ends (+ block-height (var-get voting-period)))
  )
    (asserts! (>= funding-goal (var-get min-proposal-amount)) ERR_INVALID_AMOUNT)
    (asserts! (> total-milestones u0) ERR_INVALID_AMOUNT)
    
    (map-set proposals
      { proposal-id: proposal-id }
      {
        founder: tx-sender,
        title: title,
        description: description,
        funding-goal: funding-goal,
        funds-raised: u0,
        votes-for: u0,
        votes-against: u0,
        voting-ends: voting-ends,
        status: "active",
        milestones-completed: u0,
        total-milestones: total-milestones
      }
    )
    (var-set proposal-counter proposal-id)
    (ok proposal-id)
  )
)

;; Vote on a proposal
(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
  (let (
    (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR_PROPOSAL_NOT_FOUND))
    (user-stake (unwrap! (map-get? user-stakes { user: tx-sender }) ERR_NOT_AUTHORIZED))
    (voting-power (get voting-power user-stake))
    (existing-vote (map-get? proposal-votes { proposal-id: proposal-id, voter: tx-sender }))
  )
    (asserts! (< block-height (get voting-ends proposal)) ERR_VOTING_ENDED)
    (asserts! (is-eq (get status proposal) "active") ERR_PROPOSAL_NOT_ACTIVE)
    (asserts! (is-none existing-vote) ERR_ALREADY_VOTED)
    (asserts! (> voting-power u0) ERR_NOT_AUTHORIZED)
    
    (map-set proposal-votes
      { proposal-id: proposal-id, voter: tx-sender }
      { vote: vote-for, amount: voting-power }
    )
    
    (if vote-for
      (map-set proposals
        { proposal-id: proposal-id }
        (merge proposal { votes-for: (+ (get votes-for proposal) voting-power) })
      )
      (map-set proposals
        { proposal-id: proposal-id }
        (merge proposal { votes-against: (+ (get votes-against proposal) voting-power) })
      )
    )
    (ok true)
  )
)

;; Execute proposal funding after voting ends
(define-public (execute-proposal (proposal-id uint))
  (let (
    (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR_PROPOSAL_NOT_FOUND))
    (votes-for (get votes-for proposal))
    (votes-against (get votes-against proposal))
    (funding-goal (get funding-goal proposal))
  )
    (asserts! (>= block-height (get voting-ends proposal)) ERR_VOTING_ENDED)
    (asserts! (is-eq (get status proposal) "active") ERR_PROPOSAL_NOT_ACTIVE)
    (asserts! (>= (var-get total-pool-funds) funding-goal) ERR_INSUFFICIENT_FUNDS)
    
    (if (> votes-for votes-against)
      (begin
        (try! (as-contract (stx-transfer? funding-goal tx-sender (get founder proposal))))
        (map-set proposals
          { proposal-id: proposal-id }
          (merge proposal { 
            status: "funded",
            funds-raised: funding-goal
          })
        )
        (var-set total-pool-funds (- (var-get total-pool-funds) funding-goal))
        (ok "funded")
      )
      (begin
        (map-set proposals
          { proposal-id: proposal-id }
          (merge proposal { status: "rejected" })
        )
        (ok "rejected")
      )
    )
  )
)

;; Create milestone for funded proposal
(define-public (create-milestone 
  (proposal-id uint) 
  (milestone-id uint)
  (description (string-ascii 200))
  (funding-amount uint))
  (let (
    (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR_PROPOSAL_NOT_FOUND))
    (voting-ends (+ block-height (var-get voting-period)))
  )
    (asserts! (is-eq tx-sender (get founder proposal)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status proposal) "funded") ERR_PROPOSAL_NOT_ACTIVE)
    
    (map-set milestones
      { proposal-id: proposal-id, milestone-id: milestone-id }
      {
        description: description,
        funding-amount: funding-amount,
        completed: false,
        votes-for: u0,
        votes-against: u0,
        voting-ends: voting-ends
      }
    )
    (ok true)
  )
)

;; Vote on milestone completion
(define-public (vote-on-milestone (proposal-id uint) (milestone-id uint) (vote-for bool))
  (let (
    (milestone (unwrap! (map-get? milestones { proposal-id: proposal-id, milestone-id: milestone-id }) ERR_MILESTONE_NOT_FOUND))
    (user-stake (unwrap! (map-get? user-stakes { user: tx-sender }) ERR_NOT_AUTHORIZED))
    (voting-power (get voting-power user-stake))
    (existing-vote (map-get? milestone-votes { proposal-id: proposal-id, milestone-id: milestone-id, voter: tx-sender }))
  )
    (asserts! (< block-height (get voting-ends milestone)) ERR_VOTING_ENDED)
    (asserts! (not (get completed milestone)) ERR_MILESTONE_COMPLETED)
    (asserts! (is-none existing-vote) ERR_ALREADY_VOTED)
    (asserts! (> voting-power u0) ERR_NOT_AUTHORIZED)
    
    (map-set milestone-votes
      { proposal-id: proposal-id, milestone-id: milestone-id, voter: tx-sender }
      { vote: vote-for }
    )
    
    (if vote-for
      (map-set milestones
        { proposal-id: proposal-id, milestone-id: milestone-id }
        (merge milestone { votes-for: (+ (get votes-for milestone) voting-power) })
      )
      (map-set milestones
        { proposal-id: proposal-id, milestone-id: milestone-id }
        (merge milestone { votes-against: (+ (get votes-against milestone) voting-power) })
      )
    )
    (ok true)
  )
)

;; Execute milestone funding
(define-public (execute-milestone (proposal-id uint) (milestone-id uint))
  (let (
    (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR_PROPOSAL_NOT_FOUND))
    (milestone (unwrap! (map-get? milestones { proposal-id: proposal-id, milestone-id: milestone-id }) ERR_MILESTONE_NOT_FOUND))
    (votes-for (get votes-for milestone))
    (votes-against (get votes-against milestone))
    (funding-amount (get funding-amount milestone))
  )
    (asserts! (>= block-height (get voting-ends milestone)) ERR_VOTING_ENDED)
    (asserts! (not (get completed milestone)) ERR_MILESTONE_COMPLETED)
    (asserts! (>= (var-get total-pool-funds) funding-amount) ERR_INSUFFICIENT_FUNDS)
    
    (if (> votes-for votes-against)
      (begin
        (try! (as-contract (stx-transfer? funding-amount tx-sender (get founder proposal))))
        (map-set milestones
          { proposal-id: proposal-id, milestone-id: milestone-id }
          (merge milestone { completed: true })
        )
        (map-set proposals
          { proposal-id: proposal-id }
          (merge proposal { 
            milestones-completed: (+ (get milestones-completed proposal) u1)
          })
        )
        (var-set total-pool-funds (- (var-get total-pool-funds) funding-amount))
        (ok true)
      )
      (ok false)
    )
  )
)

;; Withdraw unstaked tokens
(define-public (withdraw-stake (amount uint))
  (let (
    (user-stake (unwrap! (map-get? user-stakes { user: tx-sender }) ERR_NOT_AUTHORIZED))
    (staked-amount (get amount user-stake))
    (new-amount (- staked-amount amount))
    (new-voting-power (- (get voting-power user-stake) amount))
  )
    (asserts! (<= amount staked-amount) ERR_INSUFFICIENT_FUNDS)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    
    (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
    (map-set user-stakes
      { user: tx-sender }
      { amount: new-amount, voting-power: new-voting-power }
    )
    (var-set total-pool-funds (- (var-get total-pool-funds) amount))
    (ok new-amount)
  )
)

;; Read-only functions
(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

(define-read-only (get-user-stake (user principal))
  (map-get? user-stakes { user: user })
)

(define-read-only (get-milestone (proposal-id uint) (milestone-id uint))
  (map-get? milestones { proposal-id: proposal-id, milestone-id: milestone-id })
)

(define-read-only (get-total-pool-funds)
  (var-get total-pool-funds)
)

(define-read-only (get-proposal-count)
  (var-get proposal-counter)
)

(define-read-only (has-voted (proposal-id uint) (voter principal))
  (is-some (map-get? proposal-votes { proposal-id: proposal-id, voter: voter }))
)

(define-read-only (has-voted-milestone (proposal-id uint) (milestone-id uint) (voter principal))
  (is-some (map-get? milestone-votes { proposal-id: proposal-id, milestone-id: milestone-id, voter: voter }))
)