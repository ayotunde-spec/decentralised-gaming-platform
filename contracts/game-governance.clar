;; Game Governance Contract
;; Facilitates player governance, voting mechanisms, creator rewards, and anti-cheat systems

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-not-authorized (err u200))
(define-constant err-proposal-not-found (err u201))
(define-constant err-voting-closed (err u202))
(define-constant err-already-voted (err u203))
(define-constant err-insufficient-stake (err u204))
(define-constant err-invalid-proposal (err u205))
(define-constant err-dispute-not-found (err u206))
(define-constant err-report-not-found (err u207))
(define-constant err-creator-not-found (err u208))

;; Data Variables
(define-data-var proposal-counter uint u0)
(define-data-var dispute-counter uint u0)
(define-data-var report-counter uint u0)
(define-data-var minimum-voting-stake uint u1000000) ;; 1 STX
(define-data-var voting-period-blocks uint u144) ;; ~24 hours
(define-data-var creator-reward-pool uint u0)
(define-data-var governance-enabled bool true)

;; Data Maps
(define-map proposals
  { proposal-id: uint }
  {
    proposer: principal,
    title: (string-ascii 128),
    description: (string-ascii 512),
    proposal-type: (string-ascii 32),
    target-contract: (optional principal),
    execution-data: (optional (buff 2048)),
    voting-start: uint,
    voting-end: uint,
    votes-for: uint,
    votes-against: uint,
    status: (string-ascii 16),
    executed: bool,
    minimum-quorum: uint
  }
)

(define-map votes
  { proposal-id: uint, voter: principal }
  { vote: bool, stake: uint, timestamp: uint }
)

(define-map user-governance-stats
  { user: principal }
  {
    total-votes: uint,
    stake-locked: uint,
    reputation-score: uint,
    last-activity: uint
  }
)

(define-map creator-profiles
  { creator: principal }
  {
    content-count: uint,
    total-earnings: uint,
    reputation-score: uint,
    verified-creator: bool,
    revenue-share-percentage: uint,
    last-contribution: uint
  }
)

(define-map content-submissions
  { content-id: uint }
  {
    creator: principal,
    content-type: (string-ascii 32),
    title: (string-ascii 128),
    description: (string-ascii 512),
    game-target: (string-ascii 64),
    submission-date: uint,
    approval-status: (string-ascii 16),
    revenue-generated: uint,
    community-rating: uint
  }
)

(define-map anti-cheat-reports
  { report-id: uint }
  {
    reporter: principal,
    accused: principal,
    game-id: (string-ascii 64),
    report-type: (string-ascii 32),
    evidence-hash: (buff 32),
    description: (string-ascii 512),
    report-date: uint,
    status: (string-ascii 16),
    community-votes: uint,
    resolution: (optional (string-ascii 256))
  }
)

(define-map disputes
  { dispute-id: uint }
  {
    plaintiff: principal,
    defendant: principal,
    dispute-type: (string-ascii 32),
    description: (string-ascii 512),
    evidence-hash: (buff 32),
    filing-date: uint,
    status: (string-ascii 16),
    resolution-votes: uint,
    resolution: (optional (string-ascii 256)),
    mediator: (optional principal)
  }
)

(define-map dispute-votes
  { dispute-id: uint, voter: principal }
  { vote-for-plaintiff: bool, stake: uint, timestamp: uint }
)

;; Public Functions

;; Create a governance proposal
(define-public (create-proposal
  (title (string-ascii 128))
  (description (string-ascii 512))
  (proposal-type (string-ascii 32))
  (target-contract (optional principal))
  (execution-data (optional (buff 2048)))
  (minimum-quorum uint)
)
  (let
    (
      (proposal-id (+ (var-get proposal-counter) u1))
      (voting-start stacks-block-height)
      (voting-end (+ stacks-block-height (var-get voting-period-blocks)))
      (user-stats (get-user-governance-stats tx-sender))
    )
    (asserts! (var-get governance-enabled) (err u209))
    (asserts! (>= (get reputation-score user-stats) u10) err-insufficient-stake)
    (asserts! (> (len title) u0) (err u210))
    (asserts! (> minimum-quorum u0) err-invalid-proposal)
    
    (map-set proposals
      { proposal-id: proposal-id }
      {
        proposer: tx-sender,
        title: title,
        description: description,
        proposal-type: proposal-type,
        target-contract: target-contract,
        execution-data: execution-data,
        voting-start: voting-start,
        voting-end: voting-end,
        votes-for: u0,
        votes-against: u0,
        status: "active",
        executed: false,
        minimum-quorum: minimum-quorum
      }
    )
    
    (var-set proposal-counter proposal-id)
    (ok proposal-id)
  )
)

;; Vote on a proposal
(define-public (vote-on-proposal (proposal-id uint) (vote-for bool) (stake-amount uint))
  (let
    (
      (proposal-data (unwrap! (map-get? proposals { proposal-id: proposal-id }) err-proposal-not-found))
      (existing-vote (map-get? votes { proposal-id: proposal-id, voter: tx-sender }))
      (user-stats (get-user-governance-stats tx-sender))
    )
    (asserts! (is-none existing-vote) err-already-voted)
    (asserts! (<= stacks-block-height (get voting-end proposal-data)) err-voting-closed)
    (asserts! (>= stake-amount (var-get minimum-voting-stake)) err-insufficient-stake)
    (asserts! (is-eq (get status proposal-data) "active") err-voting-closed)
    
    ;; Lock user's stake
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    
    ;; Record vote
    (map-set votes
      { proposal-id: proposal-id, voter: tx-sender }
      { vote: vote-for, stake: stake-amount, timestamp: stacks-block-height }
    )
    
    ;; Update proposal vote counts
    (if vote-for
      (map-set proposals
        { proposal-id: proposal-id }
        (merge proposal-data { votes-for: (+ (get votes-for proposal-data) stake-amount) })
      )
      (map-set proposals
        { proposal-id: proposal-id }
        (merge proposal-data { votes-against: (+ (get votes-against proposal-data) stake-amount) })
      )
    )
    
    ;; Update user governance stats
    (map-set user-governance-stats
      { user: tx-sender }
      {
        total-votes: (+ (get total-votes user-stats) u1),
        stake-locked: (+ (get stake-locked user-stats) stake-amount),
        reputation-score: (+ (get reputation-score user-stats) u1),
        last-activity: stacks-block-height
      }
    )
    
    (ok true)
  )
)

;; Register as content creator
(define-public (register-creator (revenue-share-percentage uint))
  (begin
    (asserts! (<= revenue-share-percentage u5000) (err u211)) ;; Max 50%
    (asserts! (is-none (map-get? creator-profiles { creator: tx-sender })) (err u212))
    
    (map-set creator-profiles
      { creator: tx-sender }
      {
        content-count: u0,
        total-earnings: u0,
        reputation-score: u10,
        verified-creator: false,
        revenue-share-percentage: revenue-share-percentage,
        last-contribution: stacks-block-height
      }
    )
    
    (ok true)
  )
)

;; Submit content for approval
(define-public (submit-content
  (content-type (string-ascii 32))
  (title (string-ascii 128))
  (description (string-ascii 512))
  (game-target (string-ascii 64))
)
  (let
    (
      (content-id (+ (var-get proposal-counter) u1))
      (creator-profile (unwrap! (map-get? creator-profiles { creator: tx-sender }) err-creator-not-found))
    )
    (asserts! (> (len title) u0) (err u213))
    (asserts! (> (len game-target) u0) (err u214))
    
    (map-set content-submissions
      { content-id: content-id }
      {
        creator: tx-sender,
        content-type: content-type,
        title: title,
        description: description,
        game-target: game-target,
        submission-date: stacks-block-height,
        approval-status: "pending",
        revenue-generated: u0,
        community-rating: u0
      }
    )
    
    ;; Update creator profile
    (map-set creator-profiles
      { creator: tx-sender }
      (merge creator-profile { 
        content-count: (+ (get content-count creator-profile) u1),
        last-contribution: stacks-block-height
      })
    )
    
    (ok content-id)
  )
)

;; File anti-cheat report
(define-public (file-anti-cheat-report
  (accused principal)
  (game-id (string-ascii 64))
  (report-type (string-ascii 32))
  (evidence-hash (buff 32))
  (description (string-ascii 512))
)
  (let
    (
      (report-id (+ (var-get report-counter) u1))
    )
    (asserts! (not (is-eq tx-sender accused)) (err u215))
    (asserts! (> (len description) u0) (err u216))
    
    (map-set anti-cheat-reports
      { report-id: report-id }
      {
        reporter: tx-sender,
        accused: accused,
        game-id: game-id,
        report-type: report-type,
        evidence-hash: evidence-hash,
        description: description,
        report-date: stacks-block-height,
        status: "open",
        community-votes: u0,
        resolution: none
      }
    )
    
    (var-set report-counter report-id)
    (ok report-id)
  )
)

;; File dispute
(define-public (file-dispute
  (defendant principal)
  (dispute-type (string-ascii 32))
  (description (string-ascii 512))
  (evidence-hash (buff 32))
)
  (let
    (
      (dispute-id (+ (var-get dispute-counter) u1))
    )
    (asserts! (not (is-eq tx-sender defendant)) (err u217))
    (asserts! (> (len description) u0) (err u218))
    
    (map-set disputes
      { dispute-id: dispute-id }
      {
        plaintiff: tx-sender,
        defendant: defendant,
        dispute-type: dispute-type,
        description: description,
        evidence-hash: evidence-hash,
        filing-date: stacks-block-height,
        status: "open",
        resolution-votes: u0,
        resolution: none,
        mediator: none
      }
    )
    
    (var-set dispute-counter dispute-id)
    (ok dispute-id)
  )
)

;; Vote on dispute resolution
(define-public (vote-on-dispute (dispute-id uint) (vote-for-plaintiff bool) (stake-amount uint))
  (let
    (
      (dispute-data (unwrap! (map-get? disputes { dispute-id: dispute-id }) err-dispute-not-found))
      (existing-vote (map-get? dispute-votes { dispute-id: dispute-id, voter: tx-sender }))
    )
    (asserts! (is-none existing-vote) err-already-voted)
    (asserts! (is-eq (get status dispute-data) "open") (err u219))
    (asserts! (>= stake-amount (var-get minimum-voting-stake)) err-insufficient-stake)
    
    ;; Lock stake for voting
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    
    (map-set dispute-votes
      { dispute-id: dispute-id, voter: tx-sender }
      { vote-for-plaintiff: vote-for-plaintiff, stake: stake-amount, timestamp: stacks-block-height }
    )
    
    ;; Update dispute vote count
    (map-set disputes
      { dispute-id: dispute-id }
      (merge dispute-data { resolution-votes: (+ (get resolution-votes dispute-data) u1) })
    )
    
    (ok true)
  )
)

;; Admin function to distribute creator rewards
(define-public (distribute-creator-rewards (creator principal) (amount uint))
  (let
    (
      (creator-profile (unwrap! (map-get? creator-profiles { creator: creator }) err-creator-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-not-authorized)
    (asserts! (> amount u0) (err u220))
    
    ;; Transfer reward to creator
    (try! (as-contract (stx-transfer? amount tx-sender creator)))
    
    ;; Update creator earnings
    (map-set creator-profiles
      { creator: creator }
      (merge creator-profile {
        total-earnings: (+ (get total-earnings creator-profile) amount),
        reputation-score: (+ (get reputation-score creator-profile) u5)
      })
    )
    
    (ok true)
  )
)

;; Read-only Functions

;; Get proposal details
(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

;; Get user vote on proposal
(define-read-only (get-user-vote (proposal-id uint) (voter principal))
  (map-get? votes { proposal-id: proposal-id, voter: voter })
)

;; Get user governance statistics
(define-read-only (get-user-governance-stats (user principal))
  (default-to
    { total-votes: u0, stake-locked: u0, reputation-score: u0, last-activity: u0 }
    (map-get? user-governance-stats { user: user })
  )
)

;; Get creator profile
(define-read-only (get-creator-profile (creator principal))
  (map-get? creator-profiles { creator: creator })
)

;; Get content submission details
(define-read-only (get-content-submission (content-id uint))
  (map-get? content-submissions { content-id: content-id })
)

;; Get anti-cheat report
(define-read-only (get-anti-cheat-report (report-id uint))
  (map-get? anti-cheat-reports { report-id: report-id })
)

;; Get dispute details
(define-read-only (get-dispute (dispute-id uint))
  (map-get? disputes { dispute-id: dispute-id })
)

;; Get current counters
(define-read-only (get-proposal-counter)
  (var-get proposal-counter)
)

(define-read-only (get-dispute-counter)
  (var-get dispute-counter)
)

(define-read-only (get-report-counter)
  (var-get report-counter)
)

;; Get governance settings
(define-read-only (get-minimum-voting-stake)
  (var-get minimum-voting-stake)
)

(define-read-only (get-voting-period-blocks)
  (var-get voting-period-blocks)
)

(define-read-only (is-governance-enabled)
  (var-get governance-enabled)
)

