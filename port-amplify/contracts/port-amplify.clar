;; Port-Amplify: Decentralized Fair Trade Verification Platform

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-SCORE (err u103))
(define-constant ERR-INSUFFICIENT-FUNDS (err u104))
(define-constant ERR-BOND-CLOSED (err u105))
(define-constant ERR-NOT-VALIDATOR (err u106))
(define-constant ERR-ALREADY-VOTED (err u107))

;; Impact score range: 0 - 1000
(define-constant MAX-IMPACT-SCORE u1000)
;; Minimum stake required to become a validator (in uSTX)
(define-constant MIN-VALIDATOR-STAKE u1000000)
;; Number of validator votes required to finalize a score
(define-constant QUORUM u3)

;; ============================================================
;; DATA MAPS AND VARS
;; ============================================================

;; Global counters
(define-data-var next-producer-id uint u1)
(define-data-var next-bond-id uint u1)
(define-data-var next-receipt-id uint u1)

;; Governance token balances
(define-map governance-tokens
  { holder: principal }
  { balance: uint }
)

;; Producer profiles
(define-map producers
  { producer-id: uint }
  {
    owner: principal,
    name: (string-ascii 64),
    region: (string-ascii 32),
    impact-score: uint,
    total-premiums-earned: uint,
    active: bool,
    registered-at: uint
  }
)

;; Lookup producer ID by principal
(define-map producer-by-principal
  { owner: principal }
  { producer-id: uint }
)

;; Validators
(define-map validators
  { validator: principal }
  {
    staked: uint,
    votes-cast: uint,
    active: bool,
    registered-at: uint
  }
)

;; Pending score submissions: one vote per validator per producer
(define-map score-submissions
  { producer-id: uint, validator: principal }
  { score: uint }
)

;; Aggregated pending score data for quorum voting
(define-map pending-scores
  { producer-id: uint }
  {
    score-sum: uint,
    vote-count: uint
  }
)

;; Impact bonds
(define-map impact-bonds
  { bond-id: uint }
  {
    creator: principal,
    producer-id: uint,
    target-score: uint,
    funding-goal: uint,
    funded-amount: uint,
    description: (string-ascii 128),
    open: bool,
    finalized: bool,
    created-at: uint
  }
)

;; Track individual contributions to bonds
(define-map bond-contributions
  { bond-id: uint, contributor: principal }
  { amount: uint }
)

;; Immutable impact receipts for consumers
(define-map impact-receipts
  { receipt-id: uint }
  {
    consumer: principal,
    producer-id: uint,
    bond-id: uint,
    amount: uint,
    impact-score-at-time: uint,
    issued-at: uint
  }
)

;; ============================================================
;; PRIVATE HELPERS
;; ============================================================

(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

(define-private (is-active-validator (addr principal))
  (match (map-get? validators { validator: addr })
    entry (get active entry)
    false
  )
)

(define-private (get-producer-score (producer-id uint))
  (match (map-get? producers { producer-id: producer-id })
    entry (get impact-score entry)
    u0
  )
)

(define-private (mint-governance-tokens (recipient principal) (amount uint))
  (let (
    (current-balance
      (default-to u0
        (get balance (map-get? governance-tokens { holder: recipient }))
      )
    )
  )
  (map-set governance-tokens
    { holder: recipient }
    { balance: (+ current-balance amount) }
  )
  )
)

;; ============================================================
;; VALIDATOR MANAGEMENT
;; ============================================================

;; Register as a community validator by staking STX
(define-public (register-validator)
  (let (
    (stake MIN-VALIDATOR-STAKE)
    (existing (map-get? validators { validator: tx-sender }))
  )
  (asserts! (is-none existing) ERR-ALREADY-EXISTS)
  (try! (stx-transfer? stake tx-sender (as-contract tx-sender)))
  (map-set validators
    { validator: tx-sender }
    {
      staked: stake,
      votes-cast: u0,
      active: true,
      registered-at: block-height
    }
  )
  ;; Reward validator with governance tokens
  (mint-governance-tokens tx-sender u100)
  (ok true)
  )
)

;; Deactivate a validator (owner only, returns stake)
(define-public (deactivate-validator (validator-addr principal))
  (let (
    (entry (unwrap! (map-get? validators { validator: validator-addr }) ERR-NOT-FOUND))
  )
  (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
  (map-set validators
    { validator: validator-addr }
    (merge entry { active: false })
  )
  (as-contract (stx-transfer? (get staked entry) tx-sender validator-addr))
  )
)

;; ============================================================
;; PRODUCER REGISTRATION
;; ============================================================

;; Register a new producer
(define-public (register-producer (name (string-ascii 64)) (region (string-ascii 32)))
  (let (
    (producer-id (var-get next-producer-id))
    (existing (map-get? producer-by-principal { owner: tx-sender }))
  )
  (asserts! (is-none existing) ERR-ALREADY-EXISTS)
  (map-set producers
    { producer-id: producer-id }
    {
      owner: tx-sender,
      name: name,
      region: region,
      impact-score: u0,
      total-premiums-earned: u0,
      active: true,
      registered-at: block-height
    }
  )
  (map-set producer-by-principal
    { owner: tx-sender }
    { producer-id: producer-id }
  )
  (var-set next-producer-id (+ producer-id u1))
  (ok producer-id)
  )
)

;; ============================================================
;; IMPACT SCORE VOTING
;; ============================================================

;; Validator submits an impact score for a producer.
;; Once QUORUM votes are collected the average is applied.
(define-public (submit-impact-score (producer-id uint) (score uint))
  (let (
    (validator-entry (unwrap! (map-get? validators { validator: tx-sender }) ERR-NOT-VALIDATOR))
    (producer-entry  (unwrap! (map-get? producers   { producer-id: producer-id }) ERR-NOT-FOUND))
    (already-voted   (is-some (map-get? score-submissions { producer-id: producer-id, validator: tx-sender })))
    (pending         (default-to { score-sum: u0, vote-count: u0 }
                       (map-get? pending-scores { producer-id: producer-id })))
    (new-sum         (+ (get score-sum pending) score))
    (new-count       (+ (get vote-count pending) u1))
  )
  (asserts! (get active validator-entry) ERR-NOT-VALIDATOR)
  (asserts! (not already-voted) ERR-ALREADY-VOTED)
  (asserts! (<= score MAX-IMPACT-SCORE) ERR-INVALID-SCORE)

  ;; Record individual vote
  (map-set score-submissions
    { producer-id: producer-id, validator: tx-sender }
    { score: score }
  )

  ;; Update validator stats
  (map-set validators
    { validator: tx-sender }
    (merge validator-entry { votes-cast: (+ (get votes-cast validator-entry) u1) })
  )

  ;; Check quorum
  (if (>= new-count QUORUM)
    (let (
      (avg-score (/ new-sum new-count))
    )
    ;; Finalize score
    (map-set producers
      { producer-id: producer-id }
      (merge producer-entry { impact-score: avg-score })
    )
    ;; Clear pending votes
    (map-delete pending-scores { producer-id: producer-id })
    ;; Reward validators with governance tokens for participation
    (mint-governance-tokens tx-sender u10)
    (ok avg-score)
    )
    ;; Quorum not yet reached - store running totals
    (begin
      (map-set pending-scores
        { producer-id: producer-id }
        { score-sum: new-sum, vote-count: new-count }
      )
      (ok u0)
    )
  )
  )
)

;; ============================================================
;; IMPACT BONDS
;; ============================================================

;; Create a new impact bond targeting a producer outcome
(define-public (create-impact-bond
    (producer-id uint)
    (target-score uint)
    (funding-goal uint)
    (description (string-ascii 128))
  )
  (let (
    (bond-id (var-get next-bond-id))
    (producer-check (unwrap! (map-get? producers { producer-id: producer-id }) ERR-NOT-FOUND))
  )
  (asserts! (<= target-score MAX-IMPACT-SCORE) ERR-INVALID-SCORE)
  (map-set impact-bonds
    { bond-id: bond-id }
    {
      creator: tx-sender,
      producer-id: producer-id,
      target-score: target-score,
      funding-goal: funding-goal,
      funded-amount: u0,
      description: description,
      open: true,
      finalized: false,
      created-at: block-height
    }
  )
  (var-set next-bond-id (+ bond-id u1))
  (ok bond-id)
  )
)

;; Contribute STX to an open impact bond
(define-public (fund-impact-bond (bond-id uint) (amount uint))
  (let (
    (bond (unwrap! (map-get? impact-bonds { bond-id: bond-id }) ERR-NOT-FOUND))
    (current-contribution
      (default-to u0
        (get amount (map-get? bond-contributions { bond-id: bond-id, contributor: tx-sender }))
      )
    )
    (new-funded (+ (get funded-amount bond) amount))
  )
  (asserts! (get open bond) ERR-BOND-CLOSED)
  (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
  (map-set bond-contributions
    { bond-id: bond-id, contributor: tx-sender }
    { amount: (+ current-contribution amount) }
  )
  (map-set impact-bonds
    { bond-id: bond-id }
    (merge bond { funded-amount: new-funded })
  )
  (ok new-funded)
  )
)

;; Finalize a bond: if the producer has reached the target score
;; and the funding goal is met, distribute premiums to the producer.
;; Otherwise refunds are handled off-chain via bond-contributions map.
(define-public (finalize-impact-bond (bond-id uint))
  (let (
    (bond (unwrap! (map-get? impact-bonds { bond-id: bond-id }) ERR-NOT-FOUND))
    (producer-entry (unwrap! (map-get? producers { producer-id: (get producer-id bond) }) ERR-NOT-FOUND))
    (current-score (get impact-score producer-entry))
    (goal-met (and
                (>= current-score (get target-score bond))
                (>= (get funded-amount bond) (get funding-goal bond))
              ))
  )
  (asserts! (or (is-contract-owner) (is-eq tx-sender (get creator bond))) ERR-NOT-AUTHORIZED)
  (asserts! (get open bond) ERR-BOND-CLOSED)

  ;; Mark bond as closed
  (map-set impact-bonds
    { bond-id: bond-id }
    (merge bond { open: false, finalized: true })
  )

  (if goal-met
    (let (
      (payout (get funded-amount bond))
      (producer-owner (get owner producer-entry))
    )
    ;; Transfer funds to producer
    (try!
      (as-contract
        (stx-transfer? payout tx-sender producer-owner)
      )
    )
    ;; Update producer earnings and reward governance tokens
    (map-set producers
      { producer-id: (get producer-id bond) }
      (merge producer-entry
        { total-premiums-earned: (+ (get total-premiums-earned producer-entry) payout) }
      )
    )
    (mint-governance-tokens producer-owner u50)
    ;; Issue an impact receipt to bond creator as proof of impact
    (let (
      (receipt-id (var-get next-receipt-id))
    )
    (map-set impact-receipts
      { receipt-id: receipt-id }
      {
        consumer: (get creator bond),
        producer-id: (get producer-id bond),
        bond-id: bond-id,
        amount: payout,
        impact-score-at-time: current-score,
        issued-at: block-height
      }
    )
    (var-set next-receipt-id (+ receipt-id u1))
    (ok receipt-id)
    )
    )
    ;; Goal not met - bond funds remain; contributors may claim refunds
    (ok u0)
  )
  )
)

;; ============================================================
;; READ-ONLY FUNCTIONS
;; ============================================================

;; Get producer details by ID
(define-read-only (get-producer (producer-id uint))
  (map-get? producers { producer-id: producer-id })
)

;; Get producer ID for a given principal
(define-read-only (get-producer-id-by-owner (owner principal))
  (map-get? producer-by-principal { owner: owner })
)

;; Get validator details
(define-read-only (get-validator (validator-addr principal))
  (map-get? validators { validator: validator-addr })
)

;; Get impact bond details
(define-read-only (get-impact-bond (bond-id uint))
  (map-get? impact-bonds { bond-id: bond-id })
)

;; Get a contributor's stake in a bond
(define-read-only (get-bond-contribution (bond-id uint) (contributor principal))
  (map-get? bond-contributions { bond-id: bond-id, contributor: contributor })
)

;; Get an impact receipt
(define-read-only (get-impact-receipt (receipt-id uint))
  (map-get? impact-receipts { receipt-id: receipt-id })
)

;; Get governance token balance for a principal
(define-read-only (get-governance-balance (holder principal))
  (default-to u0 (get balance (map-get? governance-tokens { holder: holder })))
)

;; Get current pending votes for a producer
(define-read-only (get-pending-votes (producer-id uint))
  (map-get? pending-scores { producer-id: producer-id })
)

;; Get the current impact score for a producer
(define-read-only (get-impact-score (producer-id uint))
  (get-producer-score producer-id)
)
