;; Fractional Real Estate Investment Contract
;; Tokenized property ownership with rental yield distribution

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_AMOUNT (err u101))
(define-constant ERR_INSUFFICIENT_BALANCE (err u102))
(define-constant ERR_PROPERTY_NOT_FOUND (err u103))
(define-constant ERR_ALREADY_EXISTS (err u104))
(define-constant ERR_NOT_ENOUGH_TOKENS (err u105))
(define-constant ERR_INVALID_PERCENTAGE (err u106))
(define-constant ERR_NO_YIELD_AVAILABLE (err u107))
(define-constant ERR_TRANSFER_FAILED (err u108))
(define-constant ERR_PROPOSAL_EXPIRED (err u109))
(define-constant ERR_ALREADY_VOTED (err u110))

;; Data Variables
(define-data-var next-property-id uint u1)
(define-data-var next-proposal-id uint u1)
(define-data-var total-properties uint u0)

;; Data Maps
(define-map properties 
  { property-id: uint }
  {
    name: (string-ascii 100),
    location: (string-ascii 200),
    total-value: uint,
    total-tokens: uint,
    available-tokens: uint,
    rental-yield-rate: uint, ;; percentage * 100 (e.g., 5% = 500)
    created-at: uint,
    owner: principal
  }
)

(define-map property-ownership
  { property-id: uint, owner: principal }
  { tokens-owned: uint }
)

(define-map user-properties
  { owner: principal }
  { property-ids: (list 50 uint) }
)

(define-map accumulated-yields
  { property-id: uint, owner: principal }
  { yield-amount: uint, last-claim-block: uint }
)

(define-map property-yield-pool
  { property-id: uint }
  { total-yield: uint, yield-per-token: uint }
)

;; Enhanced Features - Governance and Insurance
(define-map property-votes
  { property-id: uint, proposal-id: uint, voter: principal }
  { vote: bool, voting-power: uint }
)

(define-map property-proposals
  { property-id: uint, proposal-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    yes-votes: uint,
    no-votes: uint,
    created-at: uint,
    expires-at: uint,
    executed: bool
  }
)

(define-map property-insurance
  { property-id: uint }
  { insurance-pool: uint, coverage-amount: uint }
)

;; Property Management Functions

;; Create a new property for fractional investment
(define-public (create-property 
  (name (string-ascii 100))
  (location (string-ascii 200))
  (total-value uint)
  (total-tokens uint)
  (rental-yield-rate uint))
  (let (
    (property-id (var-get next-property-id))
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (> total-value u0) ERR_INVALID_AMOUNT)
    (asserts! (> total-tokens u0) ERR_INVALID_AMOUNT)
    (asserts! (<= rental-yield-rate u10000) ERR_INVALID_PERCENTAGE) ;; Max 100%
    
    (map-set properties
      { property-id: property-id }
      {
        name: name,
        location: location,
        total-value: total-value,
        total-tokens: total-tokens,
        available-tokens: total-tokens,
        rental-yield-rate: rental-yield-rate,
        created-at: block-height,
        owner: tx-sender
      }
    )
    
    (map-set property-yield-pool
      { property-id: property-id }
      { total-yield: u0, yield-per-token: u0 }
    )
    
    (map-set property-insurance
      { property-id: property-id }
      { insurance-pool: u0, coverage-amount: u0 }
    )
    
    (var-set next-property-id (+ property-id u1))
    (var-set total-properties (+ (var-get total-properties) u1))
    
    (ok property-id)
  )
)

;; Purchase property tokens
(define-public (purchase-tokens (property-id uint) (token-amount uint))
  (let (
    (property-info (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
    (token-price (/ (get total-value property-info) (get total-tokens property-info)))
    (total-cost (* token-amount token-price))
    (current-ownership (default-to u0 (get tokens-owned (map-get? property-ownership { property-id: property-id, owner: tx-sender }))))
    (user-props (default-to (list) (get property-ids (map-get? user-properties { owner: tx-sender }))))
  )
    (asserts! (> token-amount u0) ERR_INVALID_AMOUNT)
    (asserts! (>= (get available-tokens property-info) token-amount) ERR_NOT_ENOUGH_TOKENS)
    (asserts! (>= (stx-get-balance tx-sender) total-cost) ERR_INSUFFICIENT_BALANCE)
    
    ;; Transfer STX to contract
    (try! (stx-transfer? total-cost tx-sender (as-contract tx-sender)))
    
    ;; Update property availability
    (map-set properties
      { property-id: property-id }
      (merge property-info { available-tokens: (- (get available-tokens property-info) token-amount) })
    )
    
    ;; Update user ownership
    (map-set property-ownership
      { property-id: property-id, owner: tx-sender }
      { tokens-owned: (+ current-ownership token-amount) }
    )
    
    ;; Add property to user's list if not already there
    (if (is-none (index-of user-props property-id))
      (map-set user-properties
        { owner: tx-sender }
        { property-ids: (unwrap! (as-max-len? (append user-props property-id) u50) ERR_INVALID_AMOUNT) }
      )
      true
    )
    
    ;; Initialize yield tracking
    (map-set accumulated-yields
      { property-id: property-id, owner: tx-sender }
      { yield-amount: u0, last-claim-block: block-height }
    )
    
    (ok token-amount)
  )
)

;; Distribute rental yield to a property
(define-public (distribute-yield (property-id uint) (yield-amount uint))
  (let (
    (property-info (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
    (yield-pool (default-to { total-yield: u0, yield-per-token: u0 } (map-get? property-yield-pool { property-id: property-id })))
    (total-distributed-tokens (- (get total-tokens property-info) (get available-tokens property-info)))
  )
    (asserts! (is-eq tx-sender (get owner property-info)) ERR_UNAUTHORIZED)
    (asserts! (> yield-amount u0) ERR_INVALID_AMOUNT)
    (asserts! (> total-distributed-tokens u0) ERR_NO_YIELD_AVAILABLE)
    
    ;; Transfer STX to contract for distribution
    (try! (stx-transfer? yield-amount tx-sender (as-contract tx-sender)))
    
    ;; Update yield pool
    (map-set property-yield-pool
      { property-id: property-id }
      {
        total-yield: (+ (get total-yield yield-pool) yield-amount),
        yield-per-token: (+ (get yield-per-token yield-pool) (/ yield-amount total-distributed-tokens))
      }
    )
    
    (ok yield-amount)
  )
)

;; Claim accumulated yield
(define-public (claim-yield (property-id uint))
  (let (
    (ownership (unwrap! (map-get? property-ownership { property-id: property-id, owner: tx-sender }) ERR_PROPERTY_NOT_FOUND))
    (yield-info (default-to { yield-amount: u0, last-claim-block: u0 } (map-get? accumulated-yields { property-id: property-id, owner: tx-sender })))
    (yield-pool (default-to { total-yield: u0, yield-per-token: u0 } (map-get? property-yield-pool { property-id: property-id })))
    (tokens-owned (get tokens-owned ownership))
    (claimable-yield (* tokens-owned (get yield-per-token yield-pool)))
  )
    (asserts! (> tokens-owned u0) ERR_UNAUTHORIZED)
    (asserts! (> claimable-yield u0) ERR_NO_YIELD_AVAILABLE)
    
    ;; Transfer yield to user
    (try! (as-contract (stx-transfer? claimable-yield tx-sender tx-sender)))
    
    ;; Reset accumulated yield
    (map-set accumulated-yields
      { property-id: property-id, owner: tx-sender }
      { yield-amount: u0, last-claim-block: block-height }
    )
    
    (ok claimable-yield)
  )
)

;; Transfer tokens between users
(define-public (transfer-tokens (property-id uint) (recipient principal) (token-amount uint))
  (let (
    (sender-ownership (unwrap! (map-get? property-ownership { property-id: property-id, owner: tx-sender }) ERR_PROPERTY_NOT_FOUND))
    (recipient-ownership (default-to { tokens-owned: u0 } (map-get? property-ownership { property-id: property-id, owner: recipient })))
    (sender-tokens (get tokens-owned sender-ownership))
    (recipient-props (default-to (list) (get property-ids (map-get? user-properties { owner: recipient }))))
  )
    (asserts! (>= sender-tokens token-amount) ERR_INSUFFICIENT_BALANCE)
    (asserts! (> token-amount u0) ERR_INVALID_AMOUNT)
    
    ;; Update sender ownership
    (map-set property-ownership
      { property-id: property-id, owner: tx-sender }
      { tokens-owned: (- sender-tokens token-amount) }
    )
    
    ;; Update recipient ownership
    (map-set property-ownership
      { property-id: property-id, owner: recipient }
      { tokens-owned: (+ (get tokens-owned recipient-ownership) token-amount) }
    )
    
    ;; Add property to recipient's list if not already there
    (if (is-none (index-of recipient-props property-id))
      (map-set user-properties
        { owner: recipient }
        { property-ids: (unwrap! (as-max-len? (append recipient-props property-id) u50) ERR_INVALID_AMOUNT) }
      )
      true
    )
    
    ;; Initialize yield tracking for recipient
    (map-set accumulated-yields
      { property-id: property-id, owner: recipient }
      { yield-amount: u0, last-claim-block: block-height }
    )
    
    (ok token-amount)
  )
)

;; Enhanced Governance Functions

;; Create a new proposal for property governance
(define-public (create-proposal 
  (property-id uint) 
  (title (string-ascii 100))
  (description (string-ascii 500))
  (expires-at uint))
  (let (
    (property-info (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
    (user-tokens (default-to u0 (get tokens-owned (map-get? property-ownership { property-id: property-id, owner: tx-sender }))))
    (proposal-id (var-get next-proposal-id))
  )
    (asserts! (> user-tokens u0) ERR_UNAUTHORIZED)
    (asserts! (> expires-at block-height) ERR_INVALID_AMOUNT)
    
    (map-set property-proposals
      { property-id: property-id, proposal-id: proposal-id }
      {
        title: title,
        description: description,
        yes-votes: u0,
        no-votes: u0,
        created-at: block-height,
        expires-at: expires-at,
        executed: false
      }
    )
    
    (var-set next-proposal-id (+ proposal-id u1))
    (ok proposal-id)
  )
)

;; Vote on a property proposal
(define-public (vote-on-proposal (property-id uint) (proposal-id uint) (vote bool))
  (let (
    (user-tokens (default-to u0 (get tokens-owned (map-get? property-ownership { property-id: property-id, owner: tx-sender }))))
    (proposal (unwrap! (map-get? property-proposals { property-id: property-id, proposal-id: proposal-id }) ERR_PROPERTY_NOT_FOUND))
    (existing-vote (map-get? property-votes { property-id: property-id, proposal-id: proposal-id, voter: tx-sender }))
  )
    (asserts! (> user-tokens u0) ERR_UNAUTHORIZED)
    (asserts! (< block-height (get expires-at proposal)) ERR_PROPOSAL_EXPIRED)
    (asserts! (is-none existing-vote) ERR_ALREADY_VOTED)
    
    ;; Record the vote
    (map-set property-votes
      { property-id: property-id, proposal-id: proposal-id, voter: tx-sender }
      { vote: vote, voting-power: user-tokens }
    )
    
    ;; Update proposal vote counts
    (map-set property-proposals
      { property-id: property-id, proposal-id: proposal-id }
      (if vote
        (merge proposal { yes-votes: (+ (get yes-votes proposal) user-tokens) })
        (merge proposal { no-votes: (+ (get no-votes proposal) user-tokens) })
      )
    )
    
    (ok vote)
  )
)

;; Add to insurance pool
(define-public (add-to-insurance-pool (property-id uint) (amount uint))
  (let (
    (property-info (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
    (insurance-info (default-to { insurance-pool: u0, coverage-amount: u0 } (map-get? property-insurance { property-id: property-id })))
  )
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    (map-set property-insurance
      { property-id: property-id }
      { 
        insurance-pool: (+ (get insurance-pool insurance-info) amount),
        coverage-amount: (+ (get coverage-amount insurance-info) amount)
      }
    )
    
    (ok amount)
  )
)

;; Read-only functions

;; Get property information
(define-read-only (get-property-info (property-id uint))
  (map-get? properties { property-id: property-id })
)

;; Get user's token ownership for a property
(define-read-only (get-user-tokens (property-id uint) (owner principal))
  (map-get? property-ownership { property-id: property-id, owner: owner })
)

;; Get user's properties
(define-read-only (get-user-properties (owner principal))
  (map-get? user-properties { owner: owner })
)

;; Get claimable yield for a user
(define-read-only (get-claimable-yield (property-id uint) (owner principal))
  (let (
    (ownership (map-get? property-ownership { property-id: property-id, owner: owner }))
    (yield-pool (map-get? property-yield-pool { property-id: property-id }))
  )
    (match ownership
      ownership-info (match yield-pool
        pool-info (* (get tokens-owned ownership-info) (get yield-per-token pool-info))
        u0
      )
      u0
    )
  )
)

;; Get property yield pool information
(define-read-only (get-property-yield-pool (property-id uint))
  (map-get? property-yield-pool { property-id: property-id })
)

;; Get proposal information
(define-read-only (get-proposal-info (property-id uint) (proposal-id uint))
  (map-get? property-proposals { property-id: property-id, proposal-id: proposal-id })
)

;; Get user's vote on a proposal
(define-read-only (get-user-vote (property-id uint) (proposal-id uint) (voter principal))
  (map-get? property-votes { property-id: property-id, proposal-id: proposal-id, voter: voter })
)

;; Get insurance pool information
(define-read-only (get-insurance-pool (property-id uint))
  (map-get? property-insurance { property-id: property-id })
)

;; Get total number of properties
(define-read-only (get-total-properties)
  (var-get total-properties)
)

;; Get next property ID
(define-read-only (get-next-property-id)
  (var-get next-property-id)
)

;; Get next proposal ID
(define-read-only (get-next-proposal-id)
  (var-get next-proposal-id)
)

;; Get contract owner
(define-read-only (get-contract-owner)
  CONTRACT_OWNER
)