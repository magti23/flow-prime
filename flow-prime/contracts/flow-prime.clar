;; FlowPrime - Next-Generation Prediction Market Protocol
;; A comprehensive DeFi protocol for multi-dimensional outcome betting with dynamic liquidity optimization

;; Error Constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-AMOUNT (err u101))
(define-constant ERR-MARKET-NOT-FOUND (err u102))
(define-constant ERR-POSITION-NOT-FOUND (err u103))
(define-constant ERR-MARKET-CLOSED (err u104))
(define-constant ERR-INSUFFICIENT-BALANCE (err u105))
(define-constant ERR-INVALID-OUTCOME (err u106))
(define-constant ERR-PREDICTION-EXPIRED (err u107))
(define-constant ERR-ORACLE-NOT-VERIFIED (err u108))
(define-constant ERR-INVALID-CONFIDENCE (err u109))
(define-constant ERR-SLIPPAGE-EXCEEDED (err u110))
(define-constant ERR-REPUTATION-TOO-LOW (err u111))
(define-constant ERR-BATCH-SIZE-EXCEEDED (err u112))
(define-constant ERR-YIELD-VAULT-LOCKED (err u113))
(define-constant ERR-CROSS-CHAIN-FAILURE (err u114))
(define-constant ERR-MARKET-NOT-RESOLVED (err u115))
(define-constant ERR-ALREADY-RESOLVED (err u116))

;; Contract Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant MAX-OUTCOME-RANGE u1000000)
(define-constant MIN-PREDICTION-AMOUNT u100)
(define-constant BATCH-PROCESSING-LIMIT u50)
(define-constant BASE-FEE-RATE u300) ;; 3%
(define-constant GOVERNANCE-THRESHOLD u1000000)
(define-constant REPUTATION-SCALING-FACTOR u10000)
(define-constant PRIME-MINT-RATE u100) ;; 1 PRIME per 100 FLOW staked
(define-constant YIELD-BASE-RATE u500) ;; 5% base yield

;; Data Variables
(define-data-var contract-active bool true)
(define-data-var next-market-id uint u1)
(define-data-var next-position-id uint u1)
(define-data-var total-flow-supply uint u0)
(define-data-var total-prime-minted uint u0)
(define-data-var global-liquidity-pool uint u0)
(define-data-var oracle-aggregation-threshold uint u3)
(define-data-var yield-optimization-rate uint u500) ;; 5%
(define-data-var governance-proposal-count uint u0)
(define-data-var cross-chain-bridge-active bool true)

;; Market Structure
(define-map markets
  { market-id: uint }
  {
    creator: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    outcome-range-min: uint,
    outcome-range-max: uint,
    expiration-block: uint,
    total-liquidity: uint,
    is-active: bool,
    oracle-feeds: (list 5 principal),
    confidence-interval: uint,
    market-sentiment: uint,
    resolution-value: (optional uint),
    yield-multiplier: uint
  }
)

;; Prediction Positions
(define-map positions
  { position-id: uint }
  {
    owner: principal,
    market-id: uint,
    predicted-outcome: uint,
    amount-staked: uint,
    confidence-level: uint,
    creation-block: uint,
    prime-tokens-minted: uint,
    yield-accumulated: uint,
    stop-loss-trigger: (optional uint),
    is-active: bool
  }
)

;; User Balances and Reputation
(define-map user-flow-balances { user: principal } { balance: uint })
(define-map user-prime-balances { user: principal } { balance: uint })
(define-map user-reputation-scores
  { user: principal }
  {
    accuracy-score: uint,
    total-predictions: uint,
    successful-predictions: uint,
    governance-power: uint,
    fee-discount: uint,
    yield-multiplier: uint
  }
)

;; Liquidity Provision
(define-map liquidity-providers
  { provider: principal, market-id: uint }
  {
    amount-provided: uint,
    share-percentage: uint,
    rewards-earned: uint,
    entry-block: uint,
    volatility-bonus: uint
  }
)

;; Oracle Data Feeds
(define-map oracle-feeds
  { oracle: principal, market-id: uint }
  {
    data-value: uint,
    timestamp: uint,
    confidence-score: uint,
    verification-status: bool,
    cross-chain-source: (optional (string-ascii 50))
  }
)

;; Yield Optimization Vaults
(define-map yield-vaults
  { vault-id: uint }
  {
    owner: principal,
    total-deposited: uint,
    current-yield: uint,
    auto-compound: bool,
    risk-level: uint,
    lock-period: uint
  }
)

;; Governance Proposals
(define-map governance-proposals
  { proposal-id: uint }
  {
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    votes-for: uint,
    votes-against: uint,
    execution-block: uint,
    is-executed: bool
  }
)

;; Helper Functions

(define-private (calculate-prime-mint (stake-amount uint) (confidence uint))
  (/ (* stake-amount confidence) (* PRIME-MINT-RATE u100))
)

(define-private (calculate-liquidity-share (amount uint) (total-liquidity uint))
  (if (is-eq total-liquidity u0)
    u10000 ;; 100% if first provider
    (/ (* amount u10000) total-liquidity)
  )
)

(define-private (calculate-yield (stake-amount uint) (blocks-elapsed uint) (reputation-multiplier uint))
  (let
    (
      (base-yield (/ (* stake-amount YIELD-BASE-RATE blocks-elapsed) (* u10000 u144))) ;; Daily yield
      (reputation-bonus (/ (* base-yield reputation-multiplier) u10000))
    )
    (+ base-yield reputation-bonus)
  )
)

(define-private (get-user-reputation-multiplier (user principal))
  (match (map-get? user-reputation-scores { user: user })
    reputation (get yield-multiplier reputation)
    u10000 ;; Default multiplier
  )
)

;; Token Transfer Functions

(define-private (transfer-flow (sender principal) (recipient principal) (amount uint))
  (let
    (
      (sender-balance (default-to u0 (get balance (map-get? user-flow-balances { user: sender }))))
      (recipient-balance (default-to u0 (get balance (map-get? user-flow-balances { user: recipient }))))
    )
    (asserts! (>= sender-balance amount) ERR-INSUFFICIENT-BALANCE)
    (map-set user-flow-balances { user: sender } { balance: (- sender-balance amount) })
    (map-set user-flow-balances { user: recipient } { balance: (+ recipient-balance amount) })
    (ok amount)
  )
)

(define-private (mint-prime-tokens (recipient principal) (amount uint))
  (let
    (
      (current-balance (default-to u0 (get balance (map-get? user-prime-balances { user: recipient }))))
    )
    (map-set user-prime-balances { user: recipient } { balance: (+ current-balance amount) })
    (var-set total-prime-minted (+ (var-get total-prime-minted) amount))
    (ok amount)
  )
)

;; Administrative Functions

(define-public (set-contract-status (active bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set contract-active active)
    (ok true)
  )
)

(define-public (update-oracle-threshold (new-threshold uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> new-threshold u0) ERR-INVALID-AMOUNT)
    (var-set oracle-aggregation-threshold new-threshold)
    (ok true)
  )
)

(define-public (emergency-pause-market (market-id uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (match (map-get? markets { market-id: market-id })
      market-data (begin
        (map-set markets
          { market-id: market-id }
          (merge market-data { is-active: false })
        )
        (ok true)
      )
      ERR-MARKET-NOT-FOUND
    )
  )
)

;; Core Market Functions

(define-public (create-prediction-market 
  (title (string-ascii 100))
  (description (string-ascii 500))
  (outcome-min uint)
  (outcome-max uint)
  (duration-blocks uint)
  (initial-liquidity uint)
  (oracle-list (list 5 principal))
)
  (let 
    (
      (market-id (var-get next-market-id))
      (expiration (+ block-height duration-blocks))
    )
    (asserts! (var-get contract-active) ERR-NOT-AUTHORIZED)
    (asserts! (>= initial-liquidity MIN-PREDICTION-AMOUNT) ERR-INVALID-AMOUNT)
    (asserts! (< outcome-min outcome-max) ERR-INVALID-OUTCOME)
    (asserts! (> duration-blocks u144) ERR-PREDICTION-EXPIRED) ;; At least 24 hours
    
    ;; Transfer initial liquidity
    (unwrap! (transfer-flow tx-sender (as-contract tx-sender) initial-liquidity) ERR-INSUFFICIENT-BALANCE)
    
    ;; Create market
    (map-set markets
      { market-id: market-id }
      {
        creator: tx-sender,
        title: title,
        description: description,
        outcome-range-min: outcome-min,
        outcome-range-max: outcome-max,
        expiration-block: expiration,
        total-liquidity: initial-liquidity,
        is-active: true,
        oracle-feeds: oracle-list,
        confidence-interval: u500,
        market-sentiment: u500,
        resolution-value: none,
        yield-multiplier: u1000
      }
    )
    
    (var-set next-market-id (+ market-id u1))
    (var-set global-liquidity-pool (+ (var-get global-liquidity-pool) initial-liquidity))
    
    (ok market-id)
  )
)

(define-public (place-prediction 
  (market-id uint)
  (predicted-outcome uint)
  (stake-amount uint)
  (confidence uint)
  (stop-loss-value (optional uint))
)
  (let
    (
      (position-id (var-get next-position-id))
      (prime-tokens (calculate-prime-mint stake-amount confidence))
      (user-balance (default-to u0 (get balance (map-get? user-flow-balances { user: tx-sender }))))
    )
    (asserts! (var-get contract-active) ERR-NOT-AUTHORIZED)
    (asserts! (>= stake-amount MIN-PREDICTION-AMOUNT) ERR-INVALID-AMOUNT)
    (asserts! (>= user-balance stake-amount) ERR-INSUFFICIENT-BALANCE)
    (asserts! (and (>= confidence u100) (<= confidence u1000)) ERR-INVALID-CONFIDENCE)
    
    (match (map-get? markets { market-id: market-id })
      market-data (begin
        (asserts! (get is-active market-data) ERR-MARKET-CLOSED)
        (asserts! (< block-height (get expiration-block market-data)) ERR-PREDICTION-EXPIRED)
        (asserts! (and 
          (>= predicted-outcome (get outcome-range-min market-data))
          (<= predicted-outcome (get outcome-range-max market-data))
        ) ERR-INVALID-OUTCOME)
        
        ;; Transfer stake
        (unwrap! (transfer-flow tx-sender (as-contract tx-sender) stake-amount) ERR-INSUFFICIENT-BALANCE)
        
        ;; Create position
        (map-set positions
          { position-id: position-id }
          {
            owner: tx-sender,
            market-id: market-id,
            predicted-outcome: predicted-outcome,
            amount-staked: stake-amount,
            confidence-level: confidence,
            creation-block: block-height,
            prime-tokens-minted: prime-tokens,
            yield-accumulated: u0,
            stop-loss-trigger: stop-loss-value,
            is-active: true
          }
        )
        
        ;; Mint PRIME tokens
        (unwrap! (mint-prime-tokens tx-sender prime-tokens) ERR-INVALID-AMOUNT)
        
        ;; Update market liquidity
        (map-set markets
          { market-id: market-id }
          (merge market-data { 
            total-liquidity: (+ (get total-liquidity market-data) stake-amount)
          })
        )
        
        (var-set next-position-id (+ position-id u1))
        (ok position-id)
      )
      ERR-MARKET-NOT-FOUND
    )
  )
)

(define-public (provide-liquidity (market-id uint) (amount uint))
  (let
    (
      (market-data (unwrap! (map-get? markets { market-id: market-id }) ERR-MARKET-NOT-FOUND))
      (current-liquidity (get total-liquidity market-data))
      (share-percentage (calculate-liquidity-share amount current-liquidity))
    )
    (asserts! (var-get contract-active) ERR-NOT-AUTHORIZED)
    (asserts! (>= amount MIN-PREDICTION-AMOUNT) ERR-INVALID-AMOUNT)
    (asserts! (get is-active market-data) ERR-MARKET-CLOSED)
    
    ;; Transfer liquidity
    (unwrap! (transfer-flow tx-sender (as-contract tx-sender) amount) ERR-INSUFFICIENT-BALANCE)
    
    ;; Update liquidity provider
    (map-set liquidity-providers
      { provider: tx-sender, market-id: market-id }
      {
        amount-provided: amount,
        share-percentage: share-percentage,
        rewards-earned: u0,
        entry-block: block-height,
        volatility-bonus: u0
      }
    )
    
    ;; Update market liquidity
    (map-set markets
      { market-id: market-id }
      (merge market-data { total-liquidity: (+ current-liquidity amount) })
    )
    
    (ok share-percentage)
  )
)

(define-public (resolve-market (market-id uint) (final-outcome uint))
  (let
    (
      (market-data (unwrap! (map-get? markets { market-id: market-id }) ERR-MARKET-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (>= block-height (get expiration-block market-data)) ERR-PREDICTION-EXPIRED)
    (asserts! (is-none (get resolution-value market-data)) ERR-ALREADY-RESOLVED)
    (asserts! (and
      (>= final-outcome (get outcome-range-min market-data))
      (<= final-outcome (get outcome-range-max market-data))
    ) ERR-INVALID-OUTCOME)
    
    ;; Update market with resolution
    (map-set markets
      { market-id: market-id }
      (merge market-data { 
        resolution-value: (some final-outcome),
        is-active: false
      })
    )
    
    (ok final-outcome)
  )
)

(define-public (claim-winnings (position-id uint))
  (let
    (
      (position-data (unwrap! (map-get? positions { position-id: position-id }) ERR-POSITION-NOT-FOUND))
      (market-data (unwrap! (map-get? markets { market-id: (get market-id position-data) }) ERR-MARKET-NOT-FOUND))
      (resolution-value (unwrap! (get resolution-value market-data) ERR-MARKET-NOT-RESOLVED))
      (stake-amount (get amount-staked position-data))
      (predicted-outcome (get predicted-outcome position-data))
      (accuracy-bonus (if (is-eq predicted-outcome resolution-value) u2000 u0)) ;; 20% bonus for exact match
      (reputation-multiplier (get-user-reputation-multiplier (get owner position-data)))
      (blocks-elapsed (- block-height (get creation-block position-data)))
      (yield-earned (calculate-yield stake-amount blocks-elapsed reputation-multiplier))
      (total-payout (+ stake-amount accuracy-bonus yield-earned))
    )
    (asserts! (is-eq tx-sender (get owner position-data)) ERR-NOT-AUTHORIZED)
    (asserts! (get is-active position-data) ERR-POSITION-NOT-FOUND)
    
    ;; Transfer winnings
    (unwrap! (transfer-flow (as-contract tx-sender) tx-sender total-payout) ERR-INSUFFICIENT-BALANCE)
    
    ;; Mark position as inactive
    (map-set positions
      { position-id: position-id }
      (merge position-data { 
        is-active: false,
        yield-accumulated: yield-earned
      })
    )
    
    ;; Update user reputation if prediction was accurate
    (if (> accuracy-bonus u0)
      (unwrap! (update-user-reputation tx-sender true) ERR-INVALID-AMOUNT)
      (unwrap! (update-user-reputation tx-sender false) ERR-INVALID-AMOUNT)
    )
    
    (ok total-payout)
  )
)

(define-private (update-user-reputation (user principal) (successful bool))
  (let
    (
      (current-rep (default-to 
        { accuracy-score: u5000, total-predictions: u0, successful-predictions: u0, 
          governance-power: u0, fee-discount: u0, yield-multiplier: u10000 }
        (map-get? user-reputation-scores { user: user })
      ))
      (new-total (+ (get total-predictions current-rep) u1))
      (new-successful (if successful 
        (+ (get successful-predictions current-rep) u1)
        (get successful-predictions current-rep)
      ))
      (new-accuracy (if (> new-total u0) (/ (* new-successful u10000) new-total) u0))
    )
    (map-set user-reputation-scores
      { user: user }
      (merge current-rep {
        total-predictions: new-total,
        successful-predictions: new-successful,
        accuracy-score: new-accuracy,
        yield-multiplier: (+ u10000 (/ new-accuracy u2)) ;; Bonus yield for accurate predictors
      })
    )
    (ok new-accuracy)
  )
)

;; Read-only functions

(define-read-only (get-market-info (market-id uint))
  (map-get? markets { market-id: market-id })
)

(define-read-only (get-position-info (position-id uint))
  (map-get? positions { position-id: position-id })
)

(define-read-only (get-user-flow-balance (user principal))
  (default-to u0 (get balance (map-get? user-flow-balances { user: user })))
)

(define-read-only (get-user-prime-balance (user principal))
  (default-to u0 (get balance (map-get? user-prime-balances { user: user })))
)

(define-read-only (get-user-reputation (user principal))
  (map-get? user-reputation-scores { user: user })
)

(define-read-only (get-contract-stats)
  {
    active: (var-get contract-active),
    total-markets: (- (var-get next-market-id) u1),
    total-positions: (- (var-get next-position-id) u1),
    total-prime-supply: (var-get total-prime-minted),
    global-liquidity: (var-get global-liquidity-pool)
  }
)

;; Initialization - Fund initial user with test tokens
(map-set user-flow-balances { user: CONTRACT-OWNER } { balance: u1000000 })