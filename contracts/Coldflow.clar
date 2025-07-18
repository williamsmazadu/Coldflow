;; title: Coldflow
;; version: 1.0.0
;; summary: Cold Chain Monitoring - Smart contract-based freshness tokenization
;; description: Track and tokenize product freshness in cold chain logistics

;; traits
(define-trait freshness-token-trait
  (
    (get-freshness (uint) (response uint uint))
    (is-expired (uint) (response bool uint))
  )
)

;; token definitions
(define-fungible-token freshness-token)

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-expired (err u103))
(define-constant err-invalid-temperature (err u104))
(define-constant err-unauthorized (err u105))
(define-constant err-insufficient-balance (err u106))
(define-constant err-claim-exists (err u107))
(define-constant err-claim-not-found (err u108))
(define-constant err-invalid-claim-amount (err u109))
(define-constant err-claim-expired (err u110))
(define-constant err-insufficient-insurance-balance (err u111))
(define-constant err-claim-already-processed (err u112))
(define-constant max-temperature u8)
(define-constant min-temperature u2)
(define-constant freshness-decay-rate u10)
(define-constant blocks-per-hour u6)
(define-constant claim-processing-period (* u24 blocks-per-hour))
(define-constant max-claim-percentage u80)
(define-constant min-temperature-violations u3)

;; data vars
(define-data-var next-product-id uint u1)
(define-data-var total-products uint u0)
(define-data-var contract-paused bool false)
(define-data-var next-claim-id uint u1)
(define-data-var total-insurance-pool uint u0)

;; data maps
(define-map products
  { product-id: uint }
  {
    owner: principal,
    name: (string-ascii 50),
    origin: (string-ascii 50),
    created-at: uint,
    expiry-blocks: uint,
    initial-freshness: uint,
    current-temperature: int,
    last-updated: uint,
    is-active: bool
  }
)

(define-map temperature-logs
  { product-id: uint, log-id: uint }
  {
    temperature: int,
    recorded-at: uint,
    recorder: principal
  }
)

(define-map product-log-count
  { product-id: uint }
  { count: uint }
)

(define-map authorized-monitors
  { monitor: principal }
  { authorized: bool }
)

(define-map freshness-tokens
  { product-id: uint }
  {
    token-amount: uint,
    last-mint: uint,
    total-minted: uint
  }
)

(define-map insurance-claims
  { claim-id: uint }
  {
    product-id: uint,
    claimant: principal,
    claim-amount: uint,
    claim-reason: (string-ascii 100),
    temperature-violations: uint,
    freshness-at-claim: uint,
    filed-at: uint,
    processing-deadline: uint,
    status: (string-ascii 20),
    approved-amount: uint,
    processed-at: uint,
    processor: (optional principal)
  }
)

(define-map product-insurance
  { product-id: uint }
  {
    premium-paid: uint,
    coverage-amount: uint,
    has-active-claim: bool,
    temperature-violation-count: uint
  }
)

(define-map insurance-processors
  { processor: principal }
  { authorized: bool }
)

;; public functions
(define-public (create-product (name (string-ascii 50)) (origin (string-ascii 50)) (expiry-hours uint))
  (let
    (
      (product-id (var-get next-product-id))
      (current-block stacks-block-height)
      (expiry-blocks (* expiry-hours blocks-per-hour))
    )
    (asserts! (not (var-get contract-paused)) (err u999))
    (map-set products
      { product-id: product-id }
      {
        owner: tx-sender,
        name: name,
        origin: origin,
        created-at: current-block,
        expiry-blocks: expiry-blocks,
        initial-freshness: u100,
        current-temperature: 2,
        last-updated: current-block,
        is-active: true
      }
    )
    (map-set product-log-count { product-id: product-id } { count: u0 })
    (map-set freshness-tokens { product-id: product-id } { token-amount: u0, last-mint: current-block, total-minted: u0 })
    (map-set product-insurance { product-id: product-id } { premium-paid: u0, coverage-amount: u0, has-active-claim: false, temperature-violation-count: u0 })
    (var-set next-product-id (+ product-id u1))
    (var-set total-products (+ (var-get total-products) u1))
    (ok product-id)
  )
)

(define-public (authorize-monitor (monitor principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set authorized-monitors { monitor: monitor } { authorized: true }))
  )
)

(define-public (revoke-monitor (monitor principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set authorized-monitors { monitor: monitor } { authorized: false }))
  )
)

(define-public (record-temperature (product-id uint) (temperature int))
  (let
    (
      (product (unwrap! (map-get? products { product-id: product-id }) err-not-found))
      (log-count-data (default-to { count: u0 } (map-get? product-log-count { product-id: product-id })))
      (new-log-id (+ (get count log-count-data) u1))
      (current-block stacks-block-height)
    )
    (asserts! (not (var-get contract-paused)) (err u999))
    (asserts! (or (is-eq tx-sender (get owner product)) (is-authorized-monitor tx-sender)) err-unauthorized)
    (asserts! (get is-active product) err-not-found)
    
    (let
      (
        (insurance-data (default-to { premium-paid: u0, coverage-amount: u0, has-active-claim: false, temperature-violation-count: u0 } 
                                    (map-get? product-insurance { product-id: product-id })))
        (is-violation (or (< temperature 0) (> temperature 8)))
        (new-violation-count (if is-violation (+ (get temperature-violation-count insurance-data) u1) (get temperature-violation-count insurance-data)))
      )
      (map-set products
        { product-id: product-id }
        (merge product { current-temperature: temperature, last-updated: current-block })
      )
      
      (map-set temperature-logs
        { product-id: product-id, log-id: new-log-id }
        { temperature: temperature, recorded-at: current-block, recorder: tx-sender }
      )
      
      (map-set product-log-count { product-id: product-id } { count: new-log-id })
      (map-set product-insurance { product-id: product-id } (merge insurance-data { temperature-violation-count: new-violation-count }))
      (ok true)
    )
  )
)

(define-public (mint-freshness-tokens (product-id uint))
  (let
    (
      (product (unwrap! (map-get? products { product-id: product-id }) err-not-found))
      (freshness-score (unwrap! (get-current-freshness product-id) err-not-found))
      (token-data (default-to { token-amount: u0, last-mint: u0, total-minted: u0 } 
                              (map-get? freshness-tokens { product-id: product-id })))
      (current-block stacks-block-height)
      (mint-amount (/ freshness-score u10))
    )
    (asserts! (not (var-get contract-paused)) (err u999))
    (asserts! (is-eq tx-sender (get owner product)) err-unauthorized)
    (asserts! (get is-active product) err-not-found)
    (asserts! (> freshness-score u50) err-expired)
    (asserts! (> mint-amount u0) err-expired)
    
    (try! (ft-mint? freshness-token mint-amount tx-sender))
    
    (map-set freshness-tokens
      { product-id: product-id }
      {
        token-amount: (+ (get token-amount token-data) mint-amount),
        last-mint: current-block,
        total-minted: (+ (get total-minted token-data) mint-amount)
      }
    )
    (ok mint-amount)
  )
)

(define-public (transfer-freshness-tokens (amount uint) (recipient principal))
  (begin
    (asserts! (not (var-get contract-paused)) (err u999))
    ;; (asserts! (>= (unwrap! (ft-get-balance freshness-token tx-sender) err-insufficient-balance) amount) err-insufficient-balance)
    (ft-transfer? freshness-token amount tx-sender recipient)
  )
)

(define-public (deactivate-product (product-id uint))
  (let
    (
      (product (unwrap! (map-get? products { product-id: product-id }) err-not-found))
    )
    (asserts! (not (var-get contract-paused)) (err u999))
    (asserts! (is-eq tx-sender (get owner product)) err-unauthorized)
    (ok (map-set products
      { product-id: product-id }
      (merge product { is-active: false })
    ))
  )
)

(define-public (toggle-contract-pause)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (var-set contract-paused (not (var-get contract-paused))))
  )
)

(define-public (purchase-insurance (product-id uint) (coverage-amount uint))
  (let
    (
      (product (unwrap! (map-get? products { product-id: product-id }) err-not-found))
      (premium-amount (/ (* coverage-amount u5) u100))
      (insurance-data (default-to { premium-paid: u0, coverage-amount: u0, has-active-claim: false, temperature-violation-count: u0 } 
                                  (map-get? product-insurance { product-id: product-id })))
    )
    (asserts! (not (var-get contract-paused)) (err u999))
    (asserts! (is-eq tx-sender (get owner product)) err-unauthorized)
    (asserts! (get is-active product) err-not-found)
    (asserts! (> coverage-amount u0) err-invalid-claim-amount)
    (asserts! (not (get has-active-claim insurance-data)) err-claim-exists)
    
    (try! (stx-transfer? premium-amount tx-sender (as-contract tx-sender)))
    (var-set total-insurance-pool (+ (var-get total-insurance-pool) premium-amount))
    
    (map-set product-insurance 
      { product-id: product-id } 
      (merge insurance-data { premium-paid: premium-amount, coverage-amount: coverage-amount })
    )
    (ok premium-amount)
  )
)

(define-public (file-insurance-claim (product-id uint) (claim-amount uint) (claim-reason (string-ascii 100)))
  (let
    (
      (product (unwrap! (map-get? products { product-id: product-id }) err-not-found))
      (insurance-data (unwrap! (map-get? product-insurance { product-id: product-id }) err-not-found))
      (freshness-score (unwrap! (get-current-freshness product-id) err-not-found))
      (claim-id (var-get next-claim-id))
      (current-block stacks-block-height)
      (processing-deadline (+ current-block claim-processing-period))
    )
    (asserts! (not (var-get contract-paused)) (err u999))
    (asserts! (is-eq tx-sender (get owner product)) err-unauthorized)
    (asserts! (> (get coverage-amount insurance-data) u0) err-not-found)
    (asserts! (not (get has-active-claim insurance-data)) err-claim-exists)
    (asserts! (> claim-amount u0) err-invalid-claim-amount)
    (asserts! (<= claim-amount (get coverage-amount insurance-data)) err-invalid-claim-amount)
    (asserts! (>= (get temperature-violation-count insurance-data) min-temperature-violations) err-unauthorized)
    
    (map-set insurance-claims
      { claim-id: claim-id }
      {
        product-id: product-id,
        claimant: tx-sender,
        claim-amount: claim-amount,
        claim-reason: claim-reason,
        temperature-violations: (get temperature-violation-count insurance-data),
        freshness-at-claim: freshness-score,
        filed-at: current-block,
        processing-deadline: processing-deadline,
        status: "pending",
        approved-amount: u0,
        processed-at: u0,
        processor: none
      }
    )
    
    (map-set product-insurance 
      { product-id: product-id } 
      (merge insurance-data { has-active-claim: true })
    )
    
    (var-set next-claim-id (+ claim-id u1))
    (ok claim-id)
  )
)

(define-public (authorize-insurance-processor (processor principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set insurance-processors { processor: processor } { authorized: true }))
  )
)

(define-public (process-insurance-claim (claim-id uint) (decision (string-ascii 20)) (approved-amount uint))
  (let
    (
      (claim (unwrap! (map-get? insurance-claims { claim-id: claim-id }) err-claim-not-found))
      (product-id (get product-id claim))
      (insurance-data (unwrap! (map-get? product-insurance { product-id: product-id }) err-not-found))
      (current-block stacks-block-height)
      (is-approved (is-eq decision "approved"))
      (payout-amount (if is-approved approved-amount u0))
    )
    (asserts! (not (var-get contract-paused)) (err u999))
    (asserts! (or (is-eq tx-sender contract-owner) (is-authorized-insurance-processor tx-sender)) err-unauthorized)
    (asserts! (is-eq (get status claim) "pending") err-claim-already-processed)
    (asserts! (<= approved-amount (get claim-amount claim)) err-invalid-claim-amount)
    (asserts! (<= payout-amount (var-get total-insurance-pool)) err-insufficient-insurance-balance)
    
    (if is-approved
      (begin
        (try! (as-contract (stx-transfer? payout-amount tx-sender (get claimant claim))))
        (var-set total-insurance-pool (- (var-get total-insurance-pool) payout-amount))
        true
      )
      true
    )
    
    (map-set insurance-claims
      { claim-id: claim-id }
      (merge claim {
        status: decision,
        approved-amount: payout-amount,
        processed-at: current-block,
        processor: (some tx-sender)
      })
    )
    
    (map-set product-insurance 
      { product-id: product-id } 
      (merge insurance-data { has-active-claim: false })
    )
    
    (ok payout-amount)
  )
)

(define-public (contribute-to-insurance-pool (amount uint))
  (begin
    (asserts! (not (var-get contract-paused)) (err u999))
    (asserts! (> amount u0) err-invalid-claim-amount)
    
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set total-insurance-pool (+ (var-get total-insurance-pool) amount))
    (ok amount)
  )
)

;; read only functions
(define-read-only (get-product (product-id uint))
  (map-get? products { product-id: product-id })
)

(define-read-only (get-current-freshness (product-id uint))
  (let
    (
      (product (unwrap! (map-get? products { product-id: product-id }) err-not-found))
      (current-block stacks-block-height)
      (blocks-elapsed (- current-block (get created-at product)))
      (temperature-penalty (calculate-temperature-penalty (get current-temperature product)))
      (time-decay (min u100 (/ (* blocks-elapsed freshness-decay-rate) (get expiry-blocks product))))
      (freshness-loss (+ time-decay temperature-penalty))
      (current-freshness (if (> freshness-loss u100) u0 (- u100 freshness-loss)))
    )
    (ok current-freshness)
  )
)

(define-read-only (is-product-expired (product-id uint))
  (let
    (
      (product (unwrap! (map-get? products { product-id: product-id }) err-not-found))
      (current-block stacks-block-height)
      (expiry-block (+ (get created-at product) (get expiry-blocks product)))
    )
    (ok (or (>= current-block expiry-block) (<= (unwrap! (get-current-freshness product-id) err-not-found) u10)))
  )
)

(define-read-only (get-temperature-log (product-id uint) (log-id uint))
  (map-get? temperature-logs { product-id: product-id, log-id: log-id })
)

(define-read-only (get-product-log-count (product-id uint))
  (default-to { count: u0 } (map-get? product-log-count { product-id: product-id }))
)

(define-read-only (is-authorized-monitor (monitor principal))
  (default-to false (get authorized (map-get? authorized-monitors { monitor: monitor })))
)

(define-read-only (get-freshness-token-data (product-id uint))
  (map-get? freshness-tokens { product-id: product-id })
)

(define-read-only (get-token-balance (account principal))
  (ft-get-balance freshness-token account)
)

(define-read-only (get-total-supply)
  (ft-get-supply freshness-token)
)

(define-read-only (get-contract-info)
  {
    total-products: (var-get total-products),
    next-product-id: (var-get next-product-id),
    contract-paused: (var-get contract-paused),
    owner: contract-owner,
    total-insurance-pool: (var-get total-insurance-pool),
    next-claim-id: (var-get next-claim-id)
  }
)

(define-read-only (get-insurance-claim (claim-id uint))
  (map-get? insurance-claims { claim-id: claim-id })
)

(define-read-only (get-product-insurance (product-id uint))
  (map-get? product-insurance { product-id: product-id })
)

(define-read-only (is-authorized-insurance-processor (processor principal))
  (default-to false (get authorized (map-get? insurance-processors { processor: processor })))
)

(define-read-only (calculate-claim-eligibility (product-id uint))
  (let
    (
      (product (unwrap! (map-get? products { product-id: product-id }) err-not-found))
      (insurance-data (unwrap! (map-get? product-insurance { product-id: product-id }) err-not-found))
      (freshness-score (unwrap! (get-current-freshness product-id) err-not-found))
      (violation-count (get temperature-violation-count insurance-data))
      (coverage-amount (get coverage-amount insurance-data))
    )
    (ok {
      eligible: (and (> coverage-amount u0) (>= violation-count min-temperature-violations) (not (get has-active-claim insurance-data))),
      max-claim: (/ (* coverage-amount max-claim-percentage) u100),
      violation-count: violation-count,
      freshness-score: freshness-score,
      min-violations-required: min-temperature-violations
    })
  )
)

;; private functions
(define-private (calculate-temperature-penalty (temperature int))
  (if (and (>= temperature 0) (<= temperature 4))
    u0
    (if (and (> temperature 4) (<= temperature 8))
      u20
      u50
    )
  )
)

(define-private (min (a uint) (b uint))
  (if (<= a b) a b)
)