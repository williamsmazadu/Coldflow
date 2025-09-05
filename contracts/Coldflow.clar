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
(define-constant err-escrow-not-found (err u113))
(define-constant err-escrow-already-exists (err u114))
(define-constant err-escrow-not-active (err u115))
(define-constant err-insufficient-escrow-balance (err u116))
(define-constant err-quality-conditions-not-met (err u117))
(define-constant err-escrow-expired (err u118))
(define-constant err-invalid-escrow-amount (err u119))
(define-constant err-reputation-not-found (err u120))
(define-constant err-invalid-reputation-score (err u121))
(define-constant err-insufficient-reputation (err u122))
(define-constant err-reputation-already-exists (err u123))
(define-constant max-temperature u8)
(define-constant min-temperature u2)
(define-constant freshness-decay-rate u10)
(define-constant blocks-per-hour u6)
(define-constant claim-processing-period (* u24 blocks-per-hour))
(define-constant max-claim-percentage u80)
(define-constant min-temperature-violations u3)
(define-constant escrow-duration (* u72 blocks-per-hour))
(define-constant quality-bonus-percentage u15)
(define-constant penalty-percentage u20)
(define-constant reputation-decay-rate u2)
(define-constant min-reputation-score u0)
(define-constant max-reputation-score u1000)
(define-constant initial-reputation-score u500)
(define-constant reputation-bonus-threshold u800)
(define-constant reputation-penalty-threshold u200)

;; data vars
(define-data-var next-product-id uint u1)
(define-data-var total-products uint u0)
(define-data-var contract-paused bool false)
(define-data-var next-claim-id uint u1)
(define-data-var total-insurance-pool uint u0)
(define-data-var next-escrow-id uint u1)
(define-data-var total-escrow-pool uint u0)
(define-data-var total-reputation-participants uint u0)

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

(define-map quality-escrows
  { escrow-id: uint }
  {
    product-id: uint,
    buyer: principal,
    seller: principal,
    escrow-amount: uint,
    quality-requirements: {
      min-freshness: uint,
      max-violations: uint,
      delivery-deadline: uint
    },
    created-at: uint,
    expires-at: uint,
    status: (string-ascii 20),
    released-amount: uint,
    penalty-amount: uint,
    bonus-amount: uint,
    final-freshness: uint,
    total-violations: uint
  }
)

(define-map escrow-arbitrators
  { arbitrator: principal }
  { authorized: bool }
)

(define-map reputation-profiles
  { participant: principal }
  {
    current-score: uint,
    total-products-handled: uint,
    successful-deliveries: uint,
    temperature-violations: uint,
    insurance-claims-filed: uint,
    escrow-transactions: uint,
    last-updated: uint,
    participant-type: (string-ascii 20),
    registration-block: uint,
    total-quality-score: uint,
    streak-count: uint
  }
)

(define-map reputation-history
  { participant: principal, entry-id: uint }
  {
    previous-score: uint,
    new-score: uint,
    score-change: int,
    change-reason: (string-ascii 50),
    product-id: (optional uint),
    recorded-at: uint,
    freshness-score: (optional uint)
  }
)

(define-map participant-entry-count
  { participant: principal }
  { count: uint }
)

(define-map reputation-rewards
  { participant: principal }
  {
    total-earned: uint,
    last-reward-block: uint,
    bonus-multiplier: uint,
    accumulated-streaks: uint
  }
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

(define-public (create-quality-escrow (product-id uint) (seller principal) (min-freshness uint) (max-violations uint) (delivery-hours uint))
  (let
    (
      (product (unwrap! (map-get? products { product-id: product-id }) err-not-found))
      (escrow-id (var-get next-escrow-id))
      (current-block stacks-block-height)
      (delivery-deadline (+ current-block (* delivery-hours blocks-per-hour)))
      (expires-at (+ current-block escrow-duration))
    )
    (asserts! (not (var-get contract-paused)) (err u999))
    (asserts! (is-eq (get owner product) seller) err-unauthorized)
    (asserts! (get is-active product) err-not-found)
    (asserts! (> min-freshness u0) err-invalid-escrow-amount)
    (asserts! (<= max-violations u10) err-invalid-escrow-amount)
    
    (map-set quality-escrows
      { escrow-id: escrow-id }
      {
        product-id: product-id,
        buyer: tx-sender,
        seller: seller,
        escrow-amount: u0,
        quality-requirements: {
          min-freshness: min-freshness,
          max-violations: max-violations,
          delivery-deadline: delivery-deadline
        },
        created-at: current-block,
        expires-at: expires-at,
        status: "pending",
        released-amount: u0,
        penalty-amount: u0,
        bonus-amount: u0,
        final-freshness: u0,
        total-violations: u0
      }
    )
    
    (var-set next-escrow-id (+ escrow-id u1))
    (ok escrow-id)
  )
)

(define-public (fund-escrow (escrow-id uint) (amount uint))
  (let
    (
      (escrow (unwrap! (map-get? quality-escrows { escrow-id: escrow-id }) err-escrow-not-found))
      (current-block stacks-block-height)
    )
    (asserts! (not (var-get contract-paused)) (err u999))
    (asserts! (is-eq tx-sender (get buyer escrow)) err-unauthorized)
    (asserts! (is-eq (get status escrow) "pending") err-escrow-not-active)
    (asserts! (> amount u0) err-invalid-escrow-amount)
    (asserts! (< current-block (get expires-at escrow)) err-escrow-expired)
    
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set total-escrow-pool (+ (var-get total-escrow-pool) amount))
    
    (map-set quality-escrows
      { escrow-id: escrow-id }
      (merge escrow { 
        escrow-amount: (+ (get escrow-amount escrow) amount),
        status: "active"
      })
    )
    (ok amount)
  )
)

(define-public (evaluate-escrow-conditions (escrow-id uint))
  (let
    (
      (escrow (unwrap! (map-get? quality-escrows { escrow-id: escrow-id }) err-escrow-not-found))
      (product-id (get product-id escrow))
      (insurance-data (default-to { premium-paid: u0, coverage-amount: u0, has-active-claim: false, temperature-violation-count: u0 } 
                                  (map-get? product-insurance { product-id: product-id })))
      (current-freshness (unwrap! (get-current-freshness product-id) err-not-found))
      (current-block stacks-block-height)
      (requirements (get quality-requirements escrow))
      (violations (get temperature-violation-count insurance-data))
      (freshness-met (>= current-freshness (get min-freshness requirements)))
      (violations-met (<= violations (get max-violations requirements)))
      (deadline-met (<= current-block (get delivery-deadline requirements)))
      (conditions-met (and freshness-met violations-met deadline-met))
      (exceptional-quality (and (>= current-freshness u90) (is-eq violations u0)))
      (base-amount (get escrow-amount escrow))
      (bonus-amount (if exceptional-quality (/ (* base-amount quality-bonus-percentage) u100) u0))
      (penalty-amount (if (not conditions-met) (/ (* base-amount penalty-percentage) u100) u0))
      (release-amount (if conditions-met (+ base-amount bonus-amount) (- base-amount penalty-amount)))
    )
    (asserts! (not (var-get contract-paused)) (err u999))
    (asserts! (is-eq (get status escrow) "active") err-escrow-not-active)
    (asserts! (> base-amount u0) err-insufficient-escrow-balance)
    
    (begin
      (if conditions-met
        (try! (as-contract (stx-transfer? release-amount tx-sender (get seller escrow))))
        (begin
          (and 
            (if (> (- base-amount penalty-amount) u0)
              (is-ok (as-contract (stx-transfer? (- base-amount penalty-amount) tx-sender (get seller escrow))))
              true
            )
            (if (> penalty-amount u0)
              (is-ok (as-contract (stx-transfer? penalty-amount tx-sender (get buyer escrow))))
              true
            )
          )
          true
        )
      )
      (var-set total-escrow-pool (- (var-get total-escrow-pool) base-amount))
    )
    
    (map-set quality-escrows
      { escrow-id: escrow-id }
      (merge escrow {
        status: (if conditions-met "completed" "failed"),
        released-amount: release-amount,
        penalty-amount: penalty-amount,
        bonus-amount: bonus-amount,
        final-freshness: current-freshness,
        total-violations: violations
      })
    )
    (ok release-amount)
  )
)

(define-public (authorize-escrow-arbitrator (arbitrator principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set escrow-arbitrators { arbitrator: arbitrator } { authorized: true }))
  )
)

(define-public (arbitrate-escrow-dispute (escrow-id uint) (decision (string-ascii 20)) (release-percentage uint))
  (let
    (
      (escrow (unwrap! (map-get? quality-escrows { escrow-id: escrow-id }) err-escrow-not-found))
      (base-amount (get escrow-amount escrow))
      (seller-amount (/ (* base-amount release-percentage) u100))
      (buyer-refund (- base-amount seller-amount))
    )
    (asserts! (not (var-get contract-paused)) (err u999))
    (asserts! (or (is-eq tx-sender contract-owner) (is-authorized-escrow-arbitrator tx-sender)) err-unauthorized)
    (asserts! (is-eq (get status escrow) "active") err-escrow-not-active)
    (asserts! (<= release-percentage u100) err-invalid-escrow-amount)
    (asserts! (> base-amount u0) err-insufficient-escrow-balance)
    
    (and 
      (if (> seller-amount u0)
        (is-ok (as-contract (stx-transfer? seller-amount tx-sender (get seller escrow))))
        true
      )
      (if (> buyer-refund u0)
        (is-ok (as-contract (stx-transfer? buyer-refund tx-sender (get buyer escrow))))
        true
      )
    )
    
    (var-set total-escrow-pool (- (var-get total-escrow-pool) base-amount))
    
    (map-set quality-escrows
      { escrow-id: escrow-id }
      (merge escrow {
        status: decision,
        released-amount: seller-amount,
        penalty-amount: buyer-refund
      })
    )
    (ok seller-amount)
  )
)

(define-public (register-reputation-participant (participant-type (string-ascii 20)))
  (let
    (
      (current-block stacks-block-height)
      (existing-profile (map-get? reputation-profiles { participant: tx-sender }))
    )
    (asserts! (not (var-get contract-paused)) (err u999))
    (asserts! (is-none existing-profile) err-reputation-already-exists)
    (asserts! (or (is-eq participant-type "producer") (is-eq participant-type "transporter") (is-eq participant-type "retailer")) err-invalid-reputation-score)
    
    (map-set reputation-profiles
      { participant: tx-sender }
      {
        current-score: initial-reputation-score,
        total-products-handled: u0,
        successful-deliveries: u0,
        temperature-violations: u0,
        insurance-claims-filed: u0,
        escrow-transactions: u0,
        last-updated: current-block,
        participant-type: participant-type,
        registration-block: current-block,
        total-quality-score: u0,
        streak-count: u0
      }
    )
    
    (map-set participant-entry-count { participant: tx-sender } { count: u0 })
    (map-set reputation-rewards 
      { participant: tx-sender } 
      { total-earned: u0, last-reward-block: current-block, bonus-multiplier: u100, accumulated-streaks: u0 }
    )
    
    (var-set total-reputation-participants (+ (var-get total-reputation-participants) u1))
    (ok initial-reputation-score)
  )
)

(define-public (update-reputation-on-product-creation (product-id uint))
  (let
    (
      (profile (unwrap! (map-get? reputation-profiles { participant: tx-sender }) err-reputation-not-found))
      (current-block stacks-block-height)
      (score-change 5)
      (new-score (min max-reputation-score (+ (get current-score profile) (to-uint score-change))))
    )
    (asserts! (not (var-get contract-paused)) (err u999))
    
    (try! (record-reputation-change tx-sender score-change "product_created" (some product-id) none))
    
    (map-set reputation-profiles
      { participant: tx-sender }
      (merge profile {
        current-score: new-score,
        total-products-handled: (+ (get total-products-handled profile) u1),
        last-updated: current-block
      })
    )
    (ok new-score)
  )
)

(define-public (update-reputation-on-temperature-violation (participant principal) (product-id uint))
  (let
    (
      (profile (unwrap! (map-get? reputation-profiles { participant: participant }) err-reputation-not-found))
      (current-block stacks-block-height)
      (score-change -10)
      (new-score (max min-reputation-score (+ (get current-score profile) (to-uint score-change))))
    )
    (asserts! (not (var-get contract-paused)) (err u999))
    (asserts! (or (is-eq tx-sender contract-owner) (is-authorized-monitor tx-sender)) err-unauthorized)
    
    (try! (record-reputation-change participant score-change "temperature_violation" (some product-id) none))
    
    (map-set reputation-profiles
      { participant: participant }
      (merge profile {
        current-score: new-score,
        temperature-violations: (+ (get temperature-violations profile) u1),
        last-updated: current-block,
        streak-count: u0
      })
    )
    (ok new-score)
  )
)

(define-public (update-reputation-on-successful-delivery (participant principal) (product-id uint) (freshness-score uint))
  (let
    (
      (profile (unwrap! (map-get? reputation-profiles { participant: participant }) err-reputation-not-found))
      (current-block stacks-block-height)
      (base-bonus (if (>= freshness-score u80) u15 (if (>= freshness-score u60) u10 u5)))
      (streak-bonus (if (> (get streak-count profile) u4) u5 u0))
      (total-bonus (+ base-bonus streak-bonus))
      (new-score (min max-reputation-score (+ (get current-score profile) total-bonus)))
      (new-streak (+ (get streak-count profile) u1))
    )
    (asserts! (not (var-get contract-paused)) (err u999))
    (asserts! (or (is-eq tx-sender contract-owner) (is-authorized-monitor tx-sender) (is-eq tx-sender participant)) err-unauthorized)
    
    (try! (record-reputation-change participant (to-int total-bonus) "successful_delivery" (some product-id) (some freshness-score)))
    
    (map-set reputation-profiles
      { participant: participant }
      (merge profile {
        current-score: new-score,
        successful-deliveries: (+ (get successful-deliveries profile) u1),
        total-quality-score: (+ (get total-quality-score profile) freshness-score),
        last-updated: current-block,
        streak-count: new-streak
      })
    )
    
    (if (>= new-score reputation-bonus-threshold)
      (begin
        (try! (award-reputation-bonus participant))
        true
      )
      true
    )
    
    (ok new-score)
  )
)

(define-public (update-reputation-on-insurance-claim (participant principal) (product-id uint))
  (let
    (
      (profile (unwrap! (map-get? reputation-profiles { participant: participant }) err-reputation-not-found))
      (current-block stacks-block-height)
      (score-change -25)
      (new-score (max min-reputation-score (+ (get current-score profile) (to-uint score-change))))
    )
    (asserts! (not (var-get contract-paused)) (err u999))
    (asserts! (or (is-eq tx-sender contract-owner) (is-authorized-insurance-processor tx-sender)) err-unauthorized)
    
    (try! (record-reputation-change participant score-change "insurance_claim" (some product-id) none))
    
    (map-set reputation-profiles
      { participant: participant }
      (merge profile {
        current-score: new-score,
        insurance-claims-filed: (+ (get insurance-claims-filed profile) u1),
        last-updated: current-block,
        streak-count: u0
      })
    )
    (ok new-score)
  )
)

(define-public (update-reputation-on-escrow-completion (buyer principal) (seller principal) (conditions-met bool))
  (let
    (
      (buyer-profile (unwrap! (map-get? reputation-profiles { participant: buyer }) err-reputation-not-found))
      (seller-profile (unwrap! (map-get? reputation-profiles { participant: seller }) err-reputation-not-found))
      (current-block stacks-block-height)
      (buyer-change (if conditions-met 10 -5))
      (seller-change (if conditions-met 15 -20))
      (buyer-new-score (if conditions-met
        (min max-reputation-score (+ (get current-score buyer-profile) (to-uint buyer-change)))
        (max min-reputation-score (+ (get current-score buyer-profile) (to-uint buyer-change)))))
      (seller-new-score (if conditions-met
        (min max-reputation-score (+ (get current-score seller-profile) (to-uint seller-change)))
        (max min-reputation-score (+ (get current-score seller-profile) (to-uint seller-change)))))
    )
    (asserts! (not (var-get contract-paused)) (err u999))
    (asserts! (or (is-eq tx-sender contract-owner) (is-authorized-escrow-arbitrator tx-sender)) err-unauthorized)
    
    (try! (record-reputation-change buyer buyer-change "escrow_completion" none none))
    (try! (record-reputation-change seller seller-change "escrow_completion" none none))
    
    (map-set reputation-profiles
      { participant: buyer }
      (merge buyer-profile {
        current-score: buyer-new-score,
        escrow-transactions: (+ (get escrow-transactions buyer-profile) u1),
        last-updated: current-block
      })
    )
    
    (map-set reputation-profiles
      { participant: seller }
      (merge seller-profile {
        current-score: seller-new-score,
        escrow-transactions: (+ (get escrow-transactions seller-profile) u1),
        last-updated: current-block,
        streak-count: (if conditions-met (+ (get streak-count seller-profile) u1) u0)
      })
    )
    
    (ok { buyer-score: buyer-new-score, seller-score: seller-new-score })
  )
)

(define-public (award-reputation-bonus (participant principal))
  (let
    (
      (profile (unwrap! (map-get? reputation-profiles { participant: participant }) err-reputation-not-found))
      (rewards (default-to { total-earned: u0, last-reward-block: u0, bonus-multiplier: u100, accumulated-streaks: u0 } 
                           (map-get? reputation-rewards { participant: participant })))
      (current-block stacks-block-height)
      (blocks-since-last (- current-block (get last-reward-block rewards)))
      (bonus-amount (/ (* (get current-score profile) (get bonus-multiplier rewards)) u10000))
    )
    (asserts! (not (var-get contract-paused)) (err u999))
    (asserts! (>= (get current-score profile) reputation-bonus-threshold) err-insufficient-reputation)
    (asserts! (> blocks-since-last (* u24 blocks-per-hour)) (err u999))
    (asserts! (> bonus-amount u0) (err u999))
    
    (try! (ft-mint? freshness-token bonus-amount participant))
    
    (map-set reputation-rewards
      { participant: participant }
      {
        total-earned: (+ (get total-earned rewards) bonus-amount),
        last-reward-block: current-block,
        bonus-multiplier: (+ (get bonus-multiplier rewards) u10),
        accumulated-streaks: (+ (get accumulated-streaks rewards) (get streak-count profile))
      }
    )
    (ok bonus-amount)
  )
)

(define-public (decay-reputation-scores)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (not (var-get contract-paused)) (err u999))
    (ok true)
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
    next-claim-id: (var-get next-claim-id),
    total-escrow-pool: (var-get total-escrow-pool),
    next-escrow-id: (var-get next-escrow-id),
    total-reputation-participants: (var-get total-reputation-participants)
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

(define-read-only (get-quality-escrow (escrow-id uint))
  (map-get? quality-escrows { escrow-id: escrow-id })
)

(define-read-only (is-authorized-escrow-arbitrator (arbitrator principal))
  (default-to false (get authorized (map-get? escrow-arbitrators { arbitrator: arbitrator })))
)

(define-read-only (calculate-escrow-outcome (escrow-id uint))
  (let
    (
      (escrow (unwrap! (map-get? quality-escrows { escrow-id: escrow-id }) err-escrow-not-found))
      (product-id (get product-id escrow))
      (insurance-data (default-to { premium-paid: u0, coverage-amount: u0, has-active-claim: false, temperature-violation-count: u0 } 
                                  (map-get? product-insurance { product-id: product-id })))
      (current-freshness (unwrap! (get-current-freshness product-id) err-not-found))
      (current-block stacks-block-height)
      (requirements (get quality-requirements escrow))
      (violations (get temperature-violation-count insurance-data))
      (freshness-met (>= current-freshness (get min-freshness requirements)))
      (violations-met (<= violations (get max-violations requirements)))
      (deadline-met (<= current-block (get delivery-deadline requirements)))
      (conditions-met (and freshness-met violations-met deadline-met))
      (exceptional-quality (and (>= current-freshness u90) (is-eq violations u0)))
      (base-amount (get escrow-amount escrow))
      (bonus-amount (if exceptional-quality (/ (* base-amount quality-bonus-percentage) u100) u0))
      (penalty-amount (if (not conditions-met) (/ (* base-amount penalty-percentage) u100) u0))
    )
    (ok {
      conditions-met: conditions-met,
      freshness-met: freshness-met,
      violations-met: violations-met,
      deadline-met: deadline-met,
      exceptional-quality: exceptional-quality,
      current-freshness: current-freshness,
      violation-count: violations,
      potential-bonus: bonus-amount,
      potential-penalty: penalty-amount,
      estimated-payout: (if conditions-met (+ base-amount bonus-amount) (- base-amount penalty-amount))
    })
  )
)

(define-read-only (get-reputation-profile (participant principal))
  (map-get? reputation-profiles { participant: participant })
)

(define-read-only (get-reputation-history (participant principal) (entry-id uint))
  (map-get? reputation-history { participant: participant, entry-id: entry-id })
)

(define-read-only (get-participant-entry-count (participant principal))
  (default-to { count: u0 } (map-get? participant-entry-count { participant: participant }))
)

(define-read-only (get-reputation-rewards (participant principal))
  (map-get? reputation-rewards { participant: participant })
)

(define-read-only (calculate-reputation-tier (participant principal))
  (let
    (
      (profile (unwrap! (map-get? reputation-profiles { participant: participant }) err-reputation-not-found))
      (score (get current-score profile))
      (tier (if (>= score u900) "platinum"
              (if (>= score u750) "gold"
                (if (>= score u600) "silver"
                  (if (>= score u400) "bronze"
                    "basic")))))
    )
    (ok {
      tier: tier,
      score: score,
      next-tier-threshold: (if (is-eq tier "platinum") u1000
                            (if (is-eq tier "gold") u900
                              (if (is-eq tier "silver") u750
                                (if (is-eq tier "bronze") u600
                                  u400)))),
      bonus-eligible: (>= score reputation-bonus-threshold)
    })
  )
)

(define-read-only (get-participant-rankings (limit uint))
  (ok {
    total-participants: (var-get total-reputation-participants),
    query-limit: limit
  })
)

(define-read-only (calculate-trust-score (participant principal))
  (let
    (
      (profile (unwrap! (map-get? reputation-profiles { participant: participant }) err-reputation-not-found))
      (total-handled (get total-products-handled profile))
      (successful-rate (if (> total-handled u0) 
                        (/ (* (get successful-deliveries profile) u100) total-handled) 
                        u0))
      (violation-rate (if (> total-handled u0) 
                       (/ (* (get temperature-violations profile) u100) total-handled) 
                       u0))
      (claim-rate (if (> total-handled u0) 
                   (/ (* (get insurance-claims-filed profile) u100) total-handled) 
                   u0))
      (avg-quality (if (> (get successful-deliveries profile) u0)
                    (/ (get total-quality-score profile) (get successful-deliveries profile))
                    u0))
    )
    (ok {
      participant: participant,
      current-score: (get current-score profile),
      successful-delivery-rate: successful-rate,
      temperature-violation-rate: violation-rate,
      insurance-claim-rate: claim-rate,
      average-quality-score: avg-quality,
      current-streak: (get streak-count profile),
      total-products: total-handled,
      participant-type: (get participant-type profile)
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

(define-private (max (a uint) (b uint))
  (if (>= a b) a b)
)

(define-private (record-reputation-change (participant principal) (score-change int) (reason (string-ascii 50)) (product-id (optional uint)) (freshness-score (optional uint)))
  (let
    (
      (entry-count-data (default-to { count: u0 } (map-get? participant-entry-count { participant: participant })))
      (new-entry-id (+ (get count entry-count-data) u1))
      (current-block stacks-block-height)
      (profile (unwrap! (map-get? reputation-profiles { participant: participant }) err-reputation-not-found))
      (previous-score (get current-score profile))
      (new-score (if (>= score-change 0)
                  (min max-reputation-score (+ previous-score (to-uint score-change)))
                  (max min-reputation-score (+ previous-score (to-uint score-change)))))
    )
    
    (map-set reputation-history
      { participant: participant, entry-id: new-entry-id }
      {
        previous-score: previous-score,
        new-score: new-score,
        score-change: score-change,
        change-reason: reason,
        product-id: product-id,
        recorded-at: current-block,
        freshness-score: freshness-score
      }
    )
    
    (map-set participant-entry-count { participant: participant } { count: new-entry-id })
    (ok new-entry-id)
  )
)


