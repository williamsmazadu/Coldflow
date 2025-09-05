;; Cold Chain Analytics Dashboard
;; Provides comprehensive analytics and reporting for cold chain supply operations

(define-constant err-not-found (err u404))
(define-constant err-unauthorized (err u403))
(define-constant err-invalid-input (err u400))
(define-constant contract-owner tx-sender)

;; Daily supply chain metrics
(define-map daily-metrics
  { year: uint, month: uint, day: uint }
  {
    total-products-created: uint,
    products-expired: uint,
    average-freshness: uint,
    temperature-violations: uint,
    insurance-claims: uint,
    successful-deliveries: uint,
    total-token-mints: uint,
    supply-chain-efficiency: uint
  }
)

;; Producer performance tracking
(define-map producer-analytics
  { producer: principal, period: uint }
  {
    products-created: uint,
    average-freshness-maintained: uint,
    violation-rate: uint,
    token-rewards-earned: uint,
    quality-rating: uint,
    delivery-success-rate: uint
  }
)

;; Temperature zone analytics
(define-map temperature-zone-stats
  { zone-type: (string-ascii 20) }
  {
    total-readings: uint,
    violation-count: uint,
    average-duration: uint,
    worst-violation-temp: int,
    products-affected: uint,
    recovery-success-rate: uint
  }
)

;; Product category insights
(define-map category-analytics
  { category: (string-ascii 50) }
  {
    total-products: uint,
    average-shelf-life: uint,
    spoilage-rate: uint,
    premium-recoveries: uint,
    most-common-violations: (string-ascii 100),
    recommended-improvements: (string-ascii 200)
  }
)

;; Real-time dashboard summary
(define-data-var current-period uint u1)
(define-data-var total-system-efficiency uint u0)
(define-data-var alert-threshold uint u75)
(define-data-var monitoring-active bool true)

;; Record daily supply chain metrics
(define-public (record-daily-metrics (year uint) (month uint) (day uint) 
                                    (products-created uint) (expired-count uint) 
                                    (avg-freshness uint) (violations uint))
  (let 
    (
      (current-metrics (default-to 
        { total-products-created: u0, products-expired: u0, average-freshness: u0,
          temperature-violations: u0, insurance-claims: u0, successful-deliveries: u0,
          total-token-mints: u0, supply-chain-efficiency: u0 }
        (map-get? daily-metrics { year: year, month: month, day: day })))
      (efficiency-score (if (> products-created u0) 
                          (/ (* (- products-created expired-count) u100) products-created) 
                          u100))
    )
    
    (asserts! (var-get monitoring-active) err-unauthorized)
    (asserts! (>= avg-freshness u0) err-invalid-input)
    
    (map-set daily-metrics
      { year: year, month: month, day: day }
      (merge current-metrics {
        total-products-created: (+ (get total-products-created current-metrics) products-created),
        products-expired: (+ (get products-expired current-metrics) expired-count),
        average-freshness: (if (> (+ (get total-products-created current-metrics) products-created) u0)
                             (/ (+ (* (get average-freshness current-metrics) (get total-products-created current-metrics))
                                   (* avg-freshness products-created))
                                (+ (get total-products-created current-metrics) products-created))
                             avg-freshness),
        temperature-violations: (+ (get temperature-violations current-metrics) violations),
        supply-chain-efficiency: efficiency-score
      })
    )
    
    (var-set total-system-efficiency efficiency-score)
    (ok efficiency-score)
  )
)

;; Track producer performance
(define-public (update-producer-analytics (producer principal) (products-count uint) 
                                         (freshness-score uint) (violations uint) (tokens-earned uint))
  (let 
    (
      (period (var-get current-period))
      (current-data (default-to 
        { products-created: u0, average-freshness-maintained: u0, violation-rate: u0,
          token-rewards-earned: u0, quality-rating: u0, delivery-success-rate: u0 }
        (map-get? producer-analytics { producer: producer, period: period })))
      (new-products (+ (get products-created current-data) products-count))
      (violation-rate (if (> new-products u0) (/ (* violations u100) new-products) u0))
      (quality-rating (if (> new-products u0) 
                        (/ (+ (* (get average-freshness-maintained current-data) (get products-created current-data))
                              (* freshness-score products-count))
                           new-products)
                        freshness-score))
    )
    
    (asserts! (var-get monitoring-active) err-unauthorized)
    
    (map-set producer-analytics
      { producer: producer, period: period }
      {
        products-created: new-products,
        average-freshness-maintained: quality-rating,
        violation-rate: violation-rate,
        token-rewards-earned: (+ (get token-rewards-earned current-data) tokens-earned),
        quality-rating: quality-rating,
        delivery-success-rate: (if (> violation-rate u20) u60 u95)
      }
    )
    
    (ok quality-rating)
  )
)

;; Record temperature zone analytics
(define-public (record-temperature-zone-event (zone-type (string-ascii 20)) (is-violation bool) 
                                             (temperature int) (duration uint) (products-affected uint))
  (let 
    (
      (current-stats (default-to 
        { total-readings: u0, violation-count: u0, average-duration: u0,
          worst-violation-temp: 0, products-affected: u0, recovery-success-rate: u0 }
        (map-get? temperature-zone-stats { zone-type: zone-type })))
      (new-readings (+ (get total-readings current-stats) u1))
      (new-violations (if is-violation (+ (get violation-count current-stats) u1) (get violation-count current-stats)))
      (recovery-rate (if (> new-violations u0) 
                       (/ (* (- new-readings new-violations) u100) new-readings) 
                       u100))
    )
    
    (asserts! (var-get monitoring-active) err-unauthorized)
    
    (map-set temperature-zone-stats
      { zone-type: zone-type }
      {
        total-readings: new-readings,
        violation-count: new-violations,
        average-duration: (if (> new-readings u0)
                           (/ (+ (* (get average-duration current-stats) (get total-readings current-stats))
                                 duration)
                              new-readings)
                           duration),
        worst-violation-temp: (if is-violation 
                               (if (or (> temperature (get worst-violation-temp current-stats)) 
                                       (is-eq (get worst-violation-temp current-stats) 0))
                                 temperature 
                                 (get worst-violation-temp current-stats))
                               (get worst-violation-temp current-stats)),
        products-affected: (+ (get products-affected current-stats) products-affected),
        recovery-success-rate: recovery-rate
      }
    )
    
    (ok recovery-rate)
  )
)

;; Update product category insights
(define-public (update-category-analytics (category (string-ascii 50)) (shelf-life uint) 
                                        (spoiled bool) (violation-type (string-ascii 100)))
  (let 
    (
      (current-data (default-to 
        { total-products: u0, average-shelf-life: u0, spoilage-rate: u0,
          premium-recoveries: u0, most-common-violations: "",
          recommended-improvements: "" }
        (map-get? category-analytics { category: category })))
      (new-total (+ (get total-products current-data) u1))
      (spoilage-count (if spoiled (+ (* (get spoilage-rate current-data) (get total-products current-data)) u100) 
                                 (* (get spoilage-rate current-data) (get total-products current-data))))
      (new-spoilage-rate (/ spoilage-count new-total))
    )
    
    (asserts! (var-get monitoring-active) err-unauthorized)
    
    (map-set category-analytics
      { category: category }
      {
        total-products: new-total,
        average-shelf-life: (/ (+ (* (get average-shelf-life current-data) (get total-products current-data))
                                  shelf-life)
                               new-total),
        spoilage-rate: new-spoilage-rate,
        premium-recoveries: (get premium-recoveries current-data),
        most-common-violations: violation-type,
        recommended-improvements: (if (> new-spoilage-rate u30) 
                                   "Improve temperature control and handling procedures"
                                   "Maintain current quality standards")
      }
    )
    
    (ok new-spoilage-rate)
  )
)

;; Generate supply chain health score
(define-public (calculate-supply-chain-health-score)
  (let 
    (
      (system-efficiency (var-get total-system-efficiency))
      (health-score (if (>= system-efficiency u90) u5
                      (if (>= system-efficiency u75) u4
                        (if (>= system-efficiency u60) u3
                          (if (>= system-efficiency u40) u2 u1)))))
    )
    
    (asserts! (var-get monitoring-active) err-unauthorized)
    (ok health-score)
  )
)

;; Administrative functions
(define-public (update-period (new-period uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (var-set current-period new-period)
    (ok new-period)
  )
)

(define-public (set-alert-threshold (threshold uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (asserts! (<= threshold u100) err-invalid-input)
    (var-set alert-threshold threshold)
    (ok threshold)
  )
)

(define-public (toggle-monitoring (active bool))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (var-set monitoring-active active)
    (ok active)
  )
)

;; Read-only functions for dashboard queries
(define-read-only (get-daily-metrics (year uint) (month uint) (day uint))
  (map-get? daily-metrics { year: year, month: month, day: day })
)

(define-read-only (get-producer-performance (producer principal) (period uint))
  (map-get? producer-analytics { producer: producer, period: period })
)

(define-read-only (get-temperature-zone-stats (zone-type (string-ascii 20)))
  (map-get? temperature-zone-stats { zone-type: zone-type })
)

(define-read-only (get-category-insights (category (string-ascii 50)))
  (map-get? category-analytics { category: category })
)

(define-read-only (get-dashboard-summary)
  {
    current-period: (var-get current-period),
    system-efficiency: (var-get total-system-efficiency),
    alert-threshold: (var-get alert-threshold),
    monitoring-status: (var-get monitoring-active),
    health-score: (if (>= (var-get total-system-efficiency) u90) u5
                    (if (>= (var-get total-system-efficiency) u75) u4
                      (if (>= (var-get total-system-efficiency) u60) u3
                        (if (>= (var-get total-system-efficiency) u40) u2 u1))))
  }
)

;; Generate insights and recommendations
(define-read-only (get-optimization-recommendations (producer principal))
  (let 
    (
      (performance (map-get? producer-analytics { producer: producer, period: (var-get current-period) }))
    )
    (match performance
      data (let 
        (
          (violation-rate (get violation-rate data))
          (quality-rating (get quality-rating data))
        )
        (ok {
          producer: producer,
          violation-rate: violation-rate,
          quality-rating: quality-rating,
          recommendation: (if (> violation-rate u25) 
                           "Focus on temperature control improvements"
                           (if (< quality-rating u70)
                             "Enhance handling procedures and staff training"
                             "Maintain excellent standards - consider premium certifications")),
          priority-level: (if (> violation-rate u40) "HIGH" 
                           (if (< quality-rating u60) "MEDIUM" "LOW"))
        })
      )
      err-not-found
    )
  )
)
