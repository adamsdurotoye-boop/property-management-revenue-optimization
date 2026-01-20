(define-constant err-invalid-amount (err u100))
(define-constant err-unauthorized (err u101))
(define-constant err-property-not-found (err u102))

(define-data-var property-counter uint u0)

(define-map properties
  { property-id: uint }
  {
    manager: principal,
    property-name: (string-ascii 50),
    base-rent: uint,
    total-revenue: uint,
    optimization-level: uint
  }
)

(define-map rent-analysis
  { property-id: uint, analysis-id: uint }
  {
    analysis-date: uint,
    market-rate: uint,
    current-rent: uint,
    optimization-potential: uint
  }
)

(define-map ancillary-revenue
  { property-id: uint, revenue-id: uint }
  {
    revenue-type: (string-ascii 30),
    monthly-amount: uint,
    implementation-status: (string-ascii 20)
  }
)

(define-map fee-optimization
  { property-id: uint, fee-id: uint }
  {
    fee-type: (string-ascii 40),
    current-fee: uint,
    optimized-fee: uint,
    collection-rate: uint
  }
)

(define-map collection-tracking
  { property-id: uint, period-id: uint }
  {
    period-date: uint,
    amount-collected: uint,
    amount-outstanding: uint,
    collection-percentage: uint
  }
)

(define-public (register-property
  (property-name (string-ascii 50))
  (base-rent uint))
  (let ((property-id (var-get property-counter)))
    (asserts! (> base-rent u0) err-invalid-amount)
    (map-set properties
      { property-id: property-id }
      {
        manager: tx-sender,
        property-name: property-name,
        base-rent: base-rent,
        total-revenue: base-rent,
        optimization-level: u1
      }
    )
    (var-set property-counter (+ property-id u1))
    (ok property-id)
  )
)

(define-public (analyze-rent
  (property-id uint)
  (analysis-id uint)
  (market-rate uint)
  (optimization-pct uint))
  (let ((property (map-get? properties { property-id: property-id })))
    (asserts! (is-some property) err-property-not-found)
    (asserts! (is-eq tx-sender (get manager (unwrap-panic property))) err-unauthorized)
    (map-set rent-analysis
      { property-id: property-id, analysis-id: analysis-id }
      {
        analysis-date: burn-block-height,
        market-rate: market-rate,
        current-rent: (get base-rent (unwrap-panic property)),
        optimization-potential: optimization-pct
      }
    )
    (ok true)
  )
)

(define-public (add-ancillary-revenue
  (property-id uint)
  (revenue-id uint)
  (revenue-type (string-ascii 30))
  (amount uint))
  (let ((property (map-get? properties { property-id: property-id })))
    (asserts! (is-some property) err-property-not-found)
    (asserts! (is-eq tx-sender (get manager (unwrap-panic property))) err-unauthorized)
    (map-set ancillary-revenue
      { property-id: property-id, revenue-id: revenue-id }
      {
        revenue-type: revenue-type,
        monthly-amount: amount,
        implementation-status: "active"
      }
    )
    (map-set properties
      { property-id: property-id }
      (merge (unwrap-panic property) { total-revenue: (+ (get total-revenue (unwrap-panic property)) amount) })
    )
    (ok true)
  )
)

(define-public (optimize-fees
  (property-id uint)
  (fee-id uint)
  (fee-type (string-ascii 40))
  (current uint)
  (optimized uint))
  (let ((property (map-get? properties { property-id: property-id })))
    (asserts! (is-some property) err-property-not-found)
    (asserts! (is-eq tx-sender (get manager (unwrap-panic property))) err-unauthorized)
    (map-set fee-optimization
      { property-id: property-id, fee-id: fee-id }
      {
        fee-type: fee-type,
        current-fee: current,
        optimized-fee: optimized,
        collection-rate: u0
      }
    )
    (ok true)
  )
)

(define-public (track-collection
  (property-id uint)
  (period-id uint)
  (period-date uint)
  (collected uint)
  (outstanding uint))
  (let ((property (map-get? properties { property-id: property-id })))
    (asserts! (is-some property) err-property-not-found)
    (asserts! (is-eq tx-sender (get manager (unwrap-panic property))) err-unauthorized)
    (let ((total (+ collected outstanding))
          (pct (if (> total u0) (/ (* collected u100) total) u0)))
      (map-set collection-tracking
        { property-id: property-id, period-id: period-id }
        {
          period-date: period-date,
          amount-collected: collected,
          amount-outstanding: outstanding,
          collection-percentage: pct
        }
      )
    )
    (ok true)
  )
)

(define-read-only (get-property (property-id uint))
  (map-get? properties { property-id: property-id })
)

(define-read-only (get-rent-analysis (property-id uint) (analysis-id uint))
  (map-get? rent-analysis { property-id: property-id, analysis-id: analysis-id })
)

(define-read-only (get-ancillary (property-id uint) (revenue-id uint))
  (map-get? ancillary-revenue { property-id: property-id, revenue-id: revenue-id })
)
