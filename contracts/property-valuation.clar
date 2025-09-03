
;; title: property-valuation
;; version: 1.0.0
;; summary: Real Estate Market Analysis and Property Valuation System
;; description: A smart contract for property valuation with comparable sales data,
;;              market trend analysis, and investment return calculations

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-property-not-found (err u101))
(define-constant err-invalid-data (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-already-exists (err u104))

;; data vars
(define-data-var next-property-id uint u1)
(define-data-var market-appreciation-rate uint u300) ;; 3% annual (basis points)
(define-data-var rental-yield-benchmark uint u600) ;; 6% annual (basis points)

;; data maps
(define-map properties
  { property-id: uint }
  {
    address: (string-ascii 100),
    size: uint, ;; square feet
    bedrooms: uint,
    bathrooms: uint,
    property-type: (string-ascii 20), ;; "residential", "commercial", "condo"
    list-price: uint, ;; in micro-STX
    market-value: uint, ;; in micro-STX
    sale-date: uint, ;; block height
    owner: principal,
    status: (string-ascii 10) ;; "active", "sold", "pending"
  }
)

(define-map comparable-sales
  { property-id: uint, comp-id: uint }
  {
    comp-address: (string-ascii 100),
    comp-size: uint,
    comp-sale-price: uint,
    comp-sale-date: uint,
    distance-score: uint, ;; 1-100 (closer = higher score)
    similarity-score: uint ;; 1-100 (more similar = higher score)
  }
)

(define-map market-trends
  { area-code: (string-ascii 10), period: uint }
  {
    avg-price-per-sqft: uint,
    total-sales: uint,
    price-change: int, ;; percentage change (can be negative)
    rental-yield: uint, ;; basis points
    updated-at: uint
  }
)

(define-map investment-analysis
  { property-id: uint }
  {
    purchase-price: uint,
    estimated-rental-income: uint, ;; monthly
    annual-expenses: uint,
    cap-rate: uint, ;; basis points
    roi-projection: uint, ;; basis points
    cash-flow: int, ;; can be negative
    analysis-date: uint
  }
)

;; public functions

(define-public (add-property (address (string-ascii 100)) (property-data uint) (property-type (string-ascii 20)) (list-price uint))
  (let ((property-id (var-get next-property-id))
        (size (/ property-data u10000))
        (bedrooms (/ (mod property-data u10000) u100))
        (bathrooms (mod property-data u100)))
    
    (asserts! (> size u0) err-invalid-data)
    (asserts! (> list-price u0) err-invalid-data)
    (asserts! (or (is-eq property-type "residential")
                  (is-eq property-type "commercial")
                  (is-eq property-type "condo")) err-invalid-data)
    
    (map-set properties
      { property-id: property-id }
      {
        address: address,
        size: size,
        bedrooms: bedrooms,
        bathrooms: bathrooms,
        property-type: property-type,
        list-price: list-price,
        market-value: list-price,
        sale-date: stacks-block-height,
        owner: tx-sender,
        status: "active"
      }
    )
    
    (var-set next-property-id (+ property-id u1))
    (ok property-id)
  )
)

(define-public (update-property-value (property-id uint) (new-value uint))
  (let ((property (unwrap! (map-get? properties { property-id: property-id }) err-property-not-found)))
    (asserts! (is-eq (get owner property) tx-sender) err-unauthorized)
    (asserts! (> new-value u0) err-invalid-data)
    
    (map-set properties
      { property-id: property-id }
      (merge property { market-value: new-value })
    )
    (ok true)
  )
)

(define-public (add-comparable-sale (property-id uint) (comp-address (string-ascii 100)) (comp-size uint) (comp-sale-price uint) (scores uint))
  (let ((property (unwrap! (map-get? properties { property-id: property-id }) err-property-not-found))
        (comp-id (+ property-id (* property-id u1000)))
        (distance-score (/ scores u100))
        (similarity-score (mod scores u100)))
    
    (asserts! (is-eq (get owner property) tx-sender) err-unauthorized)
    (asserts! (and (<= distance-score u100) (>= distance-score u1)) err-invalid-data)
    (asserts! (and (<= similarity-score u100) (>= similarity-score u1)) err-invalid-data)
    (asserts! (> comp-sale-price u0) err-invalid-data)
    
    (map-set comparable-sales
      { property-id: property-id, comp-id: comp-id }
      {
        comp-address: comp-address,
        comp-size: comp-size,
        comp-sale-price: comp-sale-price,
        comp-sale-date: stacks-block-height,
        distance-score: distance-score,
        similarity-score: similarity-score
      }
    )
    (ok comp-id)
  )
)

(define-public (update-market-trends (area-code-hash uint) (market-data uint))
  (let ((avg-price-per-sqft (/ market-data u1000000))
        (total-sales (/ (mod market-data u1000000) u10000))
        (rental-yield (mod market-data u10000)))
    
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> avg-price-per-sqft u0) err-invalid-data)
    (asserts! (> total-sales u0) err-invalid-data)
    
    (map-set market-trends
      { area-code: "global", period: area-code-hash }
      {
        avg-price-per-sqft: avg-price-per-sqft,
        total-sales: total-sales,
        price-change: 0,
        rental-yield: rental-yield,
        updated-at: stacks-block-height
      }
    )
    (ok true)
  )
)

(define-public (calculate-investment-analysis (property-id uint) (estimated-monthly-rent uint) (annual-expenses uint))
  (let ((property (unwrap! (map-get? properties { property-id: property-id }) err-property-not-found))
        (purchase-price (get market-value property))
        (annual-rental-income (* estimated-monthly-rent u12))
        (net-income (if (>= annual-rental-income annual-expenses)
                       (- annual-rental-income annual-expenses)
                       u0))
        (cap-rate (if (> purchase-price u0) 
                     (/ (* net-income u10000) purchase-price)
                     u0)))
    
    (asserts! (is-eq (get owner property) tx-sender) err-unauthorized)
    (asserts! (> estimated-monthly-rent u0) err-invalid-data)
    
    (map-set investment-analysis
      { property-id: property-id }
      {
        purchase-price: purchase-price,
        estimated-rental-income: annual-rental-income,
        annual-expenses: annual-expenses,
        cap-rate: cap-rate,
        roi-projection: cap-rate,
        cash-flow: (if (>= annual-rental-income annual-expenses) 1 -1),
        analysis-date: stacks-block-height
      }
    )
    (ok {
      cap-rate: cap-rate,
      roi-projection: cap-rate,
      net-income: net-income
    })
  )
)

(define-public (mark-property-sold (property-id uint) (sale-price uint))
  (let ((property (unwrap! (map-get? properties { property-id: property-id }) err-property-not-found)))
    (asserts! (is-eq (get owner property) tx-sender) err-unauthorized)
    (asserts! (> sale-price u0) err-invalid-data)
    
    (map-set properties
      { property-id: property-id }
      (merge property {
        market-value: sale-price,
        sale-date: stacks-block-height,
        status: "sold"
      })
    )
    (ok true)
  )
)

;; read only functions

(define-read-only (get-property (property-id uint))
  (map-get? properties { property-id: property-id })
)

(define-read-only (get-property-valuation (property-id uint))
  (match (map-get? properties { property-id: property-id })
    property-data (ok {
      property-id: property-id,
      market-value: (get market-value property-data),
      price-per-sqft: (/ (get market-value property-data) (get size property-data)),
      status: (get status property-data)
    })
    err-property-not-found
  )
)

(define-read-only (get-comparable-sales (property-id uint) (comp-id uint))
  (map-get? comparable-sales { property-id: property-id, comp-id: comp-id })
)

(define-read-only (get-market-trends (area-code (string-ascii 10)) (period uint))
  (map-get? market-trends { area-code: area-code, period: period })
)

(define-read-only (get-investment-analysis (property-id uint))
  (map-get? investment-analysis { property-id: property-id })
)

(define-read-only (calculate-comparable-value (property-id uint) (comp-property-id uint))
  (match (map-get? properties { property-id: property-id })
    property-data
    (match (map-get? properties { property-id: comp-property-id })
      comp-data
      (let ((size-ratio (/ (get size property-data) (get size comp-data)))
            (base-value (get market-value comp-data))
            (adjusted-value (/ (* base-value size-ratio) u1)))
        (ok adjusted-value)
      )
      err-property-not-found
    )
    err-property-not-found
  )
)

(define-read-only (calculate-market-appreciation (property-id uint) (months uint))
  (match (map-get? properties { property-id: property-id })
    property-data
    (let ((current-value (get market-value property-data))
          (monthly-rate (/ (var-get market-appreciation-rate) u12))
          (growth-factor (+ u10000 (* monthly-rate months)))
          (projected-value (/ (* current-value growth-factor) u10000)))
      (ok projected-value)
    )
    err-property-not-found
  )
)

(define-read-only (get-rental-yield-benchmark)
  (var-get rental-yield-benchmark)
)

(define-read-only (get-market-appreciation-rate)
  (var-get market-appreciation-rate)
)

;; private functions

(define-private (calculate-weighted-score (distance-score uint) (similarity-score uint))
  (+ (* distance-score u3) (* similarity-score u7)) ;; 30% distance, 70% similarity
)

