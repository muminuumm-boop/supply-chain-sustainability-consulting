;; Supply Chain Sustainability Advisory Platform
;; Environmental assessment, carbon footprint calculation, optimization strategies

(define-map supply-chains
  { supply-chain-id: uint }
  {
    company: principal,
    chain-name: (string-ascii 100),
    industry: (string-ascii 50),
    total-emissions: uint,
    assessment-status: (string-ascii 20),
    created-at: uint
  }
)

(define-map emission-sources
  { supply-chain-id: uint, source-id: uint }
  {
    source-type: (string-ascii 50),
    category: (string-ascii 30),
    emissions-kg: uint,
    location: (string-ascii 100),
    recorded-at: uint
  }
)

(define-map optimization-strategies
  { supply-chain-id: uint, strategy-id: uint }
  {
    strategy-name: (string-ascii 100),
    target-reduction: uint,
    implementation-cost: uint,
    timeline-days: uint,
    priority: (string-ascii 20),
    status: (string-ascii 20)
  }
)

(define-map sustainability-reports
  { supply-chain-id: uint, report-id: uint }
  {
    report-period: (string-ascii 50),
    total-emissions: uint,
    reduction-achieved: uint,
    recommendations: (string-utf8 300),
    generated-at: uint
  }
)

(define-map chain-counters
  { supply-chain-id: uint }
  { source-count: uint, strategy-count: uint, report-count: uint }
)

(define-data-var chain-nonce uint u0)

(define-constant err-not-authorized (err u100))
(define-constant err-chain-not-found (err u101))
(define-constant err-invalid-data (err u102))

(define-public (register-supply-chain
  (chain-name (string-ascii 100))
  (industry (string-ascii 50)))
  (let
    (
      (new-chain-id (+ (var-get chain-nonce) u1))
    )
    (map-set supply-chains
      { supply-chain-id: new-chain-id }
      {
        company: tx-sender,
        chain-name: chain-name,
        industry: industry,
        total-emissions: u0,
        assessment-status: "registered",
        created-at: stacks-block-height
      }
    )
    (map-set chain-counters
      { supply-chain-id: new-chain-id }
      { source-count: u0, strategy-count: u0, report-count: u0 }
    )
    (var-set chain-nonce new-chain-id)
    (ok new-chain-id)
  )
)

(define-public (record-emission-source
  (supply-chain-id uint)
  (source-type (string-ascii 50))
  (category (string-ascii 30))
  (emissions-kg uint)
  (location (string-ascii 100)))
  (let
    (
      (chain (unwrap! (map-get? supply-chains { supply-chain-id: supply-chain-id }) err-chain-not-found))
      (counters (unwrap! (map-get? chain-counters { supply-chain-id: supply-chain-id }) err-chain-not-found))
      (new-source-id (+ (get source-count counters) u1))
    )
    (asserts! (is-eq tx-sender (get company chain)) err-not-authorized)
    (map-set emission-sources
      { supply-chain-id: supply-chain-id, source-id: new-source-id }
      {
        source-type: source-type,
        category: category,
        emissions-kg: emissions-kg,
        location: location,
        recorded-at: stacks-block-height
      }
    )
    (map-set supply-chains
      { supply-chain-id: supply-chain-id }
      (merge chain { total-emissions: (+ (get total-emissions chain) emissions-kg) })
    )
    (map-set chain-counters
      { supply-chain-id: supply-chain-id }
      (merge counters { source-count: new-source-id })
    )
    (ok new-source-id)
  )
)

(define-public (propose-optimization-strategy
  (supply-chain-id uint)
  (strategy-name (string-ascii 100))
  (target-reduction uint)
  (implementation-cost uint)
  (timeline-days uint)
  (priority (string-ascii 20)))
  (let
    (
      (chain (unwrap! (map-get? supply-chains { supply-chain-id: supply-chain-id }) err-chain-not-found))
      (counters (unwrap! (map-get? chain-counters { supply-chain-id: supply-chain-id }) err-chain-not-found))
      (new-strategy-id (+ (get strategy-count counters) u1))
    )
    (asserts! (is-eq tx-sender (get company chain)) err-not-authorized)
    (map-set optimization-strategies
      { supply-chain-id: supply-chain-id, strategy-id: new-strategy-id }
      {
        strategy-name: strategy-name,
        target-reduction: target-reduction,
        implementation-cost: implementation-cost,
        timeline-days: timeline-days,
        priority: priority,
        status: "proposed"
      }
    )
    (map-set chain-counters
      { supply-chain-id: supply-chain-id }
      (merge counters { strategy-count: new-strategy-id })
    )
    (ok new-strategy-id)
  )
)

(define-public (generate-sustainability-report
  (supply-chain-id uint)
  (report-period (string-ascii 50))
  (reduction-achieved uint)
  (recommendations (string-utf8 300)))
  (let
    (
      (chain (unwrap! (map-get? supply-chains { supply-chain-id: supply-chain-id }) err-chain-not-found))
      (counters (unwrap! (map-get? chain-counters { supply-chain-id: supply-chain-id }) err-chain-not-found))
      (new-report-id (+ (get report-count counters) u1))
    )
    (asserts! (is-eq tx-sender (get company chain)) err-not-authorized)
    (map-set sustainability-reports
      { supply-chain-id: supply-chain-id, report-id: new-report-id }
      {
        report-period: report-period,
        total-emissions: (get total-emissions chain),
        reduction-achieved: reduction-achieved,
        recommendations: recommendations,
        generated-at: stacks-block-height
      }
    )
    (map-set chain-counters
      { supply-chain-id: supply-chain-id }
      (merge counters { report-count: new-report-id })
    )
    (ok new-report-id)
  )
)

(define-public (update-strategy-status
  (supply-chain-id uint)
  (strategy-id uint)
  (new-status (string-ascii 20)))
  (let
    (
      (chain (unwrap! (map-get? supply-chains { supply-chain-id: supply-chain-id }) err-chain-not-found))
      (strategy (unwrap! (map-get? optimization-strategies { supply-chain-id: supply-chain-id, strategy-id: strategy-id }) err-chain-not-found))
    )
    (asserts! (is-eq tx-sender (get company chain)) err-not-authorized)
    (map-set optimization-strategies
      { supply-chain-id: supply-chain-id, strategy-id: strategy-id }
      (merge strategy { status: new-status })
    )
    (ok true)
  )
)

(define-read-only (get-supply-chain (supply-chain-id uint))
  (map-get? supply-chains { supply-chain-id: supply-chain-id })
)

(define-read-only (get-emission-source (supply-chain-id uint) (source-id uint))
  (map-get? emission-sources { supply-chain-id: supply-chain-id, source-id: source-id })
)

(define-read-only (get-optimization-strategy (supply-chain-id uint) (strategy-id uint))
  (map-get? optimization-strategies { supply-chain-id: supply-chain-id, strategy-id: strategy-id })
)

(define-read-only (get-sustainability-report (supply-chain-id uint) (report-id uint))
  (map-get? sustainability-reports { supply-chain-id: supply-chain-id, report-id: report-id })
)

(define-read-only (get-chain-counters (supply-chain-id uint))
  (map-get? chain-counters { supply-chain-id: supply-chain-id })
)

(define-read-only (get-total-chains)
  (ok (var-get chain-nonce))
)

