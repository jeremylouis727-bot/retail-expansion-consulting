(define-constant ERR-UNAUTHORIZED (err u1))
(define-constant ERR-INVALID-MARKET (err u2))
(define-constant ERR-MARKET-NOT-FOUND (err u3))
(define-constant ERR-INVALID-VIABILITY (err u4))
(define-constant ERR-SITE-NOT-FOUND (err u5))

(define-data-var contract-owner principal tx-sender)
(define-data-var market-counter { count: uint } { count: u0 })
(define-data-var site-counter { count: uint } { count: u0 })

(define-map market-analyses
  { market-id: uint }
  {
    analyst: principal,
    region: (string-ascii 128),
    population-size: uint,
    market-saturation: uint,
    competitor-density: uint,
    analysis-date: uint,
    viability-score: uint
  }
)

(define-map site-selections
  { site-id: uint }
  {
    market-id: uint,
    location-name: (string-ascii 256),
    estimated-revenue: uint,
    operational-cost: uint,
    profitability-index: uint,
    site-status: (string-ascii 32),
    approval-date: uint
  }
)

(define-map expansion-projects
  { project-id: uint }
  {
    coordinator: principal,
    site-id: uint,
    total-sites-planned: uint,
    sites-completed: uint,
    project-budget: uint,
    status: (string-ascii 32)
  }
)

(define-public (analyze-market (region (string-ascii 128)) (population uint) (saturation uint) (competitors uint))
  (let ((market-id (+ (get count (var-get market-counter)) u1)))
    (var-set market-counter { count: market-id })
    (let ((viability (if (>= saturation u70) (if (>= competitors u10) u40 u60) (if (>= competitors u5) u75 u85))))
      (map-set market-analyses
        { market-id: market-id }
        {
          analyst: tx-sender,
          region: region,
          population-size: population,
          market-saturation: saturation,
          competitor-density: competitors,
          analysis-date: burn-block-height,
          viability-score: viability
        }
      )
      (ok market-id)
    )
  )
)

(define-public (select-site (market-id uint) (location-name (string-ascii 256)) (est-revenue uint) (op-cost uint))
  (let ((market (unwrap! (map-get? market-analyses { market-id: market-id }) ERR-MARKET-NOT-FOUND))
        (site-id (+ (get count (var-get site-counter)) u1)))
    (if (>= (get viability-score market) u60)
      (let ((profit-index (if (> est-revenue op-cost) (/ (* u100 (- est-revenue op-cost)) est-revenue) u0)))
        (var-set site-counter { count: site-id })
        (map-set site-selections
          { site-id: site-id }
          {
            market-id: market-id,
            location-name: location-name,
            estimated-revenue: est-revenue,
            operational-cost: op-cost,
            profitability-index: profit-index,
            site-status: "pending-approval",
            approval-date: burn-block-height
          }
        )
        (ok site-id)
      )
      ERR-INVALID-VIABILITY
    )
  )
)

(define-public (approve-site (site-id uint))
  (let ((site (unwrap! (map-get? site-selections { site-id: site-id }) ERR-SITE-NOT-FOUND)))
    (if (is-eq (get site-status site) "pending-approval")
      (begin
        (map-set site-selections
          { site-id: site-id }
          (merge site { site-status: "approved" })
        )
        (ok true)
      )
      ERR-INVALID-MARKET
    )
  )
)

(define-public (launch-expansion-project (site-id uint) (total-sites uint) (budget uint))
  (let ((site (unwrap! (map-get? site-selections { site-id: site-id }) ERR-SITE-NOT-FOUND))
        (project-id (+ (get count (var-get market-counter)) u1)))
    (if (is-eq (get site-status site) "approved")
      (begin
        (var-set market-counter { count: project-id })
        (map-set expansion-projects
          { project-id: project-id }
          {
            coordinator: tx-sender,
            site-id: site-id,
            total-sites-planned: total-sites,
            sites-completed: u0,
            project-budget: budget,
            status: "active"
          }
        )
        (ok project-id)
      )
      ERR-INVALID-MARKET
    )
  )
)

(define-public (complete-site-rollout (project-id uint))
  (let ((project (unwrap! (map-get? expansion-projects { project-id: project-id }) ERR-MARKET-NOT-FOUND)))
    (if (is-eq (get coordinator project) tx-sender)
      (let ((new-count (+ (get sites-completed project) u1)))
        (if (>= new-count (get total-sites-planned project))
          (begin
            (map-set expansion-projects
              { project-id: project-id }
              (merge project { sites-completed: new-count, status: "completed" })
            )
            (ok true)
          )
          (begin
            (map-set expansion-projects
              { project-id: project-id }
              (merge project { sites-completed: new-count })
            )
            (ok true)
          )
        )
      )
      ERR-UNAUTHORIZED
    )
  )
)

(define-read-only (get-market-analysis (market-id uint))
  (map-get? market-analyses { market-id: market-id })
)

(define-read-only (get-site-selection (site-id uint))
  (map-get? site-selections { site-id: site-id })
)

(define-read-only (get-expansion-project (project-id uint))
  (map-get? expansion-projects { project-id: project-id })
)

