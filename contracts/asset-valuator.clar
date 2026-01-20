(define-map assets
  { asset-id: uint }
  {
    asset-name: (string-ascii 100),
    asset-type: (string-ascii 50),
    location: (string-ascii 100),
    acquisition-date: uint,
    original-cost: uint
  }
)

(define-map condition-assessments
  { assessment-id: uint }
  {
    asset-id: uint,
    assessment-date: uint,
    structural-condition: uint,
    functional-rating: uint,
    safety-score: uint,
    overall-condition: uint
  }
)

(define-map remaining-life-analyses
  { life-id: uint }
  {
    asset-id: uint,
    analysis-date: uint,
    current-age-years: uint,
    expected-service-life: uint,
    years-remaining: uint,
    depreciation-rate: uint
  }
)

(define-map replacement-cost-estimates
  { estimate-id: uint }
  {
    asset-id: uint,
    estimate-date: uint,
    replacement-cost: uint,
    technology-adjustment: uint,
    final-estimated-cost: uint
  }
)

(define-map financial-reports
  { report-id: uint }
  {
    asset-id: uint,
    report-date: uint,
    book-value: uint,
    market-value: uint,
    impairment-analysis: uint,
    valuation-method: (string-ascii 50)
  }
)

(define-data-var asset-counter uint u0)
(define-data-var assessment-counter uint u0)
(define-data-var life-counter uint u0)
(define-data-var estimate-counter uint u0)
(define-data-var report-counter uint u0)

(define-public (register-asset (name (string-ascii 100)) (asset-type (string-ascii 50)) (location (string-ascii 100)) (cost uint))
  (let ((asset-id (+ (var-get asset-counter) u1)))
    (map-insert assets
      { asset-id: asset-id }
      {
        asset-name: name,
        asset-type: asset-type,
        location: location,
        acquisition-date: u0,
        original-cost: cost
      }
    )
    (var-set asset-counter asset-id)
    (ok asset-id)
  )
)

(define-public (perform-condition-assessment (asset-id uint) (structural uint) (functional uint) (safety uint))
  (let ((assessment-id (+ (var-get assessment-counter) u1)))
    (if (and (<= structural u100) (<= functional u100) (<= safety u100))
      (match (map-get? assets { asset-id: asset-id })
        asset (begin
          (let ((overall (/ (+ structural (+ functional safety)) u3)))
            (map-insert condition-assessments
              { assessment-id: assessment-id }
              {
                asset-id: asset-id,
                assessment-date: u0,
                structural-condition: structural,
                functional-rating: functional,
                safety-score: safety,
                overall-condition: overall
              }
            )
            (var-set assessment-counter assessment-id)
            (ok assessment-id)
          )
        )
        (err ERR_ASSET_NOT_FOUND)
      )
      (err ERR_INVALID_CONDITION_SCORE)
    )
  )
)

(define-public (analyze-remaining-life (asset-id uint) (current-age uint) (expected-life uint))
  (let ((life-id (+ (var-get life-counter) u1)))
    (if (> expected-life current-age)
      (match (map-get? assets { asset-id: asset-id })
        asset (begin
          (let ((years-left (- expected-life current-age)))
            (let ((depreciation (if (> expected-life u0) (/ u100 expected-life) u0)))
              (map-insert remaining-life-analyses
                { life-id: life-id }
                {
                  asset-id: asset-id,
                  analysis-date: u0,
                  current-age-years: current-age,
                  expected-service-life: expected-life,
                  years-remaining: years-left,
                  depreciation-rate: depreciation
                }
              )
              (var-set life-counter life-id)
              (ok life-id)
            )
          )
        )
        (err ERR_ASSET_NOT_FOUND)
      )
      (err ERR_INVALID_LIFE_ANALYSIS)
    )
  )
)

(define-public (estimate-replacement-cost (asset-id uint) (base-replacement uint) (technology-adj uint))
  (let ((estimate-id (+ (var-get estimate-counter) u1)))
    (match (map-get? assets { asset-id: asset-id })
      asset (begin
        (let ((tech-cost (/ (* base-replacement technology-adj) u100)))
          (let ((final-cost (+ base-replacement tech-cost)))
            (map-insert replacement-cost-estimates
              { estimate-id: estimate-id }
              {
                asset-id: asset-id,
                estimate-date: u0,
                replacement-cost: base-replacement,
                technology-adjustment: technology-adj,
                final-estimated-cost: final-cost
              }
            )
            (var-set estimate-counter estimate-id)
            (ok estimate-id)
          )
        )
      )
      (err ERR_ASSET_NOT_FOUND)
    )
  )
)

(define-public (generate-financial-report (asset-id uint) (book-value uint) (market-value uint) (impairment uint) (method (string-ascii 50)))
  (let ((report-id (+ (var-get report-counter) u1)))
    (match (map-get? assets { asset-id: asset-id })
      asset (begin
        (map-insert financial-reports
          { report-id: report-id }
          {
            asset-id: asset-id,
            report-date: u0,
            book-value: book-value,
            market-value: market-value,
            impairment-analysis: impairment,
            valuation-method: method
          }
        )
        (var-set report-counter report-id)
        (ok report-id)
      )
      (err ERR_ASSET_NOT_FOUND)
    )
  )
)

(define-read-only (get-asset (asset-id uint))
  (map-get? assets { asset-id: asset-id })
)

(define-read-only (get-assessment (assessment-id uint))
  (map-get? condition-assessments { assessment-id: assessment-id })
)

(define-read-only (get-life-analysis (life-id uint))
  (map-get? remaining-life-analyses { life-id: life-id })
)

(define-read-only (get-replacement-estimate (estimate-id uint))
  (map-get? replacement-cost-estimates { estimate-id: estimate-id })
)

(define-read-only (get-financial-report (report-id uint))
  (map-get? financial-reports { report-id: report-id })
)

(define-constant ERR_ASSET_NOT_FOUND (err u1))
(define-constant ERR_INVALID_CONDITION_SCORE (err u2))
(define-constant ERR_INVALID_LIFE_ANALYSIS (err u3))
