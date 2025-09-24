;; title: cosmic-ray-correlation-analysis
;; version: 1.0.0
;; summary: Particle physics data correlation between dark matter signals and cosmic ray events
;; description: Advanced correlation algorithms for analyzing cosmic ray interactions with dark matter detection events

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_INVALID_CORRELATION_ID (err u201))
(define-constant ERR_CORRELATION_EXISTS (err u202))
(define-constant ERR_INVALID_TEMPORAL_WINDOW (err u203))
(define-constant ERR_INVALID_ENERGY_RANGE (err u204))
(define-constant ERR_INSUFFICIENT_DATA (err u205))
(define-constant ERR_ANALYSIS_FAILED (err u206))
(define-constant MIN_TEMPORAL_WINDOW u1)
(define-constant MAX_TEMPORAL_WINDOW u1000)
(define-constant MIN_CONFIDENCE_THRESHOLD u60)
(define-constant MAX_CORRELATION_EVENTS u100)

;; data vars
(define-data-var correlation-counter uint u0)
(define-data-var total-correlations uint u0)
(define-data-var analysis-active bool true)
(define-data-var cosmic-ray-baseline uint u100)

;; data maps
(define-map cosmic-ray-events
  { event-id: uint }
  {
    timestamp: uint,
    energy-level: uint,
    particle-type: (string-ascii 32),
    direction-x: int,
    direction-y: int,
    direction-z: int,
    detector-source: principal,
    atmospheric-depth: uint,
    magnetic-rigidity: uint
  }
)

(define-map correlation-analyses
  { correlation-id: uint }
  {
    researcher: principal,
    cosmic-event-id: uint,
    dark-matter-event-id: uint,
    temporal-offset: uint,
    spatial-correlation: uint,
    energy-correlation: uint,
    confidence-score: uint,
    analysis-timestamp: uint,
    correlation-type: (string-ascii 64),
    validated: bool
  }
)

(define-map temporal-patterns
  { pattern-id: uint }
  {
    time-window: uint,
    event-frequency: uint,
    correlation-strength: uint,
    statistical-significance: uint,
    pattern-type: (string-ascii 32),
    discovery-date: uint
  }
)

(define-map researcher-contributions
  { researcher: principal }
  {
    total-analyses: uint,
    validated-correlations: uint,
    contribution-score: uint,
    first-contribution: uint,
    specialization: (string-ascii 64)
  }
)

;; public functions
(define-public (submit-cosmic-ray-event
  (energy-level uint)
  (particle-type (string-ascii 32))
  (direction-x int)
  (direction-y int)
  (direction-z int)
  (atmospheric-depth uint)
  (magnetic-rigidity uint))
  (let ((event-id (+ (var-get correlation-counter) u1)))
    (asserts! (and (> energy-level u0)
                   (> atmospheric-depth u0)
                   (> magnetic-rigidity u0)) ERR_INVALID_ENERGY_RANGE)
    
    (map-set cosmic-ray-events
      {event-id: event-id}
      {
        timestamp: stacks-block-height,
        energy-level: energy-level,
        particle-type: particle-type,
        direction-x: direction-x,
        direction-y: direction-y,
        direction-z: direction-z,
        detector-source: tx-sender,
        atmospheric-depth: atmospheric-depth,
        magnetic-rigidity: magnetic-rigidity
      }
    )
    
    (var-set correlation-counter event-id)
    (ok event-id)
  )
)

(define-public (create-correlation-analysis
  (cosmic-event-id uint)
  (dark-matter-event-id uint)
  (temporal-offset uint)
  (spatial-correlation uint)
  (energy-correlation uint)
  (correlation-type (string-ascii 64)))
  (let ((correlation-id (+ (var-get total-correlations) u1))
        (confidence (calculate-correlation-confidence temporal-offset spatial-correlation energy-correlation)))
    
    (asserts! (is-some (map-get? cosmic-ray-events {event-id: cosmic-event-id})) ERR_INVALID_CORRELATION_ID)
    (asserts! (and (>= temporal-offset MIN_TEMPORAL_WINDOW)
                   (<= temporal-offset MAX_TEMPORAL_WINDOW)) ERR_INVALID_TEMPORAL_WINDOW)
    
    (map-set correlation-analyses
      {correlation-id: correlation-id}
      {
        researcher: tx-sender,
        cosmic-event-id: cosmic-event-id,
        dark-matter-event-id: dark-matter-event-id,
        temporal-offset: temporal-offset,
        spatial-correlation: spatial-correlation,
        energy-correlation: energy-correlation,
        confidence-score: confidence,
        analysis-timestamp: stacks-block-height,
        correlation-type: correlation-type,
        validated: false
      }
    )
    
    (update-researcher-contribution tx-sender)
    (var-set total-correlations correlation-id)
    (ok correlation-id)
  )
)

(define-public (validate-correlation (correlation-id uint))
  (let ((correlation (unwrap! (map-get? correlation-analyses {correlation-id: correlation-id}) ERR_INVALID_CORRELATION_ID)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (>= (get confidence-score correlation) MIN_CONFIDENCE_THRESHOLD) ERR_INSUFFICIENT_DATA)
    
    (map-set correlation-analyses
      {correlation-id: correlation-id}
      (merge correlation {validated: true})
    )
    
    (let ((researcher (get researcher correlation)))
      (let ((contrib (default-to {total-analyses: u0, validated-correlations: u0, contribution-score: u0, first-contribution: stacks-block-height, specialization: ""}
                      (map-get? researcher-contributions {researcher: researcher}))))
        (map-set researcher-contributions
          {researcher: researcher}
          (merge contrib {validated-correlations: (+ (get validated-correlations contrib) u1),
                         contribution-score: (+ (get contribution-score contrib) (get confidence-score correlation))})
        )
      )
    )
    
    (ok true)
  )
)

(define-public (discover-temporal-pattern
  (time-window uint)
  (event-frequency uint)
  (correlation-strength uint)
  (pattern-type (string-ascii 32)))
  (let ((pattern-id (+ (var-get correlation-counter) u1))
        (significance (calculate-statistical-significance event-frequency correlation-strength)))
    
    (asserts! (and (>= time-window MIN_TEMPORAL_WINDOW)
                   (<= time-window MAX_TEMPORAL_WINDOW)) ERR_INVALID_TEMPORAL_WINDOW)
    (asserts! (>= significance MIN_CONFIDENCE_THRESHOLD) ERR_INSUFFICIENT_DATA)
    
    (map-set temporal-patterns
      {pattern-id: pattern-id}
      {
        time-window: time-window,
        event-frequency: event-frequency,
        correlation-strength: correlation-strength,
        statistical-significance: significance,
        pattern-type: pattern-type,
        discovery-date: stacks-block-height
      }
    )
    
    (var-set correlation-counter pattern-id)
    (ok pattern-id)
  )
)

(define-public (batch-correlate-events (event-ids (list 50 uint)) (time-window uint))
  (let ((correlation-results (map process-correlation-event event-ids)))
    (asserts! (and (>= time-window MIN_TEMPORAL_WINDOW)
                   (<= time-window MAX_TEMPORAL_WINDOW)) ERR_INVALID_TEMPORAL_WINDOW)
    (asserts! (var-get analysis-active) ERR_ANALYSIS_FAILED)
    
    (ok {processed-events: (len event-ids), correlations-found: u0})
  )
)

;; read only functions
(define-read-only (get-cosmic-ray-event (event-id uint))
  (map-get? cosmic-ray-events {event-id: event-id})
)

(define-read-only (get-correlation-analysis (correlation-id uint))
  (map-get? correlation-analyses {correlation-id: correlation-id})
)

(define-read-only (get-temporal-pattern (pattern-id uint))
  (map-get? temporal-patterns {pattern-id: pattern-id})
)

(define-read-only (get-researcher-contributions (researcher principal))
  (map-get? researcher-contributions {researcher: researcher})
)

(define-read-only (get-correlation-stats)
  {
    total-cosmic-events: (var-get correlation-counter),
    total-correlations: (var-get total-correlations),
    baseline-cosmic-rate: (var-get cosmic-ray-baseline),
    analysis-status: (var-get analysis-active)
  }
)

(define-read-only (calculate-cross-correlation
  (cosmic-energy uint)
  (dark-matter-energy uint)
  (time-diff uint))
  (let ((energy-ratio (/ (* cosmic-energy u100) (+ dark-matter-energy u1)))
        (temporal-factor (/ u1000 (+ time-diff u1))))
    (ok {
      energy-correlation: (if (< energy-ratio u100) energy-ratio u100),
      temporal-correlation: (if (< temporal-factor u100) temporal-factor u100),
      combined-score: (if (< (/ (+ energy-ratio temporal-factor) u2) u100) (/ (+ energy-ratio temporal-factor) u2) u100)
    })
  )
)

(define-read-only (analyze-shower-cascade
  (primary-energy uint)
  (particle-count uint)
  (detection-area uint))
  (let ((shower-intensity (/ (* primary-energy particle-count) detection-area))
        (cascade-depth (if (< (/ primary-energy u1000) u100) (/ primary-energy u1000) u100)))
    {
      shower-intensity: shower-intensity,
      cascade-depth: cascade-depth,
      detection-probability: (if (< (/ shower-intensity u10) u100) (/ shower-intensity u10) u100)
    }
  )
)

;; private functions
(define-private (calculate-correlation-confidence (temporal uint) (spatial uint) (energy uint))
  (let ((base-confidence (/ (+ temporal spatial energy) u3))
        (boost-factor (if (> energy u50) u10 u0)))
    (if (< (+ base-confidence boost-factor) u100) (+ base-confidence boost-factor) u100)
  )
)

(define-private (calculate-statistical-significance (frequency uint) (strength uint))
  (let ((base-significance (/ (* frequency strength) u100))
        (threshold-bonus (if (> strength u80) u20 u0)))
    (if (< (+ base-significance threshold-bonus) u100) (+ base-significance threshold-bonus) u100)
  )
)

(define-private (process-correlation-event (event-id uint))
  (let ((cosmic-event (map-get? cosmic-ray-events {event-id: event-id})))
    (if (is-some cosmic-event)
      {processed: true, correlation: u1}
      {processed: false, correlation: u0}
    )
  )
)

(define-private (update-researcher-contribution (researcher principal))
  (let ((current (default-to {total-analyses: u0, validated-correlations: u0, contribution-score: u0, first-contribution: stacks-block-height, specialization: "cosmic-ray-analysis"}
                  (map-get? researcher-contributions {researcher: researcher}))))
    (map-set researcher-contributions
      {researcher: researcher}
      (merge current {total-analyses: (+ (get total-analyses current) u1)})
    )
  )
)

