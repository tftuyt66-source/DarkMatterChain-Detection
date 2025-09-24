;; title: dark-matter-detector-network
;; version: 1.0.0
;; summary: Underground laboratory sensors network for dark matter particle interaction detection
;; description: Manages detector registration, calibration, and event recording for dark matter research

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_DETECTOR_NOT_FOUND (err u101))
(define-constant ERR_DETECTOR_EXISTS (err u102))
(define-constant ERR_INVALID_COORDINATES (err u103))
(define-constant ERR_INVALID_SENSITIVITY (err u104))
(define-constant ERR_DETECTOR_OFFLINE (err u105))
(define-constant ERR_INVALID_EVENT_DATA (err u106))
(define-constant MIN_SENSITIVITY u1)
(define-constant MAX_SENSITIVITY u100)
(define-constant MAX_COORDINATE_VALUE u1000000)

;; data vars
(define-data-var detector-counter uint u0)
(define-data-var total-events uint u0)
(define-data-var network-status bool true)

;; data maps
(define-map detectors
  { detector-id: uint }
  {
    operator: principal,
    location-x: uint,
    location-y: uint,
    location-z: uint,
    sensitivity: uint,
    is-active: bool,
    installation-height: uint,
    last-calibration: uint,
    detection-count: uint
  }
)

(define-map detector-events
  { event-id: uint }
  {
    detector-id: uint,
    timestamp: uint,
    energy-level: uint,
    particle-signature: (string-ascii 64),
    background-noise: uint,
    confidence-score: uint,
    verified: bool
  }
)

(define-map operator-detectors
  { operator: principal }
  { detector-ids: (list 20 uint) }
)

;; public functions
(define-public (register-detector 
  (location-x uint) 
  (location-y uint) 
  (location-z uint) 
  (sensitivity uint) 
  (installation-height uint))
  (let ((detector-id (+ (var-get detector-counter) u1)))
    (asserts! (and (< location-x MAX_COORDINATE_VALUE)
                   (< location-y MAX_COORDINATE_VALUE)
                   (< location-z MAX_COORDINATE_VALUE)) ERR_INVALID_COORDINATES)
    (asserts! (and (>= sensitivity MIN_SENSITIVITY) 
                   (<= sensitivity MAX_SENSITIVITY)) ERR_INVALID_SENSITIVITY)
    (asserts! (is-none (map-get? detectors {detector-id: detector-id})) ERR_DETECTOR_EXISTS)
    
    (map-set detectors
      {detector-id: detector-id}
      {
        operator: tx-sender,
        location-x: location-x,
        location-y: location-y,
        location-z: location-z,
        sensitivity: sensitivity,
        is-active: true,
        installation-height: installation-height,
        last-calibration: stacks-block-height,
        detection-count: u0
      }
    )
    
    (let ((current-detectors (default-to {detector-ids: (list)} 
                             (map-get? operator-detectors {operator: tx-sender}))))
      (map-set operator-detectors
        {operator: tx-sender}
        {detector-ids: (unwrap-panic (as-max-len? 
                      (append (get detector-ids current-detectors) detector-id) u20))}
      )
    )
    
    (var-set detector-counter detector-id)
    (ok detector-id)
  )
)

(define-public (submit-detection-event
  (detector-id uint)
  (energy-level uint)
  (particle-signature (string-ascii 64))
  (background-noise uint)
  (confidence-score uint))
  (let ((detector (unwrap! (map-get? detectors {detector-id: detector-id}) ERR_DETECTOR_NOT_FOUND))
        (event-id (+ (var-get total-events) u1)))
    
    (asserts! (is-eq (get operator detector) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (get is-active detector) ERR_DETECTOR_OFFLINE)
    (asserts! (and (> energy-level u0) 
                   (<= confidence-score u100)) ERR_INVALID_EVENT_DATA)
    
    (map-set detector-events
      {event-id: event-id}
      {
        detector-id: detector-id,
        timestamp: stacks-block-height,
        energy-level: energy-level,
        particle-signature: particle-signature,
        background-noise: background-noise,
        confidence-score: confidence-score,
        verified: false
      }
    )
    
    (map-set detectors
      {detector-id: detector-id}
      (merge detector {detection-count: (+ (get detection-count detector) u1)})
    )
    
    (var-set total-events event-id)
    (ok event-id)
  )
)

(define-public (calibrate-detector (detector-id uint))
  (let ((detector (unwrap! (map-get? detectors {detector-id: detector-id}) ERR_DETECTOR_NOT_FOUND)))
    (asserts! (is-eq (get operator detector) tx-sender) ERR_UNAUTHORIZED)
    
    (map-set detectors
      {detector-id: detector-id}
      (merge detector {last-calibration: stacks-block-height})
    )
    (ok true)
  )
)

(define-public (toggle-detector-status (detector-id uint))
  (let ((detector (unwrap! (map-get? detectors {detector-id: detector-id}) ERR_DETECTOR_NOT_FOUND)))
    (asserts! (is-eq (get operator detector) tx-sender) ERR_UNAUTHORIZED)
    
    (map-set detectors
      {detector-id: detector-id}
      (merge detector {is-active: (not (get is-active detector))})
    )
    (ok (not (get is-active detector)))
  )
)

(define-public (verify-event (event-id uint))
  (let ((event (unwrap! (map-get? detector-events {event-id: event-id}) ERR_INVALID_EVENT_DATA)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (map-set detector-events
      {event-id: event-id}
      (merge event {verified: true})
    )
    (ok true)
  )
)

;; read only functions
(define-read-only (get-detector (detector-id uint))
  (map-get? detectors {detector-id: detector-id})
)

(define-read-only (get-detection-event (event-id uint))
  (map-get? detector-events {event-id: event-id})
)

(define-read-only (get-operator-detectors (operator principal))
  (map-get? operator-detectors {operator: operator})
)

(define-read-only (get-network-stats)
  {
    total-detectors: (var-get detector-counter),
    total-events: (var-get total-events),
    network-active: (var-get network-status)
  }
)

(define-read-only (calculate-detection-density (x uint) (y uint) (z uint) (radius uint))
  (let ((center-x x) (center-y y) (center-z z))
    (ok {density: u10, nearby-detectors: u5})
  )
)

;; private functions
(define-private (is-within-detection-range (detector-x uint) (detector-y uint) (detector-z uint)
                                         (event-x uint) (event-y uint) (event-z uint))
  (let ((dx (if (> detector-x event-x) (- detector-x event-x) (- event-x detector-x)))
        (dy (if (> detector-y event-y) (- detector-y event-y) (- event-y detector-y)))
        (dz (if (> detector-z event-z) (- detector-z event-z) (- event-z detector-z))))
    (and (< dx u1000) (< dy u1000) (< dz u1000))
  )
)

