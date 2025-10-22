;; weight-compliance-monitor
;; Monitors commercial vehicle weight compliance with safety inspection integration

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-input (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-overweight (err u105))
(define-constant err-inspection-failed (err u106))

;; Data Variables
(define-data-var vehicle-counter uint u0)
(define-data-var weigh-counter uint u0)
(define-data-var inspection-counter uint u0)
(define-data-var citation-counter uint u0)

;; Data Maps
(define-map commercial-vehicles
  uint
  {
    license-plate: (string-ascii 20),
    dot-number: (string-ascii 50),
    carrier-name: (string-ascii 200),
    vehicle-type: (string-ascii 50),
    max-weight: uint,
    registered-at: uint,
    active: bool
  }
)

(define-map weigh-ins
  uint
  {
    vehicle-id: uint,
    recorded-weight: uint,
    weight-limit: uint,
    station-location: (string-ascii 100),
    compliant: bool,
    recorded-by: principal,
    recorded-at: uint
  }
)

(define-map safety-inspections
  uint
  {
    vehicle-id: uint,
    inspector: principal,
    inspection-type: (string-ascii 50),
    passed: bool,
    defects-found: (optional (string-utf8 500)),
    inspection-date: uint,
    next-inspection-due: uint
  }
)

(define-map citations
  uint
  {
    vehicle-id: uint,
    weigh-in-id: (optional uint),
    violation-type: (string-ascii 100),
    fine-amount: uint,
    issued-by: principal,
    issued-at: uint,
    paid: bool
  }
)

(define-map vehicle-weigh-history
  uint
  (list 100 uint)
)

(define-map vehicle-inspection-history
  uint
  (list 50 uint)
)

(define-map authorized-inspectors principal bool)

;; Authorization Functions
(define-public (add-inspector (inspector principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set authorized-inspectors inspector true))
  )
)

(define-public (remove-inspector (inspector principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-delete authorized-inspectors inspector))
  )
)

(define-read-only (is-inspector (user principal))
  (default-to false (map-get? authorized-inspectors user))
)

;; Vehicle Management Functions
(define-public (register-vehicle (license-plate (string-ascii 20))
                                  (dot-number (string-ascii 50))
                                  (carrier-name (string-ascii 200))
                                  (vehicle-type (string-ascii 50))
                                  (max-weight uint))
  (let
    (
      (vehicle-id (+ (var-get vehicle-counter) u1))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-inspector tx-sender)) err-unauthorized)
    (asserts! (> (len license-plate) u0) err-invalid-input)
    (asserts! (> max-weight u0) err-invalid-input)
    
    (map-set commercial-vehicles vehicle-id {
      license-plate: license-plate,
      dot-number: dot-number,
      carrier-name: carrier-name,
      vehicle-type: vehicle-type,
      max-weight: max-weight,
      registered-at: block-height,
      active: true
    })
    
    (var-set vehicle-counter vehicle-id)
    (ok vehicle-id)
  )
)

(define-public (update-vehicle-status (vehicle-id uint) (active bool))
  (let
    (
      (vehicle (unwrap! (map-get? commercial-vehicles vehicle-id) err-not-found))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-inspector tx-sender)) err-unauthorized)
    
    (ok (map-set commercial-vehicles vehicle-id (merge vehicle {active: active})))
  )
)

(define-read-only (get-vehicle (vehicle-id uint))
  (map-get? commercial-vehicles vehicle-id)
)

;; Weigh-In Functions
(define-public (record-weigh-in (vehicle-id uint)
                                 (recorded-weight uint)
                                 (weight-limit uint)
                                 (station-location (string-ascii 100)))
  (let
    (
      (weigh-id (+ (var-get weigh-counter) u1))
      (vehicle (unwrap! (map-get? commercial-vehicles vehicle-id) err-not-found))
      (compliant (<= recorded-weight weight-limit))
      (history (default-to (list) (map-get? vehicle-weigh-history vehicle-id)))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-inspector tx-sender)) err-unauthorized)
    (asserts! (get active vehicle) err-invalid-input)
    (asserts! (> recorded-weight u0) err-invalid-input)
    
    (map-set weigh-ins weigh-id {
      vehicle-id: vehicle-id,
      recorded-weight: recorded-weight,
      weight-limit: weight-limit,
      station-location: station-location,
      compliant: compliant,
      recorded-by: tx-sender,
      recorded-at: block-height
    })
    
    (map-set vehicle-weigh-history vehicle-id
      (unwrap! (as-max-len? (append history weigh-id) u100) err-invalid-input))
    
    (var-set weigh-counter weigh-id)
    (ok weigh-id)
  )
)

(define-read-only (get-weigh-in (weigh-id uint))
  (map-get? weigh-ins weigh-id)
)

(define-read-only (get-vehicle-weigh-history (vehicle-id uint))
  (map-get? vehicle-weigh-history vehicle-id)
)

;; Safety Inspection Functions
(define-public (conduct-inspection (vehicle-id uint)
                                    (inspection-type (string-ascii 50))
                                    (passed bool)
                                    (defects (optional (string-utf8 500)))
                                    (next-inspection-due uint))
  (let
    (
      (inspection-id (+ (var-get inspection-counter) u1))
      (vehicle (unwrap! (map-get? commercial-vehicles vehicle-id) err-not-found))
      (history (default-to (list) (map-get? vehicle-inspection-history vehicle-id)))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-inspector tx-sender)) err-unauthorized)
    (asserts! (get active vehicle) err-invalid-input)
    (asserts! (> next-inspection-due block-height) err-invalid-input)
    
    (map-set safety-inspections inspection-id {
      vehicle-id: vehicle-id,
      inspector: tx-sender,
      inspection-type: inspection-type,
      passed: passed,
      defects-found: defects,
      inspection-date: block-height,
      next-inspection-due: next-inspection-due
    })
    
    (map-set vehicle-inspection-history vehicle-id
      (unwrap! (as-max-len? (append history inspection-id) u50) err-invalid-input))
    
    (var-set inspection-counter inspection-id)
    (ok inspection-id)
  )
)

(define-read-only (get-inspection (inspection-id uint))
  (map-get? safety-inspections inspection-id)
)

(define-read-only (get-vehicle-inspection-history (vehicle-id uint))
  (map-get? vehicle-inspection-history vehicle-id)
)

;; Citation Management Functions
(define-public (issue-citation (vehicle-id uint)
                                (weigh-in-id (optional uint))
                                (violation-type (string-ascii 100))
                                (fine-amount uint))
  (let
    (
      (citation-id (+ (var-get citation-counter) u1))
      (vehicle (unwrap! (map-get? commercial-vehicles vehicle-id) err-not-found))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-inspector tx-sender)) err-unauthorized)
    (asserts! (> fine-amount u0) err-invalid-input)
    (asserts! (> (len violation-type) u0) err-invalid-input)
    
    (map-set citations citation-id {
      vehicle-id: vehicle-id,
      weigh-in-id: weigh-in-id,
      violation-type: violation-type,
      fine-amount: fine-amount,
      issued-by: tx-sender,
      issued-at: block-height,
      paid: false
    })
    
    (var-set citation-counter citation-id)
    (ok citation-id)
  )
)

(define-public (mark-citation-paid (citation-id uint))
  (let
    (
      (citation (unwrap! (map-get? citations citation-id) err-not-found))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-inspector tx-sender)) err-unauthorized)
    
    (ok (map-set citations citation-id (merge citation {paid: true})))
  )
)

(define-read-only (get-citation (citation-id uint))
  (map-get? citations citation-id)
)

;; Counter Read Functions
(define-read-only (get-vehicle-counter)
  (ok (var-get vehicle-counter))
)

(define-read-only (get-weigh-counter)
  (ok (var-get weigh-counter))
)

(define-read-only (get-inspection-counter)
  (ok (var-get inspection-counter))
)

(define-read-only (get-citation-counter)
  (ok (var-get citation-counter))
)
