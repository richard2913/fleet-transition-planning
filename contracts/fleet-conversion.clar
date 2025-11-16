
(define-map vehicles
  { vehicle-id: uint }
  {
    vin: (string-ascii 50),
    vehicle-type: (string-ascii 30),
    current-status: (string-ascii 20),
    owner: principal,
    acquisition-date: uint
  }
)

(define-map conversion-plans
  { plan-id: uint }
  {
    vehicle-id: uint,
    conversion-type: (string-ascii 50),
    tech-assessment: (string-ascii 100),
    target-fuel: (string-ascii 20),
    estimated-cost: uint,
    completion-date: uint,
    status: (string-ascii 20)
  }
)

(define-map infrastructure-readiness
  { location-id: uint }
  {
    location-name: (string-ascii 50),
    charging-stations: uint,
    fueling-ports: uint,
    infrastructure-type: (string-ascii 30),
    ready: bool
  }
)

(define-map implementation-stages
  { stage-id: uint }
  {
    vehicle-id: uint,
    stage-name: (string-ascii 50),
    progress-percent: uint,
    completed: bool
  }
)

(define-data-var vehicle-counter uint u0)
(define-data-var plan-counter uint u0)
(define-data-var stage-counter uint u0)
(define-data-var location-counter uint u0)
(define-data-var contract-manager principal tx-sender)

(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-VEHICLE-NOT-FOUND (err u404))
(define-constant ERR-PLAN-NOT-FOUND (err u405))
(define-constant ERR-INVALID-VEHICLE (err u400))
(define-constant ERR-PLAN-EXISTS (err u409))

(define-public (register-vehicle (vin (string-ascii 50)) (vehicle-type (string-ascii 30)))
  (let ((vehicle-id (var-get vehicle-counter)))
    (map-set vehicles
      { vehicle-id: vehicle-id }
      {
        vin: vin,
        vehicle-type: vehicle-type,
        current-status: "registered",
        owner: tx-sender,
        acquisition-date: u0
      }
    )
    (var-set vehicle-counter (+ vehicle-id u1))
    (ok vehicle-id)
  )
)

(define-public (create-conversion-plan (vehicle-id uint) (conversion-type (string-ascii 50)) (tech-assessment (string-ascii 100)) (target-fuel (string-ascii 20)) (estimated-cost uint))
  (let ((vehicle (map-get? vehicles { vehicle-id: vehicle-id })))
    (match vehicle
      vehicle-data
        (begin
          (asserts! (is-eq tx-sender (get owner vehicle-data)) ERR-UNAUTHORIZED)
          (let ((plan-id (var-get plan-counter)))
            (map-set conversion-plans
              { plan-id: plan-id }
              {
                vehicle-id: vehicle-id,
                conversion-type: conversion-type,
                tech-assessment: tech-assessment,
                target-fuel: target-fuel,
                estimated-cost: estimated-cost,
                completion-date: u0,
                status: "planning"
              }
            )
            (var-set plan-counter (+ plan-id u1))
            (ok plan-id)
          )
        )
      ERR-VEHICLE-NOT-FOUND
    )
  )
)

(define-public (register-infrastructure-location (location-name (string-ascii 50)) (charging-stations uint) (fueling-ports uint) (infrastructure-type (string-ascii 30)))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-manager)) ERR-UNAUTHORIZED)
    (let ((location-id (var-get location-counter)))
      (map-set infrastructure-readiness
        { location-id: location-id }
        {
          location-name: location-name,
          charging-stations: charging-stations,
          fueling-ports: fueling-ports,
          infrastructure-type: infrastructure-type,
          ready: (if (> (+ charging-stations fueling-ports) u0) true false)
        }
      )
      (var-set location-counter (+ location-id u1))
      (ok location-id)
    )
  )
)

(define-public (add-implementation-stage (vehicle-id uint) (stage-name (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-manager)) ERR-UNAUTHORIZED)
    (let ((stage-id (var-get stage-counter)))
      (map-set implementation-stages
        { stage-id: stage-id }
        {
          vehicle-id: vehicle-id,
          stage-name: stage-name,
          progress-percent: u0,
          completed: false
        }
      )
      (var-set stage-counter (+ stage-id u1))
      (ok stage-id)
    )
  )
)

(define-public (update-plan-status (plan-id uint) (new-status (string-ascii 20)))
  (let ((plan (map-get? conversion-plans { plan-id: plan-id })))
    (match plan
      plan-data
        (begin
          (asserts! (is-eq tx-sender (var-get contract-manager)) ERR-UNAUTHORIZED)
          (map-set conversion-plans
            { plan-id: plan-id }
            (merge plan-data { status: new-status })
          )
          (ok true)
        )
      ERR-PLAN-NOT-FOUND
    )
  )
)

(define-read-only (get-vehicle (vehicle-id uint))
  (map-get? vehicles { vehicle-id: vehicle-id })
)

(define-read-only (get-conversion-plan (plan-id uint))
  (map-get? conversion-plans { plan-id: plan-id })
)

(define-read-only (get-infrastructure (location-id uint))
  (map-get? infrastructure-readiness { location-id: location-id })
)

(define-read-only (get-implementation-stage (stage-id uint))
  (map-get? implementation-stages { stage-id: stage-id })
)

(define-read-only (get-vehicle-count)
  (var-get vehicle-counter)
)

