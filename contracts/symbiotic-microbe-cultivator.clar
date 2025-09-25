;; title: symbiotic-microbe-cultivator
;; version: 1.0.0
;; summary: Biotechnology system that breeds and maintains beneficial bacteria and fungi
;; description: Enhances reed performance and prevents degradation through symbiotic microorganisms

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-invalid-microbe (err u101))
(define-constant err-insufficient-resources (err u102))
(define-constant err-microbe-not-found (err u103))
(define-constant err-breeding-failed (err u104))
(define-constant err-cultivation-limit (err u105))
(define-constant err-invalid-parameters (err u106))
(define-constant max-microbe-types u10)
(define-constant max-population-per-type u1000)
(define-constant breeding-cycle-blocks u144) ;; ~24 hours
(define-constant optimal-moisture-range u50)
(define-constant optimal-flexibility-range u75)

;; Data Variables
(define-data-var next-microbe-id uint u1)
(define-data-var next-session-id uint u1)
(define-data-var next-metric-id uint u1)
(define-data-var total-active-microbes uint u0)
(define-data-var system-resource-pool uint u10000)
(define-data-var breeding-success-rate uint u80)

;; Data Maps
(define-map microbe-types 
  { microbe-id: uint }
  {
    name: (string-ascii 64),
    population: uint,
    growth-rate: uint,
    moisture-contribution: uint,
    flexibility-contribution: uint,
    breeding-efficiency: uint,
    last-breeding-block: uint,
    active: bool
  }
)

(define-map cultivation-sessions
  { session-id: uint }
  {
    owner: principal,
    start-block: uint,
    duration-blocks: uint,
    target-microbes: (list 10 uint),
    resource-investment: uint,
    performance-target: uint,
    active: bool
  }
)

(define-map performance-metrics
  { metric-id: uint }
  {
    moisture-level: uint,
    flexibility-level: uint,
    tonal-quality: uint,
    degradation-resistance: uint,
    overall-score: uint,
    measurement-block: uint
  }
)

;; Private Functions
(define-private (is-contract-owner)
  (is-eq tx-sender contract-owner)
)

(define-private (calculate-breeding-success (microbe-id uint) (resources uint))
  (let (
    (microbe (unwrap! (map-get? microbe-types { microbe-id: microbe-id }) u0))
    (efficiency (get breeding-efficiency microbe))
    (base-rate (var-get breeding-success-rate))
  )
    (if (> resources u100)
        (+ base-rate (* efficiency u2))
        (- base-rate u10)
    )
  )
)

(define-private (update-performance-metrics (moisture uint) (flexibility uint))
  (let (
    (tonal-quality (+ (* moisture u2) flexibility))
    (degradation-resistance (+ moisture (* flexibility u3)))
    (overall-score (/ (+ moisture flexibility tonal-quality degradation-resistance) u4))
    (metric-id (var-get next-metric-id))
  )
    (map-set performance-metrics
      { metric-id: metric-id }
      {
        moisture-level: moisture,
        flexibility-level: flexibility,
        tonal-quality: tonal-quality,
        degradation-resistance: degradation-resistance,
        overall-score: overall-score,
        measurement-block: stacks-block-height
      }
    )
    (var-set next-metric-id (+ metric-id u1))
    overall-score
  )
)

(define-private (validate-breeding-cycle (microbe-id uint))
  (let (
    (microbe (unwrap! (map-get? microbe-types { microbe-id: microbe-id }) false))
    (last-breeding (get last-breeding-block microbe))
    (blocks-passed (- stacks-block-height last-breeding))
  )
    (>= blocks-passed breeding-cycle-blocks)
  )
)

(define-private (calculate-microbe-moisture (microbe-id uint) (accumulator uint))
  (match (map-get? microbe-types { microbe-id: microbe-id })
    microbe (+ accumulator (get moisture-contribution microbe))
    accumulator
  )
)

(define-private (calculate-microbe-flexibility (microbe-id uint) (accumulator uint))
  (match (map-get? microbe-types { microbe-id: microbe-id })
    microbe (+ accumulator (get flexibility-contribution microbe))
    accumulator
  )
)

;; Public Functions
(define-public (initialize-microbe-type 
    (name (string-ascii 64))
    (growth-rate uint)
    (moisture-contrib uint)
    (flexibility-contrib uint)
    (breeding-eff uint)
  )
  (let (
    (microbe-id (var-get next-microbe-id))
  )
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (< (var-get total-active-microbes) max-microbe-types) err-cultivation-limit)
    (asserts! (and (> growth-rate u0) (<= growth-rate u100)) err-invalid-parameters)
    (asserts! (and (> breeding-eff u0) (<= breeding-eff u100)) err-invalid-parameters)
    
    (map-set microbe-types
      { microbe-id: microbe-id }
      {
        name: name,
        population: u0,
        growth-rate: growth-rate,
        moisture-contribution: moisture-contrib,
        flexibility-contribution: flexibility-contrib,
        breeding-efficiency: breeding-eff,
        last-breeding-block: stacks-block-height,
        active: true
      }
    )
    (var-set next-microbe-id (+ microbe-id u1))
    (var-set total-active-microbes (+ (var-get total-active-microbes) u1))
    (ok microbe-id)
  )
)

(define-public (breed-microbes (microbe-id uint) (target-population uint) (resource-allocation uint))
  (let (
    (microbe (unwrap! (map-get? microbe-types { microbe-id: microbe-id }) err-microbe-not-found))
    (available-resources (var-get system-resource-pool))
    (success-rate (calculate-breeding-success microbe-id resource-allocation))
  )
    (asserts! (get active microbe) err-invalid-microbe)
    (asserts! (validate-breeding-cycle microbe-id) err-breeding-failed)
    (asserts! (<= target-population max-population-per-type) err-invalid-parameters)
    (asserts! (<= resource-allocation available-resources) err-insufficient-resources)
    
    (if (> success-rate u70)
        (begin
          (map-set microbe-types
            { microbe-id: microbe-id }
            (merge microbe {
              population: target-population,
              last-breeding-block: stacks-block-height
            })
          )
          (var-set system-resource-pool (- available-resources resource-allocation))
          (ok target-population)
        )
        err-breeding-failed
    )
  )
)

(define-public (start-cultivation-session 
    (duration-blocks uint)
    (target-microbes (list 10 uint))
    (resource-investment uint)
    (performance-target uint)
  )
  (let (
    (session-id (var-get next-session-id))
    (available-resources (var-get system-resource-pool))
  )
    (asserts! (<= resource-investment available-resources) err-insufficient-resources)
    (asserts! (> duration-blocks u0) err-invalid-parameters)
    (asserts! (> performance-target u0) err-invalid-parameters)
    
    (map-set cultivation-sessions
      { session-id: session-id }
      {
        owner: tx-sender,
        start-block: stacks-block-height,
        duration-blocks: duration-blocks,
        target-microbes: target-microbes,
        resource-investment: resource-investment,
        performance-target: performance-target,
        active: true
      }
    )
    (var-set next-session-id (+ session-id u1))
    (var-set system-resource-pool (- available-resources resource-investment))
    (ok session-id)
  )
)

(define-public (measure-performance (session-id uint))
  (let (
    (session (unwrap! (map-get? cultivation-sessions { session-id: session-id }) err-invalid-parameters))
    (target-microbes (get target-microbes session))
    (total-moisture (fold calculate-microbe-moisture target-microbes u0))
    (total-flexibility (fold calculate-microbe-flexibility target-microbes u0))
  )
    (asserts! (get active session) err-invalid-parameters)
    (asserts! (is-eq tx-sender (get owner session)) err-owner-only)
    
    (let (
      (performance-score (update-performance-metrics total-moisture total-flexibility))
    )
      (ok performance-score)
    )
  )
)

;; Read-only Functions
(define-read-only (get-microbe-info (microbe-id uint))
  (map-get? microbe-types { microbe-id: microbe-id })
)

(define-read-only (get-cultivation-session (session-id uint))
  (map-get? cultivation-sessions { session-id: session-id })
)

(define-read-only (get-performance-metrics (metric-id uint))
  (map-get? performance-metrics { metric-id: metric-id })
)

(define-read-only (get-system-status)
  {
    total-microbe-types: (- (var-get next-microbe-id) u1),
    active-microbes: (var-get total-active-microbes),
    resource-pool: (var-get system-resource-pool),
    breeding-success-rate: (var-get breeding-success-rate)
  }
)
