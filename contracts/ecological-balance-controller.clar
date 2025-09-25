;; title: ecological-balance-controller
;; version: 1.0.0
;; summary: Monitors and adjusts the microbial ecosystem within reeds
;; description: Maintains optimal playing characteristics and prevents harmful bacterial growth

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-ecosystem-not-found (err u201))
(define-constant err-invalid-parameters (err u202))
(define-constant err-adjustment-failed (err u203))
(define-constant err-threshold-exceeded (err u204))
(define-constant err-unauthorized-access (err u205))
(define-constant err-ecosystem-unhealthy (err u206))
(define-constant max-ecosystems u20)
(define-constant optimal-ph-min u65)
(define-constant optimal-ph-max u75)
(define-constant optimal-temp-min u68)
(define-constant optimal-temp-max u72)
(define-constant harmful-bacteria-threshold u15)
(define-constant beneficial-bacteria-min u200)
(define-constant monitoring-interval u72) ;; ~12 hours

;; Data Variables
(define-data-var next-ecosystem-id uint u1)
(define-data-var next-monitoring-id uint u1)
(define-data-var next-adjustment-id uint u1)
(define-data-var total-active-ecosystems uint u0)
(define-data-var global-alert-level uint u0)
(define-data-var system-efficiency-rating uint u85)

;; Data Maps
(define-map ecosystem-environments
  { ecosystem-id: uint }
  {
    owner: principal,
    ph-level: uint,
    temperature: uint,
    humidity: uint,
    beneficial-bacteria-count: uint,
    harmful-bacteria-count: uint,
    nutrient-density: uint,
    oxygen-level: uint,
    last-monitored: uint,
    health-status: (string-ascii 20),
    active: bool
  }
)

(define-map monitoring-records
  { monitoring-id: uint }
  {
    ecosystem-id: uint,
    timestamp: uint,
    ph-reading: uint,
    temperature-reading: uint,
    bacteria-balance: uint,
    stability-index: uint,
    risk-assessment: (string-ascii 30),
    recommendations: (string-ascii 100)
  }
)

(define-map balance-adjustments
  { adjustment-id: uint }
  {
    ecosystem-id: uint,
    adjustment-type: (string-ascii 30),
    parameter-changed: (string-ascii 20),
    previous-value: uint,
    new-value: uint,
    adjustment-timestamp: uint,
    success: bool,
    notes: (string-ascii 80)
  }
)

(define-map ecosystem-thresholds
  { ecosystem-id: uint }
  {
    min-beneficial-bacteria: uint,
    max-harmful-bacteria: uint,
    min-ph: uint,
    max-ph: uint,
    min-temperature: uint,
    max-temperature: uint,
    alert-sensitivity: uint
  }
)

;; Private Functions
(define-private (is-contract-owner)
  (is-eq tx-sender contract-owner)
)

(define-private (calculate-health-status (ecosystem-id uint))
  (let (
    (ecosystem (unwrap! (map-get? ecosystem-environments { ecosystem-id: ecosystem-id }) "error"))
    (ph (get ph-level ecosystem))
    (temp (get temperature ecosystem))
    (beneficial (get beneficial-bacteria-count ecosystem))
    (harmful (get harmful-bacteria-count ecosystem))
  )
    (if (and 
          (and (>= ph optimal-ph-min) (<= ph optimal-ph-max))
          (and (>= temp optimal-temp-min) (<= temp optimal-temp-max))
          (>= beneficial beneficial-bacteria-min)
          (<= harmful harmful-bacteria-threshold)
        )
        "healthy"
        (if (or (> harmful harmful-bacteria-threshold) (< beneficial u100))
            "critical"
            "stable"
        )
    )
  )
)

(define-private (calculate-stability-index (ecosystem-id uint))
  (let (
    (ecosystem (unwrap! (map-get? ecosystem-environments { ecosystem-id: ecosystem-id }) u0))
    (ph-score (if (and (>= (get ph-level ecosystem) optimal-ph-min) 
                      (<= (get ph-level ecosystem) optimal-ph-max)) u25 u0))
    (temp-score (if (and (>= (get temperature ecosystem) optimal-temp-min) 
                        (<= (get temperature ecosystem) optimal-temp-max)) u25 u0))
    (bacteria-score (if (and (>= (get beneficial-bacteria-count ecosystem) beneficial-bacteria-min)
                            (<= (get harmful-bacteria-count ecosystem) harmful-bacteria-threshold)) u30 u0))
    (nutrient-score (if (> (get nutrient-density ecosystem) u50) u20 u10))
  )
    (+ ph-score temp-score bacteria-score nutrient-score)
  )
)

(define-private (assess-risk-level (stability-index uint))
  (if (>= stability-index u80)
      "low-risk"
      (if (>= stability-index u50)
          "medium-risk"
          "high-risk"
      )
  )
)

(define-private (generate-recommendations (ecosystem-id uint) (risk-level (string-ascii 30)))
  (if (is-eq risk-level "high-risk")
      "Immediate intervention required"
      (if (is-eq risk-level "medium-risk")
          "Monitor closely and adjust"
          "Maintain current conditions"
      )
  )
)

(define-private (validate-ecosystem-owner (ecosystem-id uint) (caller principal))
  (let (
    (ecosystem (unwrap! (map-get? ecosystem-environments { ecosystem-id: ecosystem-id }) false))
  )
    (is-eq caller (get owner ecosystem))
  )
)

;; Public Functions
(define-public (initialize-ecosystem
    (ph-level uint)
    (temperature uint)
    (humidity uint)
    (beneficial-count uint)
    (harmful-count uint)
    (nutrient-density uint)
    (oxygen-level uint)
  )
  (let (
    (ecosystem-id (var-get next-ecosystem-id))
    (health-status (if (and (<= harmful-count harmful-bacteria-threshold)
                           (>= beneficial-count beneficial-bacteria-min))
                       "healthy" "needs-attention"))
  )
    (asserts! (< (var-get total-active-ecosystems) max-ecosystems) err-threshold-exceeded)
    (asserts! (and (> ph-level u0) (<= ph-level u140)) err-invalid-parameters)
    (asserts! (and (> temperature u32) (<= temperature u100)) err-invalid-parameters)
    (asserts! (<= humidity u100) err-invalid-parameters)
    
    (map-set ecosystem-environments
      { ecosystem-id: ecosystem-id }
      {
        owner: tx-sender,
        ph-level: ph-level,
        temperature: temperature,
        humidity: humidity,
        beneficial-bacteria-count: beneficial-count,
        harmful-bacteria-count: harmful-count,
        nutrient-density: nutrient-density,
        oxygen-level: oxygen-level,
        last-monitored: stacks-block-height,
        health-status: health-status,
        active: true
      }
    )
    
    (map-set ecosystem-thresholds
      { ecosystem-id: ecosystem-id }
      {
        min-beneficial-bacteria: beneficial-bacteria-min,
        max-harmful-bacteria: harmful-bacteria-threshold,
        min-ph: optimal-ph-min,
        max-ph: optimal-ph-max,
        min-temperature: optimal-temp-min,
        max-temperature: optimal-temp-max,
        alert-sensitivity: u75
      }
    )
    
    (var-set next-ecosystem-id (+ ecosystem-id u1))
    (var-set total-active-ecosystems (+ (var-get total-active-ecosystems) u1))
    (ok ecosystem-id)
  )
)

(define-public (monitor-ecosystem (ecosystem-id uint))
  (let (
    (ecosystem (unwrap! (map-get? ecosystem-environments { ecosystem-id: ecosystem-id }) err-ecosystem-not-found))
    (monitoring-id (var-get next-monitoring-id))
    (stability-index (calculate-stability-index ecosystem-id))
    (risk-level (assess-risk-level stability-index))
    (recommendations (generate-recommendations ecosystem-id risk-level))
  )
    (asserts! (get active ecosystem) err-ecosystem-not-found)
    (asserts! (validate-ecosystem-owner ecosystem-id tx-sender) err-unauthorized-access)
    
    (let (
      (bacteria-balance (if (> (get beneficial-bacteria-count ecosystem) 
                              (get harmful-bacteria-count ecosystem)) u1 u0))
    )
      (map-set monitoring-records
        { monitoring-id: monitoring-id }
        {
          ecosystem-id: ecosystem-id,
          timestamp: stacks-block-height,
          ph-reading: (get ph-level ecosystem),
          temperature-reading: (get temperature ecosystem),
          bacteria-balance: bacteria-balance,
          stability-index: stability-index,
          risk-assessment: risk-level,
          recommendations: recommendations
        }
      )
      
      (map-set ecosystem-environments
        { ecosystem-id: ecosystem-id }
        (merge ecosystem {
          last-monitored: stacks-block-height,
          health-status: (calculate-health-status ecosystem-id)
        })
      )
      
      (var-set next-monitoring-id (+ monitoring-id u1))
      (ok monitoring-id)
    )
  )
)

(define-public (adjust-ph-level (ecosystem-id uint) (target-ph uint))
  (let (
    (ecosystem (unwrap! (map-get? ecosystem-environments { ecosystem-id: ecosystem-id }) err-ecosystem-not-found))
    (adjustment-id (var-get next-adjustment-id))
    (current-ph (get ph-level ecosystem))
  )
    (asserts! (validate-ecosystem-owner ecosystem-id tx-sender) err-unauthorized-access)
    (asserts! (and (>= target-ph optimal-ph-min) (<= target-ph optimal-ph-max)) err-invalid-parameters)
    (asserts! (get active ecosystem) err-ecosystem-not-found)
    
    (map-set balance-adjustments
      { adjustment-id: adjustment-id }
      {
        ecosystem-id: ecosystem-id,
        adjustment-type: "ph-modification",
        parameter-changed: "ph-level",
        previous-value: current-ph,
        new-value: target-ph,
        adjustment-timestamp: stacks-block-height,
        success: true,
        notes: "pH level adjusted for optimal balance"
      }
    )
    
    (map-set ecosystem-environments
      { ecosystem-id: ecosystem-id }
      (merge ecosystem {
        ph-level: target-ph,
        health-status: (calculate-health-status ecosystem-id)
      })
    )
    
    (var-set next-adjustment-id (+ adjustment-id u1))
    (ok adjustment-id)
  )
)

(define-public (control-harmful-bacteria (ecosystem-id uint) (reduction-amount uint))
  (let (
    (ecosystem (unwrap! (map-get? ecosystem-environments { ecosystem-id: ecosystem-id }) err-ecosystem-not-found))
    (current-harmful (get harmful-bacteria-count ecosystem))
    (adjustment-id (var-get next-adjustment-id))
  )
    (asserts! (validate-ecosystem-owner ecosystem-id tx-sender) err-unauthorized-access)
    (asserts! (<= reduction-amount current-harmful) err-invalid-parameters)
    (asserts! (get active ecosystem) err-ecosystem-not-found)
    
    (let (
      (new-harmful-count (- current-harmful reduction-amount))
    )
      (map-set balance-adjustments
        { adjustment-id: adjustment-id }
        {
          ecosystem-id: ecosystem-id,
          adjustment-type: "bacteria-control",
          parameter-changed: "harmful-bacteria",
          previous-value: current-harmful,
          new-value: new-harmful-count,
          adjustment-timestamp: stacks-block-height,
          success: true,
          notes: "Harmful bacteria population reduced"
        }
      )
      
      (map-set ecosystem-environments
        { ecosystem-id: ecosystem-id }
        (merge ecosystem {
          harmful-bacteria-count: new-harmful-count,
          health-status: (calculate-health-status ecosystem-id)
        })
      )
      
      (var-set next-adjustment-id (+ adjustment-id u1))
      (ok new-harmful-count)
    )
  )
)

(define-public (boost-beneficial-bacteria (ecosystem-id uint) (increase-amount uint))
  (let (
    (ecosystem (unwrap! (map-get? ecosystem-environments { ecosystem-id: ecosystem-id }) err-ecosystem-not-found))
    (current-beneficial (get beneficial-bacteria-count ecosystem))
    (adjustment-id (var-get next-adjustment-id))
  )
    (asserts! (validate-ecosystem-owner ecosystem-id tx-sender) err-unauthorized-access)
    (asserts! (> increase-amount u0) err-invalid-parameters)
    (asserts! (get active ecosystem) err-ecosystem-not-found)
    
    (let (
      (new-beneficial-count (+ current-beneficial increase-amount))
    )
      (map-set balance-adjustments
        { adjustment-id: adjustment-id }
        {
          ecosystem-id: ecosystem-id,
          adjustment-type: "bacteria-enhancement",
          parameter-changed: "beneficial-bacteria",
          previous-value: current-beneficial,
          new-value: new-beneficial-count,
          adjustment-timestamp: stacks-block-height,
          success: true,
          notes: "Beneficial bacteria population increased"
        }
      )
      
      (map-set ecosystem-environments
        { ecosystem-id: ecosystem-id }
        (merge ecosystem {
          beneficial-bacteria-count: new-beneficial-count,
          health-status: (calculate-health-status ecosystem-id)
        })
      )
      
      (var-set next-adjustment-id (+ adjustment-id u1))
      (ok new-beneficial-count)
    )
  )
)

;; Read-only Functions
(define-read-only (get-ecosystem-info (ecosystem-id uint))
  (map-get? ecosystem-environments { ecosystem-id: ecosystem-id })
)

(define-read-only (get-monitoring-record (monitoring-id uint))
  (map-get? monitoring-records { monitoring-id: monitoring-id })
)

(define-read-only (get-adjustment-record (adjustment-id uint))
  (map-get? balance-adjustments { adjustment-id: adjustment-id })
)

(define-read-only (get-ecosystem-thresholds (ecosystem-id uint))
  (map-get? ecosystem-thresholds { ecosystem-id: ecosystem-id })
)

(define-read-only (get-system-overview)
  {
    total-ecosystems: (- (var-get next-ecosystem-id) u1),
    active-ecosystems: (var-get total-active-ecosystems),
    global-alert-level: (var-get global-alert-level),
    system-efficiency: (var-get system-efficiency-rating)
  }
)
