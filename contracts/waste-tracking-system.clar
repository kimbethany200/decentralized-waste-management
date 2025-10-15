;; Waste Tracking System Contract
;; Track waste generation, verify recycling activities, and monitor environmental impact

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u500))
(define-constant err-invalid-user (err u501))
(define-constant err-invalid-waste-type (err u502))
(define-constant err-waste-record-not-found (err u503))
(define-constant err-invalid-weight (err u504))
(define-constant err-already-processed (err u505))

;; Data Variables
(define-data-var next-waste-id uint u1)
(define-data-var next-user-id uint u1)
(define-data-var total-waste-tracked uint u0)
(define-data-var total-recycled-weight uint u0)

;; Data Maps
(define-map registered-users
  { user-id: uint }
  {
    user-address: principal,
    user-type: (string-ascii 20),
    location: (string-ascii 100),
    registration-date: uint,
    total-waste-generated: uint,
    recycling-score: uint,
    is-active: bool
  }
)

(define-map user-lookup
  { user-address: principal }
  { user-id: uint }
)

(define-map waste-records
  { waste-id: uint }
  {
    generator-id: uint,
    waste-type: (string-ascii 50),
    weight-kg: uint,
    generation-date: uint,
    location: (string-ascii 100),
    disposal-method: (string-ascii 50),
    processor-id: (optional uint),
    processing-date: (optional uint),
    recycling-verified: bool,
    environmental-impact: uint,
    carbon-footprint: uint
  }
)

(define-map waste-type-categories
  { waste-type: (string-ascii 50) }
  {
    category: (string-ascii 30),
    recyclable: bool,
    carbon-per-kg: uint,
    reward-rate: uint,
    processing-fee: uint
  }
)

(define-map environmental-metrics
  { user-id: uint }
  {
    total-waste-kg: uint,
    recycled-waste-kg: uint,
    carbon-saved-kg: uint,
    impact-score: uint,
    last-updated: uint
  }
)

;; Public Functions

;; Register user in the system
(define-public (register-user
  (user-type (string-ascii 20))
  (location (string-ascii 100)))
  (let
    (
      (user-id (var-get next-user-id))
    )
    (asserts! (is-none (map-get? user-lookup { user-address: tx-sender })) err-invalid-user)
    
    (map-set registered-users
      { user-id: user-id }
      {
        user-address: tx-sender,
        user-type: user-type,
        location: location,
        registration-date: block-height,
        total-waste-generated: u0,
        recycling-score: u0,
        is-active: true
      }
    )
    
    (map-set user-lookup
      { user-address: tx-sender }
      { user-id: user-id }
    )
    
    (var-set next-user-id (+ user-id u1))
    (ok user-id)
  )
)

;; Record waste generation
(define-public (record-waste
  (waste-type (string-ascii 50))
  (weight-kg uint)
  (location (string-ascii 100))
  (disposal-method (string-ascii 50)))
  (let
    (
      (waste-id (var-get next-waste-id))
      (user-lookup-data (unwrap! (map-get? user-lookup { user-address: tx-sender }) err-invalid-user))
      (user-id (get user-id user-lookup-data))
      (user-data (unwrap! (map-get? registered-users { user-id: user-id }) err-invalid-user))
      (waste-category (map-get? waste-type-categories { waste-type: waste-type }))
    )
    (asserts! (> weight-kg u0) err-invalid-weight)
    
    ;; Calculate environmental impact
    (let
      (
        (carbon-impact (if (is-some waste-category)
          (* weight-kg (get carbon-per-kg (unwrap-panic waste-category)))
          (* weight-kg u2) ;; Default carbon factor
        ))
      )
      (map-set waste-records
        { waste-id: waste-id }
        {
          generator-id: user-id,
          waste-type: waste-type,
          weight-kg: weight-kg,
          generation-date: block-height,
          location: location,
          disposal-method: disposal-method,
          processor-id: none,
          processing-date: none,
          recycling-verified: false,
          environmental-impact: u0,
          carbon-footprint: carbon-impact
        }
      )
      
      ;; Update user metrics
      (map-set registered-users
        { user-id: user-id }
        (merge user-data {
          total-waste-generated: (+ (get total-waste-generated user-data) weight-kg)
        })
      )
      
      ;; Update environmental metrics
      (let
        (
          (env-metrics (default-to
            { total-waste-kg: u0, recycled-waste-kg: u0, carbon-saved-kg: u0, impact-score: u0, last-updated: u0 }
            (map-get? environmental-metrics { user-id: user-id })
          ))
        )
        (map-set environmental-metrics
          { user-id: user-id }
          (merge env-metrics {
            total-waste-kg: (+ (get total-waste-kg env-metrics) weight-kg),
            last-updated: block-height
          })
        )
      )
      
      (var-set next-waste-id (+ waste-id u1))
      (var-set total-waste-tracked (+ (var-get total-waste-tracked) weight-kg))
      (ok waste-id)
    )
  )
)

;; Verify recycling activity
(define-public (verify-recycling
  (waste-id uint)
  (processor-id uint))
  (let
    (
      (waste-data (unwrap! (map-get? waste-records { waste-id: waste-id }) err-waste-record-not-found))
      (processor-lookup (map-get? user-lookup { user-address: tx-sender }))
    )
    (asserts! (not (get recycling-verified waste-data)) err-already-processed)
    (asserts! (is-some processor-lookup) err-invalid-user)
    
    ;; Update waste record
    (map-set waste-records
      { waste-id: waste-id }
      (merge waste-data {
        processor-id: (some processor-id),
        processing-date: (some block-height),
        recycling-verified: true,
        environmental-impact: (/ (get weight-kg waste-data) u2) ;; Impact reduction
      })
    )
    
    ;; Update recycling metrics
    (let
      (
        (generator-id (get generator-id waste-data))
        (weight (get weight-kg waste-data))
        (env-metrics (unwrap-panic (map-get? environmental-metrics { user-id: generator-id })))
      )
      (map-set environmental-metrics
        { user-id: generator-id }
        (merge env-metrics {
          recycled-waste-kg: (+ (get recycled-waste-kg env-metrics) weight),
          carbon-saved-kg: (+ (get carbon-saved-kg env-metrics) (/ (get carbon-footprint waste-data) u2)),
          impact-score: (+ (get impact-score env-metrics) u10),
          last-updated: block-height
        })
      )
    )
    
    (var-set total-recycled-weight (+ (var-get total-recycled-weight) (get weight-kg waste-data)))
    (ok true)
  )
)

;; Define waste type categories (admin only)
(define-public (define-waste-category
  (waste-type (string-ascii 50))
  (category (string-ascii 30))
  (recyclable bool)
  (carbon-per-kg uint)
  (reward-rate uint)
  (processing-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set waste-type-categories
      { waste-type: waste-type }
      {
        category: category,
        recyclable: recyclable,
        carbon-per-kg: carbon-per-kg,
        reward-rate: reward-rate,
        processing-fee: processing-fee
      }
    )
    (ok true)
  )
)

;; Read-only Functions

;; Get user details
(define-read-only (get-user (user-id uint))
  (map-get? registered-users { user-id: user-id })
)

;; Get user by address
(define-read-only (get-user-by-address (user-address principal))
  (match (map-get? user-lookup { user-address: user-address })
    lookup-data
    (map-get? registered-users { user-id: (get user-id lookup-data) })
    none
  )
)

;; Get waste record
(define-read-only (get-waste-record (waste-id uint))
  (map-get? waste-records { waste-id: waste-id })
)

;; Get environmental metrics
(define-read-only (get-environmental-metrics (user-id uint))
  (map-get? environmental-metrics { user-id: user-id })
)

;; Get waste category info
(define-read-only (get-waste-category (waste-type (string-ascii 50)))
  (map-get? waste-type-categories { waste-type: waste-type })
)

;; Get total system metrics
(define-read-only (get-system-metrics)
  {
    total-waste-tracked: (var-get total-waste-tracked),
    total-recycled-weight: (var-get total-recycled-weight),
    total-users: (- (var-get next-user-id) u1),
    total-waste-records: (- (var-get next-waste-id) u1),
    recycling-rate: (if (> (var-get total-waste-tracked) u0)
      (/ (* (var-get total-recycled-weight) u100) (var-get total-waste-tracked))
      u0
    )
  }
)

