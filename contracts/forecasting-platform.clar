;; Demand Planning Forecasting Platform Contract
;; Manages historical analysis, predictive modeling, collaborative planning, and accuracy measurement

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u400))
(define-constant ERR-FORECAST-NOT-FOUND (err u401))
(define-constant ERR-MODEL-NOT-FOUND (err u402))
(define-constant ERR-INVALID-PERIOD (err u403))
(define-constant ERR-INVALID-ACCURACY (err u404))
(define-constant ERR-COLLABORATION-DENIED (err u405))

;; Data variables
(define-data-var platform-owner principal tx-sender)
(define-data-var forecast-counter uint u0)
(define-data-var model-counter uint u0)
(define-data-var historical-counter uint u0)

;; Data maps
(define-map forecasting-models
  uint
  {
    model-name: (string-ascii 40),
    algorithm-type: (string-ascii 20),
    accuracy-rating: uint,
    data-points-required: uint,
    created-by: principal,
    validation-status: (string-ascii 15),
    last-updated: uint
  }
)

(define-map demand-forecasts
  uint
  {
    product-category: (string-ascii 30),
    forecast-period: (string-ascii 15),
    predicted-demand: uint,
    confidence-level: uint,
    model-used: uint,
    created-by: principal,
    collaboration-enabled: bool,
    status: (string-ascii 15),
    created-at: uint
  }
)

(define-map historical-data
  uint
  {
    period: (string-ascii 15),
    product-category: (string-ascii 30),
    actual-demand: uint,
    external-factors: (string-ascii 50),
    recorded-at: uint,
    data-quality: uint
  }
)

(define-map forecast-collaborators
  { forecast-id: uint, collaborator: principal }
  {
    role: (string-ascii 20),
    contribution-weight: uint,
    last-input: uint,
    approved: bool
  }
)

(define-map accuracy-measurements
  { forecast-id: uint, measurement-period: uint }
  {
    predicted-value: uint,
    actual-value: uint,
    accuracy-percentage: uint,
    variance-explanation: (string-ascii 60),
    measured-at: uint
  }
)

;; Private functions
(define-private (is-owner (caller principal))
  (is-eq caller (var-get platform-owner))
)

(define-private (calculate-accuracy (predicted uint) (actual uint))
  (let ((difference (if (> predicted actual) 
                       (- predicted actual) 
                       (- actual predicted)))
        (base-value (if (> actual u0) actual u1)))
    (if (> difference base-value)
        u0
        (- u100 (* (/ difference base-value) u100))
    )
  )
)

;; Public functions
(define-public (create-forecasting-model 
                 (model-name (string-ascii 40))
                 (algorithm-type (string-ascii 20))
                 (data-points-required uint))
  (let ((model-id (+ (var-get model-counter) u1)))
    (asserts! (is-owner tx-sender) ERR-NOT-AUTHORIZED)
    
    (map-set forecasting-models model-id
      {
        model-name: model-name,
        algorithm-type: algorithm-type,
        accuracy-rating: u0,
        data-points-required: data-points-required,
        created-by: tx-sender,
        validation-status: "pending",
        last-updated: stacks-block-height
      }
    )
    
    (var-set model-counter model-id)
    (ok model-id)
  )
)

(define-public (add-historical-data 
                 (period (string-ascii 15))
                 (product-category (string-ascii 30))
                 (actual-demand uint)
                 (external-factors (string-ascii 50)))
  (let ((data-id (+ (var-get historical-counter) u1)))
    (asserts! (is-owner tx-sender) ERR-NOT-AUTHORIZED)
    
    (map-set historical-data data-id
      {
        period: period,
        product-category: product-category,
        actual-demand: actual-demand,
        external-factors: external-factors,
        recorded-at: stacks-block-height,
        data-quality: u8
      }
    )
    
    (var-set historical-counter data-id)
    (ok data-id)
  )
)

(define-public (create-demand-forecast 
                 (product-category (string-ascii 30))
                 (forecast-period (string-ascii 15))
                 (predicted-demand uint)
                 (confidence-level uint)
                 (model-used uint)
                 (collaboration-enabled bool))
  (let ((forecast-id (+ (var-get forecast-counter) u1)))
    (asserts! (is-some (map-get? forecasting-models model-used)) ERR-MODEL-NOT-FOUND)
    (asserts! (<= confidence-level u100) ERR-INVALID-ACCURACY)
    
    (map-set demand-forecasts forecast-id
      {
        product-category: product-category,
        forecast-period: forecast-period,
        predicted-demand: predicted-demand,
        confidence-level: confidence-level,
        model-used: model-used,
        created-by: tx-sender,
        collaboration-enabled: collaboration-enabled,
        status: "active",
        created-at: stacks-block-height
      }
    )
    
    (var-set forecast-counter forecast-id)
    (ok forecast-id)
  )
)

(define-public (add-collaborator 
                 (forecast-id uint)
                 (collaborator principal)
                 (role (string-ascii 20))
                 (contribution-weight uint))
  (let ((forecast (unwrap! (map-get? demand-forecasts forecast-id) ERR-FORECAST-NOT-FOUND)))
    (asserts! (or (is-owner tx-sender) 
                  (is-eq tx-sender (get created-by forecast))) ERR-NOT-AUTHORIZED)
    (asserts! (get collaboration-enabled forecast) ERR-COLLABORATION-DENIED)
    (asserts! (<= contribution-weight u100) ERR-INVALID-ACCURACY)
    
    (map-set forecast-collaborators { forecast-id: forecast-id, collaborator: collaborator }
      {
        role: role,
        contribution-weight: contribution-weight,
        last-input: stacks-block-height,
        approved: true
      }
    )
    (ok true)
  )
)

(define-public (update-forecast-accuracy 
                 (forecast-id uint)
                 (actual-value uint))
  (let ((forecast (unwrap! (map-get? demand-forecasts forecast-id) ERR-FORECAST-NOT-FOUND))
        (predicted-value (get predicted-demand forecast))
        (accuracy (calculate-accuracy predicted-value actual-value)))
    
    (asserts! (is-owner tx-sender) ERR-NOT-AUTHORIZED)
    
    (map-set accuracy-measurements 
      { forecast-id: forecast-id, measurement-period: stacks-block-height }
      {
        predicted-value: predicted-value,
        actual-value: actual-value,
        accuracy-percentage: accuracy,
        variance-explanation: "Measured against actual demand",
        measured-at: stacks-block-height
      }
    )
    (ok accuracy)
  )
)

(define-public (validate-model (model-id uint) (new-accuracy uint))
  (let ((model (unwrap! (map-get? forecasting-models model-id) ERR-MODEL-NOT-FOUND)))
    (asserts! (is-owner tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-accuracy u100) ERR-INVALID-ACCURACY)
    
    (map-set forecasting-models model-id
      (merge model { 
        accuracy-rating: new-accuracy,
        validation-status: "validated",
        last-updated: stacks-block-height
      })
    )
    (ok true)
  )
)

(define-public (update-forecast-status 
                 (forecast-id uint)
                 (new-status (string-ascii 15)))
  (let ((forecast (unwrap! (map-get? demand-forecasts forecast-id) ERR-FORECAST-NOT-FOUND)))
    (asserts! (or (is-owner tx-sender)
                  (is-eq tx-sender (get created-by forecast))) ERR-NOT-AUTHORIZED)
    
    (map-set demand-forecasts forecast-id
      (merge forecast { status: new-status })
    )
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-forecast (forecast-id uint))
  (map-get? demand-forecasts forecast-id)
)

(define-read-only (get-model (model-id uint))
  (map-get? forecasting-models model-id)
)

(define-read-only (get-historical-data (data-id uint))
  (map-get? historical-data data-id)
)

(define-read-only (get-accuracy-measurement (forecast-id uint) (period uint))
  (map-get? accuracy-measurements { forecast-id: forecast-id, measurement-period: period })
)

(define-read-only (get-collaborator-info (forecast-id uint) (collaborator principal))
  (map-get? forecast-collaborators { forecast-id: forecast-id, collaborator: collaborator })
)

(define-read-only (get-platform-summary)
  {
    owner: (var-get platform-owner),
    total-forecasts: (var-get forecast-counter),
    total-models: (var-get model-counter),
    total-historical-records: (var-get historical-counter)
  }
)


;; title: forecasting-platform
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

