;; Lifecycle Tracker Contract
;; Track product lifecycles, material flows, recycling networks, calculate resource efficiency,
;; and optimize waste reduction strategies for circular economy implementation

;; Constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-PRODUCT-NOT-FOUND (err u101))
(define-constant ERR-MATERIAL-NOT-FOUND (err u102))
(define-constant ERR-INVALID-STAGE (err u103))
(define-constant ERR-INVALID-EFFICIENCY (err u104))
(define-constant ERR-RECYCLER-NOT-FOUND (err u105))
(define-constant ERR-ALREADY-EXISTS (err u106))

(define-constant CONTRACT-OWNER tx-sender)
(define-constant MAX-EFFICIENCY-SCORE u100)
(define-constant MIN-EFFICIENCY-SCORE u1)
(define-constant CIRCULAR-THRESHOLD u75)

;; Lifecycle stages
(define-constant STAGE-DESIGN "design")
(define-constant STAGE-PRODUCTION "production")
(define-constant STAGE-DISTRIBUTION "distribution")
(define-constant STAGE-USE "use")
(define-constant STAGE-REUSE "reuse")
(define-constant STAGE-RECYCLE "recycle")
(define-constant STAGE-DISPOSAL "disposal")

;; Data Structures
(define-map product-lifecycles
  { product-id: uint }
  {
    manufacturer: principal,
    product-name: (string-ascii 100),
    category: (string-ascii 50),
    current-stage: (string-ascii 20),
    materials: (list 10 (string-ascii 30)),
    sustainability-score: uint,
    circular-rate: uint,
    carbon-footprint: uint,
    created-at: uint,
    updated-at: uint
  }
)

(define-map material-flows
  { flow-id: uint }
  {
    product-id: uint,
    material-type: (string-ascii 30),
    quantity: uint,
    source: (string-ascii 100),
    destination: (string-ascii 100),
    stage: (string-ascii 20),
    efficiency-score: uint,
    waste-generated: uint,
    timestamp: uint
  }
)

(define-map recycling-networks
  { network-id: uint }
  {
    operator: principal,
    network-name: (string-ascii 100),
    location: (string-ascii 100),
    capacity: uint,
    materials-accepted: (list 20 (string-ascii 30)),
    processing-rate: uint,
    efficiency-rating: uint,
    active: bool,
    registered-at: uint
  }
)

(define-map resource-efficiency
  { efficiency-id: uint }
  {
    entity: principal,
    period: uint,
    material-usage: uint,
    waste-generated: uint,
    recycled-content: uint,
    efficiency-score: uint,
    improvement-rate: int,
    circular-practices: (list 5 (string-ascii 50)),
    calculated-at: uint
  }
)

(define-map waste-patterns
  { pattern-id: uint }
  {
    product-category: (string-ascii 50),
    waste-type: (string-ascii 30),
    quantity: uint,
    source-stage: (string-ascii 20),
    reduction-potential: uint,
    prevention-strategies: (string-ascii 200),
    analyzed-at: uint
  }
)

(define-map manufacturer-profiles
  { manufacturer: principal }
  {
    company-name: (string-ascii 100),
    products-registered: uint,
    avg-sustainability-score: uint,
    circular-adoption-rate: uint,
    total-materials-tracked: uint,
    waste-reduction-achieved: uint,
    verified: bool,
    joined-at: uint
  }
)

;; Data Variables
(define-data-var next-product-id uint u1)
(define-data-var next-flow-id uint u1)
(define-data-var next-network-id uint u1)
(define-data-var next-efficiency-id uint u1)
(define-data-var next-pattern-id uint u1)
(define-data-var total-products-tracked uint u0)
(define-data-var total-materials-processed uint u0)
(define-data-var platform-circular-rate uint u0)

;; Private Functions
(define-private (is-authorized (caller principal))
  (or (is-eq caller CONTRACT-OWNER)
      (is-some (map-get? manufacturer-profiles { manufacturer: caller }))
      (is-some (map-get? recycling-networks { network-id: u1 }))))

(define-private (calculate-sustainability-score (materials (list 10 (string-ascii 30))) (efficiency uint) (waste uint))
  (let ((material-score (if (> (len materials) u5) u30 (* (len materials) u6)))
        (efficiency-score (/ (* efficiency u40) MAX-EFFICIENCY-SCORE))
        (waste-score (- u30 (/ (* waste u30) u100))))
    (+ material-score efficiency-score waste-score)))

(define-private (calculate-circular-rate (reused uint) (recycled uint) (total uint))
  (if (> total u0)
    (/ (* (+ reused recycled) u100) total)
    u0))

(define-private (determine-efficiency-grade (score uint))
  (if (>= score u90) "excellent"
    (if (>= score CIRCULAR-THRESHOLD) "good"
      (if (>= score u50) "average" "poor"))))

(define-private (update-manufacturer-stats (manufacturer principal) (sustainability uint))
  (match (map-get? manufacturer-profiles { manufacturer: manufacturer })
    profile (let ((new-avg (/ (+ (* (get avg-sustainability-score profile) 
                                  (get products-registered profile)) sustainability)
                             (+ (get products-registered profile) u1))))
              (map-set manufacturer-profiles
                { manufacturer: manufacturer }
                (merge profile {
                  products-registered: (+ (get products-registered profile) u1),
                  avg-sustainability-score: new-avg
                })))
    false))

;; Public Functions

;; Register manufacturer profile
(define-public (register-manufacturer (company-name (string-ascii 100)))
  (let ((caller tx-sender))
    (asserts! (is-none (map-get? manufacturer-profiles { manufacturer: caller })) ERR-ALREADY-EXISTS)
    (map-set manufacturer-profiles
      { manufacturer: caller }
      {
        company-name: company-name,
        products-registered: u0,
        avg-sustainability-score: u50,
        circular-adoption-rate: u0,
        total-materials-tracked: u0,
        waste-reduction-achieved: u0,
        verified: false,
        joined-at: block-height
      })
    (ok caller)))

;; Register product lifecycle
(define-public (register-product 
                (product-name (string-ascii 100))
                (category (string-ascii 50))
                (materials (list 10 (string-ascii 30)))
                (initial-efficiency uint))
  (let ((product-id (var-get next-product-id))
        (caller tx-sender))
    (asserts! (is-authorized caller) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= initial-efficiency MIN-EFFICIENCY-SCORE) 
                   (<= initial-efficiency MAX-EFFICIENCY-SCORE)) ERR-INVALID-EFFICIENCY)
    (let ((sustainability (calculate-sustainability-score materials initial-efficiency u10)))
      (map-set product-lifecycles
        { product-id: product-id }
        {
          manufacturer: caller,
          product-name: product-name,
          category: category,
          current-stage: STAGE-DESIGN,
          materials: materials,
          sustainability-score: sustainability,
          circular-rate: u0,
          carbon-footprint: u50, ;; Default carbon footprint
          created-at: block-height,
          updated-at: block-height
        })
      (update-manufacturer-stats caller sustainability)
      (var-set next-product-id (+ product-id u1))
      (var-set total-products-tracked (+ (var-get total-products-tracked) u1))
      (ok product-id))))

;; Track material flow
(define-public (track-material-flow 
                (product-id uint)
                (material-type (string-ascii 30))
                (quantity uint)
                (source (string-ascii 100))
                (destination (string-ascii 100))
                (stage (string-ascii 20))
                (efficiency-score uint)
                (waste-generated uint))
  (let ((flow-id (var-get next-flow-id))
        (caller tx-sender))
    (asserts! (is-authorized caller) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? product-lifecycles { product-id: product-id })) ERR-PRODUCT-NOT-FOUND)
    (asserts! (<= efficiency-score MAX-EFFICIENCY-SCORE) ERR-INVALID-EFFICIENCY)
    (map-set material-flows
      { flow-id: flow-id }
      {
        product-id: product-id,
        material-type: material-type,
        quantity: quantity,
        source: source,
        destination: destination,
        stage: stage,
        efficiency-score: efficiency-score,
        waste-generated: waste-generated,
        timestamp: block-height
      })
    ;; Update product stage if different
    (match (map-get? product-lifecycles { product-id: product-id })
      product (if (not (is-eq stage (get current-stage product)))
                (map-set product-lifecycles
                  { product-id: product-id }
                  (merge product {
                    current-stage: stage,
                    updated-at: block-height
                  }))
                false)
      false)
    (var-set next-flow-id (+ flow-id u1))
    (var-set total-materials-processed (+ (var-get total-materials-processed) quantity))
    (ok flow-id)))

;; Calculate resource efficiency
(define-public (calculate-efficiency 
                (entity principal)
                (period uint)
                (material-usage uint)
                (waste-generated uint)
                (recycled-content uint)
                (circular-practices (list 5 (string-ascii 50))))
  (let ((efficiency-id (var-get next-efficiency-id))
        (caller tx-sender))
    (asserts! (is-authorized caller) ERR-NOT-AUTHORIZED)
    (let ((efficiency-score (if (> material-usage u0)
                              (/ (* (- material-usage waste-generated) u100) material-usage)
                              u0))
          (improvement-rate (to-int (- efficiency-score u50))))
      (map-set resource-efficiency
        { efficiency-id: efficiency-id }
        {
          entity: entity,
          period: period,
          material-usage: material-usage,
          waste-generated: waste-generated,
          recycled-content: recycled-content,
          efficiency-score: efficiency-score,
          improvement-rate: improvement-rate,
          circular-practices: circular-practices,
          calculated-at: block-height
        })
      (var-set next-efficiency-id (+ efficiency-id u1))
      (ok efficiency-score))))

;; Coordinate recycling network
(define-public (coordinate-recycling 
                (network-name (string-ascii 100))
                (location (string-ascii 100))
                (capacity uint)
                (materials-accepted (list 20 (string-ascii 30)))
                (processing-rate uint))
  (let ((network-id (var-get next-network-id))
        (caller tx-sender))
    (map-set recycling-networks
      { network-id: network-id }
      {
        operator: caller,
        network-name: network-name,
        location: location,
        capacity: capacity,
        materials-accepted: materials-accepted,
        processing-rate: processing-rate,
        efficiency-rating: u75, ;; Default efficiency
        active: true,
        registered-at: block-height
      })
    (var-set next-network-id (+ network-id u1))
    (ok network-id)))

;; Analyze waste patterns
(define-public (analyze-waste-patterns 
                (product-category (string-ascii 50))
                (waste-type (string-ascii 30))
                (quantity uint)
                (source-stage (string-ascii 20))
                (reduction-potential uint)
                (prevention-strategies (string-ascii 200)))
  (let ((pattern-id (var-get next-pattern-id))
        (caller tx-sender))
    (asserts! (is-authorized caller) ERR-NOT-AUTHORIZED)
    (map-set waste-patterns
      { pattern-id: pattern-id }
      {
        product-category: product-category,
        waste-type: waste-type,
        quantity: quantity,
        source-stage: source-stage,
        reduction-potential: reduction-potential,
        prevention-strategies: prevention-strategies,
        analyzed-at: block-height
      })
    (var-set next-pattern-id (+ pattern-id u1))
    (ok pattern-id)))

;; Update product lifecycle stage
(define-public (update-product-stage (product-id uint) (new-stage (string-ascii 20)))
  (let ((caller tx-sender))
    (match (map-get? product-lifecycles { product-id: product-id })
      product (begin
                (asserts! (or (is-eq caller (get manufacturer product))
                             (is-eq caller CONTRACT-OWNER)) ERR-NOT-AUTHORIZED)
                (map-set product-lifecycles
                  { product-id: product-id }
                  (merge product {
                    current-stage: new-stage,
                    updated-at: block-height
                  }))
                (ok true))
      ERR-PRODUCT-NOT-FOUND)))

;; Update circular rate for product
(define-public (update-circular-rate (product-id uint) (reused-quantity uint) (recycled-quantity uint))
  (let ((caller tx-sender))
    (match (map-get? product-lifecycles { product-id: product-id })
      product (begin
                (asserts! (or (is-eq caller (get manufacturer product))
                             (is-eq caller CONTRACT-OWNER)) ERR-NOT-AUTHORIZED)
                (let ((total-materials u100) ;; Assumption for calculation
                      (circular-rate (calculate-circular-rate reused-quantity recycled-quantity total-materials)))
                  (map-set product-lifecycles
                    { product-id: product-id }
                    (merge product {
                      circular-rate: circular-rate,
                      updated-at: block-height
                    }))
                  (ok circular-rate)))
      ERR-PRODUCT-NOT-FOUND)))

;; Read-only functions
(define-read-only (get-product-lifecycle (product-id uint))
  (map-get? product-lifecycles { product-id: product-id }))

(define-read-only (get-material-flow (flow-id uint))
  (map-get? material-flows { flow-id: flow-id }))

(define-read-only (get-recycling-network (network-id uint))
  (map-get? recycling-networks { network-id: network-id }))

(define-read-only (get-efficiency-data (efficiency-id uint))
  (map-get? resource-efficiency { efficiency-id: efficiency-id }))

(define-read-only (get-waste-pattern (pattern-id uint))
  (map-get? waste-patterns { pattern-id: pattern-id }))

(define-read-only (get-manufacturer-profile (manufacturer principal))
  (map-get? manufacturer-profiles { manufacturer: manufacturer }))

(define-read-only (get-platform-stats)
  {
    total-products-tracked: (var-get total-products-tracked),
    total-materials-processed: (var-get total-materials-processed),
    platform-circular-rate: (var-get platform-circular-rate),
    next-product-id: (var-get next-product-id),
    next-network-id: (var-get next-network-id)
  })

