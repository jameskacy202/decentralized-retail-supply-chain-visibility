;; Supply Chain Visibility Coordinator
;; Coordinate retail supply chain visibility and tracking systems
;; Monitor product movements, provide real-time updates, coordinate with suppliers

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_STATUS (err u103))
(define-constant ERR_INVALID_LOCATION (err u104))

;; Status types
(define-constant STATUS_CREATED u0)
(define-constant STATUS_IN_TRANSIT u1)
(define-constant STATUS_DELIVERED u2)
(define-constant STATUS_RETURNED u3)
(define-constant STATUS_DAMAGED u4)

;; Data structures
(define-map products
  { product-id: uint }
  {
    name: (string-ascii 50),
    supplier: principal,
    current-location: (string-ascii 100),
    status: uint,
    created-at: uint,
    last-updated: uint,
    batch-number: (string-ascii 20),
    destination: (string-ascii 100)
  }
)

(define-map product-movements
  { product-id: uint, movement-id: uint }
  {
    from-location: (string-ascii 100),
    to-location: (string-ascii 100),
    timestamp: uint,
    handler: principal,
    movement-type: (string-ascii 20),
    notes: (string-ascii 200)
  }
)

(define-map suppliers
  { supplier-id: principal }
  {
    name: (string-ascii 50),
    location: (string-ascii 100),
    registration-date: uint,
    verified: bool,
    performance-score: uint
  }
)

(define-map alerts
  { alert-id: uint }
  {
    product-id: uint,
    alert-type: (string-ascii 30),
    message: (string-ascii 200),
    timestamp: uint,
    resolved: bool,
    severity: uint
  }
)

;; State variables
(define-data-var next-product-id uint u1)
(define-data-var next-movement-id uint u1)
(define-data-var next-alert-id uint u1)
(define-data-var total-products uint u0)
(define-data-var total-suppliers uint u0)

;; Public functions

;; Register a new product in the supply chain
(define-public (register-product (name (string-ascii 50)) (supplier principal) 
                                (initial-location (string-ascii 100))
                                (batch-number (string-ascii 20))
                                (destination (string-ascii 100)))
  (let ((product-id (var-get next-product-id)))
    (asserts! (> (len name) u0) ERR_INVALID_STATUS)
    (asserts! (> (len initial-location) u0) ERR_INVALID_LOCATION)
    (map-set products
      { product-id: product-id }
      {
        name: name,
        supplier: supplier,
        current-location: initial-location,
        status: STATUS_CREATED,
        created-at: block-height,
        last-updated: block-height,
        batch-number: batch-number,
        destination: destination
      }
    )
    (var-set next-product-id (+ product-id u1))
    (var-set total-products (+ (var-get total-products) u1))
    (ok product-id)
  )
)

;; Track product movement
(define-public (track-movement (product-id uint) (to-location (string-ascii 100))
                              (movement-type (string-ascii 20))
                              (notes (string-ascii 200)))
  (let ((product (unwrap! (map-get? products { product-id: product-id }) ERR_NOT_FOUND))
        (movement-id (var-get next-movement-id)))
    (asserts! (> (len to-location) u0) ERR_INVALID_LOCATION)
    (map-set product-movements
      { product-id: product-id, movement-id: movement-id }
      {
        from-location: (get current-location product),
        to-location: to-location,
        timestamp: block-height,
        handler: tx-sender,
        movement-type: movement-type,
        notes: notes
      }
    )
    (map-set products
      { product-id: product-id }
      (merge product {
        current-location: to-location,
        last-updated: block-height
      })
    )
    (var-set next-movement-id (+ movement-id u1))
    (ok movement-id)
  )
)

;; Update product status
(define-public (update-product-status (product-id uint) (new-status uint))
  (let ((product (unwrap! (map-get? products { product-id: product-id }) ERR_NOT_FOUND)))
    (asserts! (<= new-status STATUS_DAMAGED) ERR_INVALID_STATUS)
    (map-set products
      { product-id: product-id }
      (merge product {
        status: new-status,
        last-updated: block-height
      })
    )
    (ok true)
  )
)

;; Register supplier
(define-public (register-supplier (supplier-id principal) (name (string-ascii 50)) (location (string-ascii 100)))
  (begin
    (asserts! (is-none (map-get? suppliers { supplier-id: supplier-id })) ERR_ALREADY_EXISTS)
    (asserts! (> (len name) u0) ERR_INVALID_STATUS)
    (map-set suppliers
      { supplier-id: supplier-id }
      {
        name: name,
        location: location,
        registration-date: block-height,
        verified: false,
        performance-score: u50
      }
    )
    (var-set total-suppliers (+ (var-get total-suppliers) u1))
    (ok true)
  )
)

;; Verify supplier
(define-public (verify-supplier (supplier-id principal))
  (let ((supplier (unwrap! (map-get? suppliers { supplier-id: supplier-id }) ERR_NOT_FOUND)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (map-set suppliers
      { supplier-id: supplier-id }
      (merge supplier { verified: true })
    )
    (ok true)
  )
)

;; Create alert
(define-public (create-alert (product-id uint) (alert-type (string-ascii 30))
                            (message (string-ascii 200)) (severity uint))
  (let ((alert-id (var-get next-alert-id)))
    (asserts! (is-some (map-get? products { product-id: product-id })) ERR_NOT_FOUND)
    (asserts! (<= severity u5) ERR_INVALID_STATUS)
    (map-set alerts
      { alert-id: alert-id }
      {
        product-id: product-id,
        alert-type: alert-type,
        message: message,
        timestamp: block-height,
        resolved: false,
        severity: severity
      }
    )
    (var-set next-alert-id (+ alert-id u1))
    (ok alert-id)
  )
)

;; Resolve alert
(define-public (resolve-alert (alert-id uint))
  (let ((alert (unwrap! (map-get? alerts { alert-id: alert-id }) ERR_NOT_FOUND)))
    (map-set alerts
      { alert-id: alert-id }
      (merge alert { resolved: true })
    )
    (ok true)
  )
)

;; Read-only functions

;; Get product details
(define-read-only (get-product (product-id uint))
  (map-get? products { product-id: product-id })
)

;; Get product movement
(define-read-only (get-movement (product-id uint) (movement-id uint))
  (map-get? product-movements { product-id: product-id, movement-id: movement-id })
)

;; Get supplier details
(define-read-only (get-supplier (supplier-id principal))
  (map-get? suppliers { supplier-id: supplier-id })
)

;; Get alert details
(define-read-only (get-alert (alert-id uint))
  (map-get? alerts { alert-id: alert-id })
)

;; Get product count
(define-read-only (get-total-products)
  (var-get total-products)
)

;; Get supplier count
(define-read-only (get-total-suppliers)
  (var-get total-suppliers)
)

;; Get next product ID
(define-read-only (get-next-product-id)
  (var-get next-product-id)
)

;; Check if product exists
(define-read-only (product-exists (product-id uint))
  (is-some (map-get? products { product-id: product-id }))
)

;; Check if supplier is verified
(define-read-only (is-supplier-verified (supplier-id principal))
  (match (map-get? suppliers { supplier-id: supplier-id })
    supplier (get verified supplier)
    false
  )
)
