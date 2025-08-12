;; Digital Plant Sitting Network
;; Core contract for managing plant care requests and assignments

;; Constants
(define-constant ERR-NOT-AUTHORIZED (err u1001))
(define-constant ERR-NOT-FOUND (err u1002))
(define-constant ERR-ALREADY-EXISTS (err u1003))
(define-constant ERR-INVALID-STATUS (err u1004))

;; Data Variables
(define-data-var next-request-id uint u1)

;; Data Maps
(define-map care-requests
  { request-id: uint }
  {
    owner: principal,
    sitter: (optional principal),
    plant-name: (string-ascii 100),
    location: (string-ascii 200),
    care-instructions: (string-ascii 500),
    watering-frequency: uint, ;; days between watering
    start-block: uint,
    end-block: uint,
    status: (string-ascii 20), ;; "open", "assigned", "active", "completed", "cancelled"
    emergency-contact: (string-ascii 200),
    created-at: uint
  }
)

(define-map care-updates
  { request-id: uint, update-id: uint }
  {
    sitter: principal,
    photo-hash: (string-ascii 64),
    notes: (string-ascii 300),
    health-status: (string-ascii 20), ;; "healthy", "needs-attention", "critical"
    watered: bool,
    timestamp: uint
  }
)

(define-map request-update-count
  { request-id: uint }
  { count: uint }
)

;; Public Functions

(define-public (create-care-request
  (plant-name (string-ascii 100))
  (location (string-ascii 200))
  (care-instructions (string-ascii 500))
  (watering-frequency uint)
  (start-block uint)
  (end-block uint)
  (emergency-contact (string-ascii 200)))
  (let ((request-id (var-get next-request-id)))
    (asserts! (< start-block end-block) ERR-INVALID-STATUS)
    (map-set care-requests
      { request-id: request-id }
      {
        owner: tx-sender,
        sitter: none,
        plant-name: plant-name,
        location: location,
        care-instructions: care-instructions,
        watering-frequency: watering-frequency,
        start-block: start-block,
        end-block: end-block,
        status: "open",
        emergency-contact: emergency-contact,
        created-at: stacks-block-height
      }
    )
    (var-set next-request-id (+ request-id u1))
    (ok request-id)
  )
)

(define-public (accept-care-request (request-id uint))
  (let ((request (unwrap! (map-get? care-requests { request-id: request-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq (get status request) "open") ERR-INVALID-STATUS)
    (asserts! (not (is-eq tx-sender (get owner request))) ERR-NOT-AUTHORIZED)
    (map-set care-requests
      { request-id: request-id }
      (merge request {
        sitter: (some tx-sender),
        status: "assigned"
      })
    )
    (ok true)
  )
)

(define-public (start-care (request-id uint))
  (let ((request (unwrap! (map-get? care-requests { request-id: request-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq (some tx-sender) (get sitter request)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status request) "assigned") ERR-INVALID-STATUS)
    (asserts! (>= stacks-block-height (get start-block request)) ERR-INVALID-STATUS)
    (map-set care-requests
      { request-id: request-id }
      (merge request { status: "active" })
    )
    (ok true)
  )
)

(define-public (add-care-update
  (request-id uint)
  (photo-hash (string-ascii 64))
  (notes (string-ascii 300))
  (health-status (string-ascii 20))
  (watered bool))
  (let (
    (request (unwrap! (map-get? care-requests { request-id: request-id }) ERR-NOT-FOUND))
    (update-count (default-to u0 (get count (map-get? request-update-count { request-id: request-id }))))
  )
    (asserts! (is-eq (some tx-sender) (get sitter request)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status request) "active") ERR-INVALID-STATUS)
    (map-set care-updates
      { request-id: request-id, update-id: update-count }
      {
        sitter: tx-sender,
        photo-hash: photo-hash,
        notes: notes,
        health-status: health-status,
        watered: watered,
        timestamp: stacks-block-height
      }
    )
    (map-set request-update-count
      { request-id: request-id }
      { count: (+ update-count u1) }
    )
    (ok update-count)
  )
)

(define-public (complete-care (request-id uint))
  (let ((request (unwrap! (map-get? care-requests { request-id: request-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq (some tx-sender) (get sitter request)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status request) "active") ERR-INVALID-STATUS)
    (asserts! (>= stacks-block-height (get end-block request)) ERR-INVALID-STATUS)
    (map-set care-requests
      { request-id: request-id }
      (merge request { status: "completed" })
    )
    (ok true)
  )
)

(define-public (cancel-request (request-id uint))
  (let ((request (unwrap! (map-get? care-requests { request-id: request-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get owner request)) ERR-NOT-AUTHORIZED)
    (asserts! (or (is-eq (get status request) "open") (is-eq (get status request) "assigned")) ERR-INVALID-STATUS)
    (map-set care-requests
      { request-id: request-id }
      (merge request { status: "cancelled" })
    )
    (ok true)
  )
)

;; Read-only Functions

(define-read-only (get-care-request (request-id uint))
  (map-get? care-requests { request-id: request-id })
)

(define-read-only (get-care-update (request-id uint) (update-id uint))
  (map-get? care-updates { request-id: request-id, update-id: update-id })
)

(define-read-only (get-update-count (request-id uint))
  (default-to u0 (get count (map-get? request-update-count { request-id: request-id })))
)

(define-read-only (get-next-request-id)
  (var-get next-request-id)
)
