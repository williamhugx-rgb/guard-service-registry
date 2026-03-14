;; title: guard_service_registry
;; version: 1.0.0
;; summary: Smart contract for Guard Service Registry

;; Error codes
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-SERVICE-INACTIVE u403)

;; Data structures
(define-map guards
  { guard-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    experience-years: uint,
    status: (string-ascii 20),
    created-at: uint,
    updated-at: uint
  }
)

(define-map services
  { service-id: uint }
  {
    guard-id: uint,
    service-type: (string-ascii 50),
    hourly-rate: uint,
    availability: bool,
    rating: uint,
    total-hours: uint,
    created-at: uint
  }
)

(define-map service-reviews
  { review-id: uint }
  {
    service-id: uint,
    reviewer: principal,
    rating: uint,
    comment: (string-ascii 200),
    created-at: uint
  }
)

;; Contract state variables
(define-data-var guard-counter uint u0)
(define-data-var service-counter uint u0)
(define-data-var review-counter uint u0)

;; Register a new guard
(define-public (register-guard (name (string-ascii 100)) (license-number (string-ascii 50)) (experience-years uint))
  (let
    (
      (guard-id (+ (var-get guard-counter) u1))
    )
    (if (> (len license-number) u0)
      (begin
        (map-set guards
          { guard-id: guard-id }
          {
            owner: tx-sender,
            name: name,
            license-number: license-number,
            experience-years: experience-years,
            status: "active",
            created-at: burn-block-height,
            updated-at: burn-block-height
          }
        )
        (var-set guard-counter guard-id)
        (ok guard-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

;; Add service offering
(define-public (add-service (guard-id uint) (service-type (string-ascii 50)) (hourly-rate uint))
  (let
    (
      (guard-opt (map-get? guards { guard-id: guard-id }))
      (service-id (+ (var-get service-counter) u1))
    )
    (match guard-opt
      guard
      (if (is-eq (get owner guard) tx-sender)
        (begin
          (map-set services
            { service-id: service-id }
            {
              guard-id: guard-id,
              service-type: service-type,
              hourly-rate: hourly-rate,
              availability: true,
              rating: u0,
              total-hours: u0,
              created-at: burn-block-height
            }
          )
          (var-set service-counter service-id)
          (ok service-id)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

;; Submit review for a service
(define-public (submit-review (service-id uint) (rating uint) (comment (string-ascii 200)))
  (let
    (
      (service-opt (map-get? services { service-id: service-id }))
      (review-id (+ (var-get review-counter) u1))
    )
    (if (and (>= rating u1) (<= rating u5))
      (match service-opt
        service
        (begin
          (map-set service-reviews
            { review-id: review-id }
            {
              service-id: service-id,
              reviewer: tx-sender,
              rating: rating,
              comment: comment,
              created-at: burn-block-height
            }
          )
          (var-set review-counter review-id)
          (ok review-id)
        )
        (err ERR-NOT-FOUND)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

;; Update guard status
(define-public (update-guard-status (guard-id uint) (new-status (string-ascii 20)))
  (let
    (
      (guard-opt (map-get? guards { guard-id: guard-id }))
    )
    (match guard-opt
      guard
      (if (is-eq (get owner guard) tx-sender)
        (begin
          (map-set guards
            { guard-id: guard-id }
            (merge guard { status: new-status, updated-at: burn-block-height })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

;; Toggle service availability
(define-public (toggle-service-availability (service-id uint))
  (let
    (
      (service-opt (map-get? services { service-id: service-id }))
      (guard-opt (map-get? guards { guard-id: (get guard-id (unwrap! service-opt (err ERR-NOT-FOUND))) }))
    )
    (match service-opt
      service
      (if (is-eq (get owner (unwrap! guard-opt (err ERR-NOT-FOUND))) tx-sender)
        (begin
          (map-set services
            { service-id: service-id }
            (merge service { availability: (not (get availability service)) })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

;; Read-only: Get guard details
(define-read-only (get-guard (guard-id uint))
  (map-get? guards { guard-id: guard-id })
)

;; Read-only: Get service details
(define-read-only (get-service (service-id uint))
  (map-get? services { service-id: service-id })
)

;; Read-only: Get review details
(define-read-only (get-review (review-id uint))
  (map-get? service-reviews { review-id: review-id })
)
