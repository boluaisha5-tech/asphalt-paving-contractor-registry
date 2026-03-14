;; title: asphalt_paving_contractor_registry
;; version: 1.0.0
;; summary: Smart contract for Asphalt Paving Contractor Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-LICENSE u400)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-contractors uint u0)

(define-map contractors
  { contractor-id: uint }
  {
    owner: principal,
    company-name: (string-ascii 100),
    license-number: (string-ascii 50),
    certification-level: uint,
    service-area: (string-ascii 50),
    contact-phone: (string-ascii 20),
    registration-height: uint,
    is-active: bool
  }
)

(define-map contractor-by-license
  { license: (string-ascii 50) }
  { contractor-id: uint }
)

(define-map ratings
  { contractor-id: uint }
  {
    total-projects: uint,
    avg-rating: uint,
    last-updated: uint
  }
)

(define-private (is-owner)
  (is-eq tx-sender (var-get contract-owner))
)

(define-public (register-contractor (company-name (string-ascii 100)) (license-number (string-ascii 50)) (cert-level uint) (service-area (string-ascii 50)) (phone (string-ascii 20)))
  (let ((contractor-id (+ (var-get total-contractors) u1)))
    (asserts! (is-none (map-get? contractor-by-license { license: license-number })) (err ERR-ALREADY-EXISTS))
    (map-set contractors
      { contractor-id: contractor-id }
      {
        owner: tx-sender,
        company-name: company-name,
        license-number: license-number,
        certification-level: cert-level,
        service-area: service-area,
        contact-phone: phone,
        registration-height: burn-block-height,
        is-active: true
      }
    )
    (map-set contractor-by-license { license: license-number } { contractor-id: contractor-id })
    (var-set total-contractors contractor-id)
    (ok contractor-id)
  )
)

(define-public (deactivate-contractor (contractor-id uint))
  (let ((contractor (map-get? contractors { contractor-id: contractor-id })))
    (asserts! (is-some contractor) (err ERR-NOT-FOUND))
    (asserts! (is-eq tx-sender (get owner (unwrap! contractor (err ERR-NOT-FOUND)))) (err ERR-UNAUTHORIZED))
    (map-set contractors
      { contractor-id: contractor-id }
      (merge (unwrap! contractor (err ERR-NOT-FOUND)) { is-active: false })
    )
    (ok true)
  )
)

(define-public (update-contractor-rating (contractor-id uint) (project-count uint) (avg-rating uint))
  (let ((contractor (map-get? contractors { contractor-id: contractor-id })))
    (asserts! (is-some contractor) (err ERR-NOT-FOUND))
    (asserts! (is-owner) (err ERR-UNAUTHORIZED))
    (asserts! (<= avg-rating u100) (err ERR-INVALID-LICENSE))
    (map-set ratings
      { contractor-id: contractor-id }
      {
        total-projects: project-count,
        avg-rating: avg-rating,
        last-updated: burn-block-height
      }
    )
    (ok true)
  )
)

(define-read-only (get-contractor (contractor-id uint))
  (map-get? contractors { contractor-id: contractor-id })
)

(define-read-only (get-contractor-by-license (license-number (string-ascii 50)))
  (let ((result (map-get? contractor-by-license { license: license-number })))
    (match result
      id-tuple (map-get? contractors { contractor-id: (get contractor-id id-tuple) })
      none
    )
  )
)

(define-read-only (get-contractor-rating (contractor-id uint))
  (map-get? ratings { contractor-id: contractor-id })
)
