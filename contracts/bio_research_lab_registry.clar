;; title: bio_research_lab_registry
;; version: 1.0.0
;; summary: Smart contract for Bio Research Lab Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u422)

(define-data-var lab-counter uint u0)
(define-data-var certification-counter uint u0)

(define-map labs
  { lab-id: uint }
  {
    name: (string-ascii 100),
    principal: principal,
    location: (string-ascii 100),
    established-year: uint,
    created-at: uint,
    is-active: bool
  }
)

(define-map lab-certifications
  { cert-id: uint }
  {
    lab-id: uint,
    cert-type: (string-ascii 50),
    issuer: (string-ascii 100),
    issued-at: uint,
    expiration: uint
  }
)

(define-map lab-researchers
  { lab-id: uint, researcher: principal }
  { joined-at: uint, role: (string-ascii 30) }
)

(define-read-only (get-lab (lab-id uint))
  (map-get? labs { lab-id: lab-id })
)

(define-read-only (get-certification (cert-id uint))
  (map-get? lab-certifications { cert-id: cert-id })
)

(define-read-only (get-lab-count)
  (var-get lab-counter)
)

(define-public (register-lab
  (name (string-ascii 100))
  (location (string-ascii 100))
  (established-year uint)
)
  (let ((new-id (+ (var-get lab-counter) u1)))
    (if (> (len name) u0)
      (begin
        (map-set labs
          { lab-id: new-id }
          {
            name: name,
            principal: tx-sender,
            location: location,
            established-year: established-year,
            created-at: burn-block-height,
            is-active: true
          }
        )
        (var-set lab-counter new-id)
        (ok new-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (add-certification
  (lab-id uint)
  (cert-type (string-ascii 50))
  (issuer (string-ascii 100))
  (expiration uint)
)
  (let ((lab (map-get? labs { lab-id: lab-id })))
    (match lab
      lab-data
        (if (is-eq (get principal lab-data) tx-sender)
          (let ((new-cert-id (+ (var-get certification-counter) u1)))
            (map-set lab-certifications
              { cert-id: new-cert-id }
              {
                lab-id: lab-id,
                cert-type: cert-type,
                issuer: issuer,
                issued-at: burn-block-height,
                expiration: expiration
              }
            )
            (var-set certification-counter new-cert-id)
            (ok new-cert-id)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (add-researcher
  (lab-id uint)
  (researcher principal)
  (role (string-ascii 30))
)
  (let ((lab (map-get? labs { lab-id: lab-id })))
    (match lab
      lab-data
        (if (is-eq (get principal lab-data) tx-sender)
          (begin
            (map-set lab-researchers
              { lab-id: lab-id, researcher: researcher }
              { joined-at: burn-block-height, role: role }
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-lab (lab-id uint))
  (let ((lab (map-get? labs { lab-id: lab-id })))
    (match lab
      lab-data
        (if (is-eq (get principal lab-data) tx-sender)
          (begin
            (map-set labs
              { lab-id: lab-id }
              (merge lab-data { is-active: false })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)
