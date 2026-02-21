;; title: crane_operator_license_registry
;; version: 1.0.0
;; summary: Smart contract for Crane Operator License Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-LICENSE u422)
(define-constant ERR-EXPIRED u410)

(define-constant CONTRACT-OWNER tx-sender)

(define-map operators
  { operator-id: uint }
  {
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    certification-level: uint,
    expiration-block: uint,
    registered-at: uint,
    active: bool
  }
)

(define-map operator-lookup
  { license-number: (string-ascii 50) }
  { operator-id: uint }
)

(define-data-var next-operator-id uint u1)

(define-read-only (get-operator (operator-id uint))
  (map-get? operators { operator-id: operator-id })
)

(define-read-only (lookup-by-license (license-number (string-ascii 50)))
  (let ((lookup (map-get? operator-lookup { license-number: license-number })))
    (match lookup
      operator-data (get-operator (get operator-id operator-data))
      none
    )
  )
)

(define-read-only (is-license-valid (operator-id uint))
  (let ((operator (get-operator operator-id)))
    (match operator
      operator-data
      (and
        (get active operator-data)
        (> (get expiration-block operator-data) burn-block-height)
      )
      false
    )
  )
)

(define-public (register-operator
  (name (string-ascii 100))
  (license-number (string-ascii 50))
  (certification-level uint)
  (validity-blocks uint)
)
  (let ((new-id (var-get next-operator-id)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (asserts! (is-none (map-get? operator-lookup { license-number: license-number })) (err ERR-ALREADY-EXISTS))
    (asserts! (and (>= certification-level u1) (<= certification-level u5)) (err ERR-INVALID-LICENSE))
    (map-set operators
      { operator-id: new-id }
      {
        name: name,
        license-number: license-number,
        certification-level: certification-level,
        expiration-block: (+ burn-block-height validity-blocks),
        registered-at: burn-block-height,
        active: true
      }
    )
    (map-set operator-lookup
      { license-number: license-number }
      { operator-id: new-id }
    )
    (var-set next-operator-id (+ new-id u1))
    (ok new-id)
  )
)

(define-public (renew-license (operator-id uint) (additional-blocks uint))
  (let ((operator (get-operator operator-id)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (asserts! (is-some operator) (err ERR-NOT-FOUND))
    (let ((current-operator (unwrap-panic operator)))
      (map-set operators
        { operator-id: operator-id }
        (merge current-operator { expiration-block: (+ (get expiration-block current-operator) additional-blocks) })
      )
      (ok true)
    )
  )
)

(define-public (deactivate-license (operator-id uint))
  (let ((operator (get-operator operator-id)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (asserts! (is-some operator) (err ERR-NOT-FOUND))
    (let ((current-operator (unwrap-panic operator)))
      (map-set operators
        { operator-id: operator-id }
        (merge current-operator { active: false })
      )
      (ok true)
    )
  )
)

(define-public (verify-operator-certification (operator-id uint) (required-level uint))
  (let ((operator (get-operator operator-id)))
    (match operator
      operator-data
      (if (and
        (is-license-valid operator-id)
        (>= (get certification-level operator-data) required-level)
      )
        (ok true)
        (err ERR-INVALID-LICENSE)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
