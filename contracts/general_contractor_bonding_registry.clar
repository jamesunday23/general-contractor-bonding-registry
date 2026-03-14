;; title: general_contractor_bonding_registry
;; version: 1.0.0
;; summary: Smart contract for General Contractor Bonding Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-BOND u400)
(define-constant ERR-INSUFFICIENT-BOND u402)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-contractors uint u0)

(define-map contractors
  { contractor-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    bond-amount: uint,
    bond-posted: bool,
    created-at: uint,
    status: (string-ascii 20)
  }
)

(define-map contractor-bonds
  { contractor-id: uint }
  {
    bond-issuer: principal,
    amount: uint,
    expiration: uint,
    active: bool
  }
)

(define-map contractor-lookup
  { owner: principal }
  { contractor-id: uint }
)

(define-read-only (get-contractor-info (contractor-id uint))
  (map-get? contractors { contractor-id: contractor-id })
)

(define-read-only (get-contractor-bond (contractor-id uint))
  (map-get? contractor-bonds { contractor-id: contractor-id })
)

(define-read-only (get-total-contractors)
  (ok (var-get total-contractors))
)

(define-public (register-contractor (name (string-ascii 100)) (license-number (string-ascii 50)) (bond-amount uint))
  (let
    (
      (contractor-id (+ (var-get total-contractors) u1))
      (caller tx-sender)
    )
    (if (> bond-amount u0)
      (begin
        (map-set contractors
          { contractor-id: contractor-id }
          {
            owner: caller,
            name: name,
            license-number: license-number,
            bond-amount: bond-amount,
            bond-posted: false,
            created-at: burn-block-height,
            status: "registered"
          }
        )
        (map-set contractor-lookup
          { owner: caller }
          { contractor-id: contractor-id }
        )
        (var-set total-contractors contractor-id)
        (ok contractor-id)
      )
      (err ERR-INVALID-BOND)
    )
  )
)

(define-public (post-bond (contractor-id uint) (expiration uint))
  (let
    (
      (contractor (map-get? contractors { contractor-id: contractor-id }))
    )
    (if (is-some contractor)
      (let ((cont (unwrap-panic contractor)))
        (if (is-eq (get owner cont) tx-sender)
          (begin
            (map-set contractor-bonds
              { contractor-id: contractor-id }
              {
                bond-issuer: tx-sender,
                amount: (get bond-amount cont),
                expiration: expiration,
                active: true
              }
            )
            (map-set contractors
              { contractor-id: contractor-id }
              (merge cont { bond-posted: true, status: "bonded" })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (revoke-bond (contractor-id uint))
  (let
    (
      (bond (map-get? contractor-bonds { contractor-id: contractor-id }))
      (contractor (map-get? contractors { contractor-id: contractor-id }))
    )
    (if (and (is-some bond) (is-some contractor))
      (if (is-eq (var-get contract-owner) tx-sender)
        (begin
          (map-set contractor-bonds
            { contractor-id: contractor-id }
            (merge (unwrap-panic bond) { active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-contractor-status (contractor-id uint) (new-status (string-ascii 20)))
  (let
    (
      (contractor (map-get? contractors { contractor-id: contractor-id }))
    )
    (if (is-some contractor)
      (if (is-eq (var-get contract-owner) tx-sender)
        (begin
          (map-set contractors
            { contractor-id: contractor-id }
            (merge (unwrap-panic contractor) { status: new-status })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
