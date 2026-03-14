;; title: circuit_breaker_installation_registry
;; version: 1.0.0
;; summary: Smart contract for Circuit Breaker Installation Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INSTALLATION-NOT-COMPLETE u412)

(define-data-var total-installations uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map installations
  { installation-id: uint }
  {
    property-address: (string-ascii 100),
    installer-principal: principal,
    amperage: uint,
    voltage: uint,
    installation-date: uint,
    inspection-status: (string-ascii 20),
    cost: uint
  }
)

(define-map installer-records
  { installer: principal }
  {
    total-installations: uint,
    certifications: (string-ascii 100),
    rating: uint,
    registered-date: uint
  }
)

(define-map installation-inspections
  { installation-id: uint }
  {
    inspector-principal: principal,
    inspection-date: uint,
    passed: bool,
    notes: (string-ascii 200)
  }
)

(define-read-only (get-installation (installation-id uint))
  (map-get? installations { installation-id: installation-id })
)

(define-read-only (get-installer-info (installer principal))
  (map-get? installer-records { installer: installer })
)

(define-read-only (get-total-installations)
  (ok (var-get total-installations))
)

(define-public (register-installer (certifications (string-ascii 100)))
  (let ((installer-data (map-get? installer-records { installer: tx-sender })))
    (if (is-some installer-data)
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set installer-records
          { installer: tx-sender }
          {
            total-installations: u0,
            certifications: certifications,
            rating: u5,
            registered-date: burn-block-height
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (record-installation
  (property-address (string-ascii 100))
  (amperage uint)
  (voltage uint)
  (cost uint)
)
  (let ((installer-info (map-get? installer-records { installer: tx-sender })))
    (if (is-none installer-info)
      (err ERR-UNAUTHORIZED)
      (let ((new-id (+ (var-get total-installations) u1)))
        (map-set installations
          { installation-id: new-id }
          {
            property-address: property-address,
            installer-principal: tx-sender,
            amperage: amperage,
            voltage: voltage,
            installation-date: burn-block-height,
            inspection-status: "pending",
            cost: cost
          }
        )
        (var-set total-installations new-id)
        (ok new-id)
      )
    )
  )
)

(define-public (submit-inspection
  (installation-id uint)
  (passed bool)
  (notes (string-ascii 200))
)
  (let ((installation (map-get? installations { installation-id: installation-id })))
    (if (is-none installation)
      (err ERR-NOT-FOUND)
      (begin
        (map-set installation-inspections
          { installation-id: installation-id }
          {
            inspector-principal: tx-sender,
            inspection-date: burn-block-height,
            passed: passed,
            notes: notes
          }
        )
        (map-set installations
          { installation-id: installation-id }
          (merge (unwrap-panic installation) { inspection-status: (if passed "approved" "rejected") })
        )
        (ok true)
      )
    )
  )
)

(define-public (update-installer-rating (installer principal) (new-rating uint))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (let ((installer-info (map-get? installer-records { installer: installer })))
      (if (is-none installer-info)
        (err ERR-NOT-FOUND)
        (begin
          (map-set installer-records
            { installer: installer }
            (merge (unwrap-panic installer-info) { rating: new-rating })
          )
          (ok true)
        )
      )
    )
  )
)
