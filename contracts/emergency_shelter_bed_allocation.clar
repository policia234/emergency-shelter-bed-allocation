;; title: emergency_shelter_bed_allocation
;; version: 1.0.0
;; summary: Smart contract for Emergency Shelter Bed Allocation

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-NO-BEDS-AVAILABLE u101)
(define-constant ERR-INVALID-INPUT u102)
(define-constant ERR-ALREADY-ALLOCATED u103)

(define-data-var total-beds uint u100)
(define-data-var available-beds uint u100)
(define-data-var contract-owner principal tx-sender)

(define-map bed-allocations
  { person-id: (string-ascii 50) }
  { 
    bed-number: uint,
    check-in-block: uint,
    check-out-block: (optional uint),
    priority-level: uint,
    allocated-by: principal
  }
)

(define-map shelter-users
  { user-address: principal }
  {
    full-name: (string-ascii 100),
    registration-block: uint,
    total-nights: uint
  }
)

(define-map bed-status
  { bed-id: uint }
  {
    is-occupied: bool,
    current-occupant: (optional (string-ascii 50)),
    last-updated: uint
  }
)

(define-public (register-shelter-user (name (string-ascii 100)))
  (let ((user-exists (map-get? shelter-users { user-address: tx-sender })))
    (if (is-some user-exists)
      (err ERR-ALREADY-ALLOCATED)
      (begin
        (map-set shelter-users
          { user-address: tx-sender }
          {
            full-name: name,
            registration-block: burn-block-height,
            total-nights: u0
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (allocate-bed (person-id (string-ascii 50)) (priority-level uint))
  (let ((avail-beds (var-get available-beds)))
    (if (> avail-beds u0)
      (let (
        (new-bed-number (- (var-get total-beds) avail-beds))
        (existing-allocation (map-get? bed-allocations { person-id: person-id }))
      )
        (if (is-some existing-allocation)
          (err ERR-ALREADY-ALLOCATED)
          (begin
            (map-set bed-allocations
              { person-id: person-id }
              {
                bed-number: new-bed-number,
                check-in-block: burn-block-height,
                check-out-block: none,
                priority-level: priority-level,
                allocated-by: tx-sender
              }
            )
            (map-set bed-status
              { bed-id: new-bed-number }
              {
                is-occupied: true,
                current-occupant: (some person-id),
                last-updated: burn-block-height
              }
            )
            (var-set available-beds (- avail-beds u1))
            (ok new-bed-number)
          )
        )
      )
      (err ERR-NO-BEDS-AVAILABLE)
    )
  )
)

(define-public (release-bed (person-id (string-ascii 50)))
  (let ((allocation (map-get? bed-allocations { person-id: person-id })))
    (if (is-none allocation)
      (err ERR-NOT-FOUND)
      (let ((alloc-data (unwrap-panic allocation)))
        (begin
          (map-set bed-allocations
            { person-id: person-id }
            {
              bed-number: (get bed-number alloc-data),
              check-in-block: (get check-in-block alloc-data),
              check-out-block: (some burn-block-height),
              priority-level: (get priority-level alloc-data),
              allocated-by: (get allocated-by alloc-data)
            }
          )
          (map-set bed-status
            { bed-id: (get bed-number alloc-data) }
            {
              is-occupied: false,
              current-occupant: none,
              last-updated: burn-block-height
            }
          )
          (var-set available-beds (+ (var-get available-beds) u1))
          (ok true)
        )
      )
    )
  )
)

(define-read-only (get-bed-allocation (person-id (string-ascii 50)))
  (map-get? bed-allocations { person-id: person-id })
)

(define-read-only (get-available-beds)
  (ok (var-get available-beds))
)

(define-read-only (get-user-info (user-address principal))
  (map-get? shelter-users { user-address: user-address })
)
