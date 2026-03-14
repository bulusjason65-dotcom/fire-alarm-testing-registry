;; title: fire_alarm_testing_registry
;; version: 1.0.0
;; summary: Smart contract for Fire Alarm Testing Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED u1)
(define-constant ERR-NOT-FOUND u2)
(define-constant ERR-ALREADY-EXISTS u3)
(define-constant ERR-INVALID-DATE u4)
(define-constant ERR-INVALID-STATUS u5)

(define-data-var next-test-id uint u0)
(define-data-var total-tests uint u0)

(define-map test-records
  { test-id: uint }
  {
    building-address: (string-ascii 100),
    inspector: principal,
    test-date: uint,
    next-due-date: uint,
    status: (string-ascii 20),
    result: (string-ascii 50),
    created-at: uint
  }
)

(define-map building-tests
  { building-address: (string-ascii 100) }
  { last-test-id: uint }
)

(define-map inspector-registry
  { inspector: principal }
  {
    name: (string-ascii 100),
    certified: bool,
    registered-at: uint
  }
)

(define-public (register-inspector (name (string-ascii 100)))
  (let ((inspector tx-sender))
    (if (is-some (map-get? inspector-registry { inspector: inspector }))
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set inspector-registry
          { inspector: inspector }
          {
            name: name,
            certified: false,
            registered-at: burn-block-height
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (certify-inspector (inspector principal))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    (err ERR-UNAUTHORIZED)
    (match (map-get? inspector-registry { inspector: inspector })
      inspector-data
        (begin
          (map-set inspector-registry
            { inspector: inspector }
            (merge inspector-data { certified: true })
          )
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (create-test-record
  (building-address (string-ascii 100))
  (test-date uint)
  (result (string-ascii 50))
)
  (let ((test-id (var-get next-test-id)))
    (match (map-get? inspector-registry { inspector: tx-sender })
      inspector-data
        (if (not (get certified inspector-data))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set test-records
              { test-id: test-id }
              {
                building-address: building-address,
                inspector: tx-sender,
                test-date: test-date,
                next-due-date: (+ test-date u31536000),
                status: "COMPLETED",
                result: result,
                created-at: burn-block-height
              }
            )
            (map-set building-tests
              { building-address: building-address }
              { last-test-id: test-id }
            )
            (var-set next-test-id (+ test-id u1))
            (var-set total-tests (+ (var-get total-tests) u1))
            (ok test-id)
          )
        )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (update-test-status (test-id uint) (new-status (string-ascii 20)))
  (match (map-get? test-records { test-id: test-id })
    test-data
      (if (not (is-eq tx-sender (get inspector test-data)))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set test-records
            { test-id: test-id }
            (merge test-data { status: new-status })
          )
          (ok true)
        )
      )
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-test-record (test-id uint))
  (map-get? test-records { test-id: test-id })
)

(define-read-only (get-building-last-test (building-address (string-ascii 100)))
  (map-get? building-tests { building-address: building-address })
)

(define-read-only (get-inspector-info (inspector principal))
  (map-get? inspector-registry { inspector: inspector })
)

(define-read-only (get-total-tests)
  (ok (var-get total-tests))
)
