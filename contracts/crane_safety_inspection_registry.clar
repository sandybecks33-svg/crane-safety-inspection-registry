;; title: crane_safety_inspection_registry
;; version: 1.0.0
;; summary: Smart contract for Crane Safety Inspection Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var next-crane-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-map cranes { crane-id: uint } { 
  owner: principal,
  model: (string-ascii 100),
  capacity-tons: uint,
  location: (string-ascii 200),
  status: (string-ascii 20),
  created-at: uint
})

(define-map inspections { inspection-id: uint } {
  crane-id: uint,
  inspector: principal,
  inspection-date: uint,
  result: (string-ascii 20),
  notes: (string-ascii 500),
  next-due: uint
})

(define-map inspection-counter { crane-id: uint } { count: uint })

(define-public (register-crane (model (string-ascii 100)) (capacity-tons uint) (location (string-ascii 200)))
  (let ((crane-id (var-get next-crane-id)))
    (map-set cranes { crane-id: crane-id } {
      owner: tx-sender,
      model: model,
      capacity-tons: capacity-tons,
      location: location,
      status: "active",
      created-at: burn-block-height
    })
    (map-set inspection-counter { crane-id: crane-id } { count: u0 })
    (var-set next-crane-id (+ crane-id u1))
    (ok crane-id)
  )
)

(define-public (record-inspection (crane-id uint) (result (string-ascii 20)) (notes (string-ascii 500)) (next-due uint))
  (let ((crane (map-get? cranes { crane-id: crane-id })))
    (if (is-some crane)
      (let ((inspection-count (default-to { count: u0 } (map-get? inspection-counter { crane-id: crane-id })))
            (new-inspection-id (+ crane-id (* u1000000 (+ (get count inspection-count) u1)))))
        (map-set inspections { inspection-id: new-inspection-id } {
          crane-id: crane-id,
          inspector: tx-sender,
          inspection-date: burn-block-height,
          result: result,
          notes: notes,
          next-due: next-due
        })
        (map-set inspection-counter { crane-id: crane-id } { count: (+ (get count inspection-count) u1) })
        (ok new-inspection-id)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-crane-status (crane-id uint) (new-status (string-ascii 20)))
  (let ((crane (map-get? cranes { crane-id: crane-id })))
    (if (is-some crane)
      (if (is-eq (get owner (unwrap-panic crane)) tx-sender)
        (let ((crane-data (unwrap-panic crane)))
          (map-set cranes { crane-id: crane-id } (merge crane-data { status: new-status }))
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (retire-crane (crane-id uint))
  (let ((crane (map-get? cranes { crane-id: crane-id })))
    (if (is-some crane)
      (if (is-eq (get owner (unwrap-panic crane)) tx-sender)
        (let ((crane-data (unwrap-panic crane)))
          (map-set cranes { crane-id: crane-id } (merge crane-data { status: "retired" }))
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-crane-info (crane-id uint))
  (map-get? cranes { crane-id: crane-id })
)

(define-read-only (get-inspection-history (crane-id uint))
  (let ((count (default-to { count: u0 } (map-get? inspection-counter { crane-id: crane-id }))))
    (ok (get count count))
  )
)

(define-read-only (get-latest-inspection (crane-id uint))
  (let ((count (default-to { count: u0 } (map-get? inspection-counter { crane-id: crane-id }))))
    (if (> (get count count) u0)
      (let ((latest-id (+ crane-id (* u1000000 (get count count)))))
        (map-get? inspections { inspection-id: latest-id })
      )
      none
    )
  )
)
