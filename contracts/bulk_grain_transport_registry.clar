;; title: bulk_grain_transport_registry
;; version: 1.0.0
;; summary: Smart contract for Bulk Grain Transport Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-TRANSPORT-IN-PROGRESS u410)

(define-map shipments { shipment-id: uint } {
  origin: (string-ascii 100),
  destination: (string-ascii 100),
  grain-type: (string-ascii 50),
  quantity-tons: uint,
  owner: principal,
  status: (string-ascii 20),
  created-at: uint,
  updated-at: uint
})

(define-map transport-vehicles { vehicle-id: uint } {
  registration: (string-ascii 20),
  capacity-tons: uint,
  owner: principal,
  current-shipment: (optional uint),
  status: (string-ascii 20),
  created-at: uint
})

(define-map shipment-history { history-id: uint } {
  shipment-id: uint,
  event: (string-ascii 50),
  location: (string-ascii 100),
  recorded-at: uint
})

(define-data-var next-shipment-id uint u0)
(define-data-var next-vehicle-id uint u0)
(define-data-var next-history-id uint u0)

(define-public (register-shipment (origin (string-ascii 100)) (destination (string-ascii 100)) (grain-type (string-ascii 50)) (quantity-tons uint))
  (let ((shipment-id (var-get next-shipment-id)))
    (if (> quantity-tons u0)
      (begin
        (map-set shipments { shipment-id: shipment-id } {
          origin: origin,
          destination: destination,
          grain-type: grain-type,
          quantity-tons: quantity-tons,
          owner: tx-sender,
          status: "pending",
          created-at: burn-block-height,
          updated-at: burn-block-height
        })
        (var-set next-shipment-id (+ shipment-id u1))
        (ok shipment-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (register-vehicle (registration (string-ascii 20)) (capacity-tons uint))
  (let ((vehicle-id (var-get next-vehicle-id)))
    (if (> capacity-tons u0)
      (begin
        (map-set transport-vehicles { vehicle-id: vehicle-id } {
          registration: registration,
          capacity-tons: capacity-tons,
          owner: tx-sender,
          current-shipment: none,
          status: "available",
          created-at: burn-block-height
        })
        (var-set next-vehicle-id (+ vehicle-id u1))
        (ok vehicle-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (assign-shipment-to-vehicle (shipment-id uint) (vehicle-id uint))
  (match (map-get? shipments { shipment-id: shipment-id })
    shipment (match (map-get? transport-vehicles { vehicle-id: vehicle-id })
      vehicle (if (is-eq (get owner vehicle) tx-sender)
        (if (<= (get quantity-tons shipment) (get capacity-tons vehicle))
          (begin
            (map-set shipments { shipment-id: shipment-id } (merge shipment { status: "assigned", updated-at: burn-block-height }))
            (map-set transport-vehicles { vehicle-id: vehicle-id } (merge vehicle { current-shipment: (some shipment-id), status: "in-use" }))
            (ok true)
          )
          (err ERR-TRANSPORT-IN-PROGRESS)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (update-shipment-status (shipment-id uint) (new-status (string-ascii 20)) (location (string-ascii 100)))
  (match (map-get? shipments { shipment-id: shipment-id })
    shipment (if (is-eq (get owner shipment) tx-sender)
      (begin
        (map-set shipments { shipment-id: shipment-id } (merge shipment { status: new-status, updated-at: burn-block-height }))
        (let ((history-id (var-get next-history-id)))
          (map-set shipment-history { history-id: history-id } {
            shipment-id: shipment-id,
            event: new-status,
            location: location,
            recorded-at: burn-block-height
          })
          (var-set next-history-id (+ history-id u1))
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (release-vehicle (vehicle-id uint))
  (match (map-get? transport-vehicles { vehicle-id: vehicle-id })
    vehicle (if (is-eq (get owner vehicle) tx-sender)
      (begin
        (map-set transport-vehicles { vehicle-id: vehicle-id } (merge vehicle { current-shipment: none, status: "available" }))
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-shipment (shipment-id uint))
  (map-get? shipments { shipment-id: shipment-id })
)

(define-read-only (get-vehicle (vehicle-id uint))
  (map-get? transport-vehicles { vehicle-id: vehicle-id })
)

(define-read-only (get-shipment-history (history-id uint))
  (map-get? shipment-history { history-id: history-id })
)
