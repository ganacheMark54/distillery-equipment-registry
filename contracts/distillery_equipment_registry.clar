;; title: distillery_equipment_registry
;; version: 1.0.0
;; summary: Smart contract for Distillery Equipment Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant CONTRACT-OWNER tx-sender)

(define-map equipment
  { equipment-id: uint }
  {
    name: (string-ascii 100),
    equipment-type: (string-ascii 50),
    manufacturer: (string-ascii 100),
    owner: principal,
    purchase-date: uint,
    condition: (string-ascii 20),
    location: (string-ascii 100),
    registered-at: uint,
    maintenance-record: (string-ascii 500)
  }
)

(define-map equipment-index
  { owner: principal }
  { count: uint }
)

(define-data-var next-equipment-id uint u1)
(define-data-var total-equipment uint u0)

(define-public (register-equipment
  (name (string-ascii 100))
  (equipment-type (string-ascii 50))
  (manufacturer (string-ascii 100))
  (purchase-date uint)
  (location (string-ascii 100))
)
  (let
    (
      (equipment-id (var-get next-equipment-id))
      (owner-count (default-to { count: u0 } (map-get? equipment-index { owner: tx-sender })))
    )
    (if (> (len name) u0)
      (begin
        (map-set equipment
          { equipment-id: equipment-id }
          {
            name: name,
            equipment-type: equipment-type,
            manufacturer: manufacturer,
            owner: tx-sender,
            purchase-date: purchase-date,
            condition: "good",
            location: location,
            registered-at: burn-block-height,
            maintenance-record: ""
          }
        )
        (map-set equipment-index
          { owner: tx-sender }
          { count: (+ (get count owner-count) u1) }
        )
        (var-set next-equipment-id (+ equipment-id u1))
        (var-set total-equipment (+ (var-get total-equipment) u1))
        (ok equipment-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (update-equipment-condition
  (equipment-id uint)
  (new-condition (string-ascii 20))
)
  (let
    (
      (equipment-data (map-get? equipment { equipment-id: equipment-id }))
    )
    (match equipment-data
      equip-record
      (if (is-eq (get owner equip-record) tx-sender)
        (begin
          (map-set equipment
            { equipment-id: equipment-id }
            (merge equip-record { condition: new-condition })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-maintenance-record
  (equipment-id uint)
  (record (string-ascii 500))
)
  (let
    (
      (equipment-data (map-get? equipment { equipment-id: equipment-id }))
    )
    (match equipment-data
      equip-record
      (if (is-eq (get owner equip-record) tx-sender)
        (begin
          (map-set equipment
            { equipment-id: equipment-id }
            (merge equip-record { maintenance-record: record })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (transfer-equipment
  (equipment-id uint)
  (new-owner principal)
)
  (let
    (
      (equipment-data (map-get? equipment { equipment-id: equipment-id }))
      (old-owner-count (default-to { count: u0 } (map-get? equipment-index { owner: tx-sender })))
      (new-owner-count (default-to { count: u0 } (map-get? equipment-index { owner: new-owner })))
    )
    (match equipment-data
      equip-record
      (if (is-eq (get owner equip-record) tx-sender)
        (begin
          (map-set equipment
            { equipment-id: equipment-id }
            (merge equip-record { owner: new-owner })
          )
          (map-set equipment-index { owner: tx-sender } { count: (- (get count old-owner-count) u1) })
          (map-set equipment-index { owner: new-owner } { count: (+ (get count new-owner-count) u1) })
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-equipment (equipment-id uint))
  (map-get? equipment { equipment-id: equipment-id })
)

(define-read-only (get-owner-equipment-count (owner principal))
  (match (map-get? equipment-index { owner: owner })
    count (ok (get count count))
    (ok u0)
  )
)

(define-read-only (get-total-equipment)
  (ok (var-get total-equipment))
)
