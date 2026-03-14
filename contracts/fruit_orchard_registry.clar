;; title: fruit_orchard_registry
;; version: 1.0.0
;; summary: Smart contract for Fruit Orchard Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var total-orchards uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map orchards
  { orchard-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 200),
    fruit-type: (string-ascii 50),
    total-trees: uint,
    created-at: uint,
    active: bool
  }
)

(define-map orchard-harvests
  { orchard-id: uint, harvest-id: uint }
  {
    harvest-date: uint,
    quantity-kg: uint,
    quality-rating: uint,
    notes: (string-ascii 300)
  }
)

(define-map harvest-counter
  { orchard-id: uint }
  { count: uint }
)

(define-public (register-orchard (name (string-ascii 100)) (location (string-ascii 200)) (fruit-type (string-ascii 50)) (total-trees uint))
  (let ((orchard-id (+ (var-get total-orchards) u1)))
    (if (> total-trees u0)
      (begin
        (map-set orchards
          { orchard-id: orchard-id }
          {
            owner: tx-sender,
            name: name,
            location: location,
            fruit-type: fruit-type,
            total-trees: total-trees,
            created-at: burn-block-height,
            active: true
          }
        )
        (map-set harvest-counter { orchard-id: orchard-id } { count: u0 })
        (var-set total-orchards orchard-id)
        (ok orchard-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (record-harvest (orchard-id uint) (quantity-kg uint) (quality-rating uint) (notes (string-ascii 300)))
  (let ((orchard (map-get? orchards { orchard-id: orchard-id })))
    (match orchard
      orchard-data
      (if (is-eq (get owner orchard-data) tx-sender)
        (let ((current-count (default-to { count: u0 } (map-get? harvest-counter { orchard-id: orchard-id }))))
          (let ((harvest-id (+ (get count current-count) u1)))
            (if (and (> quantity-kg u0) (<= quality-rating u100))
              (begin
                (map-set orchard-harvests
                  { orchard-id: orchard-id, harvest-id: harvest-id }
                  {
                    harvest-date: burn-block-height,
                    quantity-kg: quantity-kg,
                    quality-rating: quality-rating,
                    notes: notes
                  }
                )
                (map-set harvest-counter { orchard-id: orchard-id } { count: harvest-id })
                (ok harvest-id)
              )
              (err ERR-INVALID-INPUT)
            )
          )
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-orchard (orchard-id uint))
  (let ((orchard (map-get? orchards { orchard-id: orchard-id })))
    (match orchard
      orchard-data
      (if (is-eq (get owner orchard-data) tx-sender)
        (begin
          (map-set orchards
            { orchard-id: orchard-id }
            (merge orchard-data { active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-orchard (orchard-id uint))
  (map-get? orchards { orchard-id: orchard-id })
)

(define-read-only (get-harvest (orchard-id uint) (harvest-id uint))
  (map-get? orchard-harvests { orchard-id: orchard-id, harvest-id: harvest-id })
)

(define-read-only (get-total-orchards)
  (ok (var-get total-orchards))
)
