;; title: gift_shop_registry
;; version: 1.0.0
;; summary: Smart contract for Gift Shop Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var registry-count uint u0)
(define-data-var next-item-id uint u1)

(define-map registries
  { registry-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    description: (string-ascii 500),
    created-at: uint,
    items-count: uint
  }
)

(define-map registry-items
  { registry-id: uint, item-id: uint }
  {
    name: (string-ascii 100),
    description: (string-ascii 300),
    price: uint,
    quantity: uint,
    claimed: uint,
    added-at: uint
  }
)

(define-map registry-members
  { registry-id: uint, member: principal }
  { joined-at: uint }
)

(define-public (create-registry (name (string-ascii 100)) (description (string-ascii 500)))
  (let
    (
      (registry-id (+ (var-get registry-count) u1))
    )
    (map-set registries
      { registry-id: registry-id }
      {
        owner: tx-sender,
        name: name,
        description: description,
        created-at: burn-block-height,
        items-count: u0
      }
    )
    (var-set registry-count registry-id)
    (ok registry-id)
  )
)

(define-public (add-item (registry-id uint) (name (string-ascii 100)) (description (string-ascii 300)) (price uint) (quantity uint))
  (let
    (
      (registry (map-get? registries { registry-id: registry-id }))
      (item-id (var-get next-item-id))
    )
    (match registry
      registry-data
        (if (is-eq (get owner registry-data) tx-sender)
          (begin
            (map-set registry-items
              { registry-id: registry-id, item-id: item-id }
              {
                name: name,
                description: description,
                price: price,
                quantity: quantity,
                claimed: u0,
                added-at: burn-block-height
              }
            )
            (map-set registries
              { registry-id: registry-id }
              (merge registry-data { items-count: (+ (get items-count registry-data) u1) })
            )
            (var-set next-item-id (+ item-id u1))
            (ok item-id)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (claim-item (registry-id uint) (item-id uint) (amount uint))
  (let
    (
      (item (map-get? registry-items { registry-id: registry-id, item-id: item-id }))
    )
    (match item
      item-data
        (if (<= amount (- (get quantity item-data) (get claimed item-data)))
          (begin
            (map-set registry-items
              { registry-id: registry-id, item-id: item-id }
              (merge item-data { claimed: (+ (get claimed item-data) amount) })
            )
            (ok true)
          )
          (err ERR-INVALID-INPUT)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (join-registry (registry-id uint))
  (let
    (
      (registry (map-get? registries { registry-id: registry-id }))
    )
    (match registry
      registry-data
        (begin
          (map-set registry-members
            { registry-id: registry-id, member: tx-sender }
            { joined-at: burn-block-height }
          )
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-registry (registry-id uint))
  (map-get? registries { registry-id: registry-id })
)

(define-read-only (get-item (registry-id uint) (item-id uint))
  (map-get? registry-items { registry-id: registry-id, item-id: item-id })
)

(define-read-only (get-registry-count)
  (ok (var-get registry-count))
)
