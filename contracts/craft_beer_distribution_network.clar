;; title: craft_beer_distribution_network
;; version: 1.0.0
;; summary: Smart contract for Craft Beer Distribution Network

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-QUANTITY u400)
(define-constant ERR-INSUFFICIENT-STOCK u401)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var contract-owner principal tx-sender)
(define-data-var next-brewery-id uint u0)
(define-data-var next-order-id uint u0)

(define-map breweries
  { id: uint }
  { name: (string-ascii 100), owner: principal, location: (string-ascii 100), active: bool }
)

(define-map beer-products
  { id: uint }
  { brewery-id: uint, name: (string-ascii 100), style: (string-ascii 50), price-cents: uint, stock: uint }
)

(define-map distribution-orders
  { id: uint }
  { brewery-id: uint, product-id: uint, distributor: principal, quantity: uint, status: (string-ascii 20), created-block: uint }
)

(define-map order-history
  { distributor: principal }
  { total-orders: uint, total-spent: uint, last-order-block: uint }
)

(define-read-only (get-brewery (brewery-id uint))
  (map-get? breweries { id: brewery-id })
)

(define-read-only (get-beer-product (product-id uint))
  (map-get? beer-products { id: product-id })
)

(define-read-only (get-order-status (order-id uint))
  (map-get? distribution-orders { id: order-id })
)

(define-public (register-brewery (name (string-ascii 100)) (location (string-ascii 100)))
  (let
    (
      (new-id (var-get next-brewery-id))
    )
    (map-set breweries
      { id: new-id }
      { name: name, owner: tx-sender, location: location, active: true }
    )
    (var-set next-brewery-id (+ new-id u1))
    (ok new-id)
  )
)

(define-public (add-beer-product (brewery-id uint) (name (string-ascii 100)) (style (string-ascii 50)) (price-cents uint) (stock uint))
  (let
    (
      (brewery (map-get? breweries { id: brewery-id }))
      (product-id (var-get next-brewery-id))
    )
    (if (is-none brewery)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap-panic brewery)) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set beer-products
            { id: product-id }
            { brewery-id: brewery-id, name: name, style: style, price-cents: price-cents, stock: stock }
          )
          (var-set next-brewery-id (+ product-id u1))
          (ok product-id)
        )
      )
    )
  )
)

(define-public (create-distribution-order (product-id uint) (quantity uint))
  (let
    (
      (product (map-get? beer-products { id: product-id }))
      (order-id (var-get next-order-id))
      (cost (/ (* quantity (get price-cents (unwrap-panic product))) u100))
    )
    (if (is-none product)
      (err ERR-NOT-FOUND)
      (if (> quantity u0)
        (if (>= (get stock (unwrap-panic product)) quantity)
          (begin
            (map-set distribution-orders
              { id: order-id }
              { brewery-id: (get brewery-id (unwrap-panic product)), product-id: product-id, distributor: tx-sender, quantity: quantity, status: "pending", created-block: burn-block-height }
            )
            (map-set beer-products
              { id: product-id }
              (merge (unwrap-panic product) { stock: (- (get stock (unwrap-panic product)) quantity) })
            )
            (var-set next-order-id (+ order-id u1))
            (ok order-id)
          )
          (err ERR-INSUFFICIENT-STOCK)
        )
        (err ERR-INVALID-QUANTITY)
      )
    )
  )
)

(define-public (update-order-status (order-id uint) (new-status (string-ascii 20)))
  (let
    (
      (order (map-get? distribution-orders { id: order-id }))
    )
    (if (is-none order)
      (err ERR-NOT-FOUND)
      (if (is-eq tx-sender (var-get contract-owner))
        (begin
          (map-set distribution-orders
            { id: order-id }
            (merge (unwrap-panic order) { status: new-status })
          )
          (ok new-status)
        )
        (err ERR-UNAUTHORIZED)
      )
    )
  )
)

(define-public (cancel-order (order-id uint))
  (let
    (
      (order (map-get? distribution-orders { id: order-id }))
    )
    (if (is-none order)
      (err ERR-NOT-FOUND)
      (if (is-eq tx-sender (get distributor (unwrap-panic order)))
        (begin
          (map-set distribution-orders
            { id: order-id }
            (merge (unwrap-panic order) { status: "cancelled" })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    )
  )
)
