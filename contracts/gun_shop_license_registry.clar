;; title: gun_shop_license_registry
;; version: 1.0.0
;; summary: Smart contract for Gun Shop License Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-LICENSE u400)
(define-constant ERR-EXPIRED u403)

(define-constant CONTRACT-OWNER tx-sender)

(define-data-var total-shops uint u0)
(define-data-var license-fee uint u50000000)

(define-map shops
  { shop-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    address: (string-ascii 150),
    license-number: (string-ascii 50),
    issued-at: uint,
    expires-at: uint,
    status: (string-ascii 20)
  }
)

(define-map owner-shops
  { owner: principal }
  { shop-ids: (list 100 uint) }
)

(define-map license-numbers
  { license-number: (string-ascii 50) }
  { shop-id: uint }
)

(define-read-only (get-shop (shop-id uint))
  (map-get? shops { shop-id: shop-id })
)

(define-read-only (is-license-active (shop-id uint))
  (match (map-get? shops { shop-id: shop-id })
    shop (< burn-block-height (get expires-at shop))
    false
  )
)

(define-read-only (get-owner-shops (owner principal))
  (map-get? owner-shops { owner: owner })
)

(define-public (register-shop
  (name (string-ascii 100))
  (address (string-ascii 150))
  (license-number (string-ascii 50))
  (validity-blocks uint)
)
  (let (
    (shop-id (+ (var-get total-shops) u1))
    (expiry (+ burn-block-height validity-blocks))
  )
    (asserts! (is-none (map-get? license-numbers { license-number: license-number })) (err ERR-ALREADY-EXISTS))
    (asserts! (> validity-blocks u0) (err ERR-INVALID-LICENSE))
    (map-set shops
      { shop-id: shop-id }
      {
        owner: tx-sender,
        name: name,
        address: address,
        license-number: license-number,
        issued-at: burn-block-height,
        expires-at: expiry,
        status: "active"
      }
    )
    (map-set license-numbers { license-number: license-number } { shop-id: shop-id })
    (match (map-get? owner-shops { owner: tx-sender })
      existing-entry (map-set owner-shops
        { owner: tx-sender }
        { shop-ids: (unwrap! (as-max-len? (append (get shop-ids existing-entry) shop-id) u100) (err ERR-UNAUTHORIZED)) }
      )
      (map-set owner-shops { owner: tx-sender } { shop-ids: (list shop-id) })
    )
    (var-set total-shops shop-id)
    (ok shop-id)
  )
)

(define-public (renew-license (shop-id uint) (additional-blocks uint))
  (let (
    (shop (unwrap! (map-get? shops { shop-id: shop-id }) (err ERR-NOT-FOUND)))
  )
    (asserts! (is-eq (get owner shop) tx-sender) (err ERR-UNAUTHORIZED))
    (asserts! (> additional-blocks u0) (err ERR-INVALID-LICENSE))
    (map-set shops
      { shop-id: shop-id }
      (merge shop { expires-at: (+ (get expires-at shop) additional-blocks) })
    )
    (ok true)
  )
)

(define-public (revoke-license (shop-id uint))
  (let (
    (shop (unwrap! (map-get? shops { shop-id: shop-id }) (err ERR-NOT-FOUND)))
  )
    (asserts! (is-eq CONTRACT-OWNER tx-sender) (err ERR-UNAUTHORIZED))
    (map-set shops
      { shop-id: shop-id }
      (merge shop { status: "revoked" })
    )
    (ok true)
  )
)

(define-public (update-shop-address (shop-id uint) (new-address (string-ascii 150)))
  (let (
    (shop (unwrap! (map-get? shops { shop-id: shop-id }) (err ERR-NOT-FOUND)))
  )
    (asserts! (is-eq (get owner shop) tx-sender) (err ERR-UNAUTHORIZED))
    (map-set shops
      { shop-id: shop-id }
      (merge shop { address: new-address })
    )
    (ok true)
  )
)
