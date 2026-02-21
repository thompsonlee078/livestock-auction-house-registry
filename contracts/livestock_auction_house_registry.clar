;; title: livestock_auction_house_registry
;; version: 1.0.0
;; summary: Smart contract for Livestock Auction House Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-PRICE u400)
(define-constant ERR-AUCTION-CLOSED u403)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var next-auction-id uint u1)
(define-data-var next-house-id uint u1)

(define-map auction-houses
  { house-id: uint }
  { name: (string-ascii 100), owner: principal, created-at: uint, is-active: bool }
)

(define-map auctions
  { auction-id: uint }
  { house-id: uint, animal-type: (string-ascii 50), starting-price: uint, current-price: uint, seller: principal, created-at: uint, status: (string-ascii 20) }
)

(define-map bids
  { auction-id: uint, bidder: principal }
  { bid-amount: uint, bid-time: uint }
)

(define-map house-listings
  { house-id: uint }
  { total-auctions: uint, active-auctions: uint }
)

(define-read-only (get-auction-house (house-id uint))
  (map-get? auction-houses { house-id: house-id })
)

(define-read-only (get-auction (auction-id uint))
  (map-get? auctions { auction-id: auction-id })
)

(define-read-only (get-highest-bid (auction-id uint) (bidder principal))
  (map-get? bids { auction-id: auction-id, bidder: bidder })
)

(define-public (register-auction-house (name (string-ascii 100)))
  (let ((house-id (var-get next-house-id)))
    (map-set auction-houses
      { house-id: house-id }
      { name: name, owner: tx-sender, created-at: burn-block-height, is-active: true }
    )
    (map-set house-listings
      { house-id: house-id }
      { total-auctions: u0, active-auctions: u0 }
    )
    (var-set next-house-id (+ house-id u1))
    (ok house-id)
  )
)

(define-public (create-auction (house-id uint) (animal-type (string-ascii 50)) (starting-price uint))
  (let ((house (map-get? auction-houses { house-id: house-id }))
        (auction-id (var-get next-auction-id)))
    (if (is-none house)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap-panic house)) tx-sender))
        (err ERR-UNAUTHORIZED)
        (if (<= starting-price u0)
          (err ERR-INVALID-PRICE)
          (begin
            (map-set auctions
              { auction-id: auction-id }
              { house-id: house-id, animal-type: animal-type, starting-price: starting-price, current-price: starting-price, seller: tx-sender, created-at: burn-block-height, status: "open" }
            )
            (var-set next-auction-id (+ auction-id u1))
            (ok auction-id)
          )
        )
      )
    )
  )
)

(define-public (place-bid (auction-id uint) (bid-amount uint))
  (let ((auction (map-get? auctions { auction-id: auction-id })))
    (if (is-none auction)
      (err ERR-NOT-FOUND)
      (let ((auction-data (unwrap-panic auction)))
        (if (not (is-eq (get status auction-data) "open"))
          (err ERR-AUCTION-CLOSED)
          (if (< bid-amount (get current-price auction-data))
            (err ERR-INVALID-PRICE)
            (begin
              (map-set bids
                { auction-id: auction-id, bidder: tx-sender }
                { bid-amount: bid-amount, bid-time: burn-block-height }
              )
              (map-set auctions
                { auction-id: auction-id }
                (merge auction-data { current-price: bid-amount })
              )
              (ok true)
            )
          )
        )
      )
    )
  )
)

(define-public (close-auction (auction-id uint))
  (let ((auction (map-get? auctions { auction-id: auction-id })))
    (if (is-none auction)
      (err ERR-NOT-FOUND)
      (let ((auction-data (unwrap-panic auction)))
        (if (not (is-eq (get seller auction-data) tx-sender))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set auctions
              { auction-id: auction-id }
              (merge auction-data { status: "closed" })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (deactivate-house (house-id uint))
  (let ((house (map-get? auction-houses { house-id: house-id })))
    (if (is-none house)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap-panic house)) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set auction-houses
            { house-id: house-id }
            (merge (unwrap-panic house) { is-active: false })
          )
          (ok true)
        )
      )
    )
  )
)
