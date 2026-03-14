;; title: government_surplus_auction_registry
;; version: 1.0.0
;; summary: Smart contract for Government Surplus Auction Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-AUCTION-CLOSED u403)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var auction-counter uint u0)
(define-data-var admin principal tx-sender)

(define-map auctions
  { auction-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    department: (string-ascii 50),
    status: (string-ascii 20),
    created-at: uint,
    start-price: uint,
    current-bid: uint,
    highest-bidder: principal,
    end-block: uint
  }
)

(define-map auction-items
  { auction-id: uint, item-index: uint }
  {
    item-name: (string-ascii 100),
    condition: (string-ascii 20),
    quantity: uint
  }
)

(define-map bid-history
  { auction-id: uint, bid-index: uint }
  {
    bidder: principal,
    amount: uint,
    bid-time: uint
  }
)

(define-read-only (get-auction (auction-id uint))
  (map-get? auctions { auction-id: auction-id })
)

(define-read-only (get-auction-item (auction-id uint) (item-index uint))
  (map-get? auction-items { auction-id: auction-id, item-index: item-index })
)

(define-read-only (get-total-auctions)
  (var-get auction-counter)
)

(define-public (create-auction (title (string-ascii 100)) (description (string-ascii 500)) (department (string-ascii 50)) (start-price uint) (duration uint))
  (if (is-eq tx-sender (var-get admin))
    (let ((new-id (+ (var-get auction-counter) u1)))
      (map-set auctions
        { auction-id: new-id }
        {
          title: title,
          description: description,
          department: department,
          status: "active",
          created-at: burn-block-height,
          start-price: start-price,
          current-bid: start-price,
          highest-bidder: tx-sender,
          end-block: (+ burn-block-height duration)
        }
      )
      (var-set auction-counter new-id)
      (ok new-id)
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-public (add-auction-item (auction-id uint) (item-index uint) (item-name (string-ascii 100)) (condition (string-ascii 20)) (quantity uint))
  (if (is-eq tx-sender (var-get admin))
    (match (map-get? auctions { auction-id: auction-id })
      auction-data
      (begin
        (map-set auction-items
          { auction-id: auction-id, item-index: item-index }
          {
            item-name: item-name,
            condition: condition,
            quantity: quantity
          }
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-public (place-bid (auction-id uint) (bid-amount uint))
  (match (map-get? auctions { auction-id: auction-id })
    auction-data
    (if (< burn-block-height (get end-block auction-data))
      (if (> bid-amount (get current-bid auction-data))
        (begin
          (map-set auctions
            { auction-id: auction-id }
            (merge auction-data { current-bid: bid-amount, highest-bidder: tx-sender })
          )
          (ok true)
        )
        (err ERR-INVALID-STATUS)
      )
      (err ERR-AUCTION-CLOSED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (close-auction (auction-id uint))
  (if (is-eq tx-sender (var-get admin))
    (match (map-get? auctions { auction-id: auction-id })
      auction-data
      (begin
        (map-set auctions
          { auction-id: auction-id }
          (merge auction-data { status: "closed" })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-public (set-admin (new-admin principal))
  (if (is-eq tx-sender (var-get admin))
    (begin
      (var-set admin new-admin)
      (ok true)
    )
    (err ERR-UNAUTHORIZED)
  )
)
