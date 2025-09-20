;; Trading Engine Smart Contract
;; Facilitate buying, selling, and retiring of carbon credits

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u600))
(define-constant err-not-found (err u601))
(define-constant err-invalid-parameters (err u602))
(define-constant err-unauthorized (err u603))
(define-constant err-insufficient-balance (err u604))
(define-constant err-order-expired (err u605))
(define-constant trading-fee-basis-points u25) ;; 0.25% trading fee

;; data structures
(define-map trading-orders uint {
    order-type: (string-ascii 10), ;; "buy" or "sell"
    trader: principal,
    credit-type: (string-ascii 50),
    quantity: uint,
    price-per-credit: uint,
    total-value: uint,
    status: (string-ascii 15), ;; "active", "filled", "cancelled"
    created-at: uint,
    expires-at: uint,
    filled-at: (optional uint)
})

(define-map user-portfolios principal {
    total-credits-owned: uint,
    total-credits-sold: uint,
    total-spent: uint,
    total-earned: uint,
    trading-volume: uint,
    reputation-score: uint,
    joined-at: uint
})

(define-map credit-ownership {owner: principal, credit-id: uint} {
    quantity: uint,
    acquired-at: uint,
    cost-basis: uint
})

(define-map market-stats (string-ascii 50) {
    current-price: uint,
    volume-24h: uint,
    total-traded: uint,
    active-orders: uint,
    last-updated: uint
})

;; data vars
(define-data-var next-order-id uint u1)
(define-data-var total-orders uint u0)
(define-data-var total-volume uint u0)
(define-data-var platform-fees-collected uint u0)
(define-data-var contract-active bool true)

;; private functions
(define-private (calculate-trading-fee (amount uint))
    (/ (* amount trading-fee-basis-points) u10000))

(define-private (update-market-stats (credit-type (string-ascii 50)) (price uint) (volume uint))
    (let ((current-stats (default-to 
                          {current-price: u0, volume-24h: u0, total-traded: u0, 
                           active-orders: u0, last-updated: u0}
                          (map-get? market-stats credit-type))))
        (map-set market-stats credit-type (merge current-stats {
            current-price: price,
            volume-24h: (+ (get volume-24h current-stats) volume),
            total-traded: (+ (get total-traded current-stats) volume),
            last-updated: stacks-block-height
        }))
        (ok true)))

;; public functions
(define-public (create-buy-order (credit-type (string-ascii 50)) (quantity uint) (price-per-credit uint) (expires-at uint))
    (let ((order-id (var-get next-order-id))
          (total-value (* quantity price-per-credit))
          (trading-fee (calculate-trading-fee total-value)))
        
        (asserts! (var-get contract-active) err-unauthorized)
        (asserts! (> quantity u0) err-invalid-parameters)
        (asserts! (> price-per-credit u0) err-invalid-parameters)
        (asserts! (> expires-at stacks-block-height) err-invalid-parameters)
        
        ;; Transfer payment + fee to contract
        (try! (stx-transfer? (+ total-value trading-fee) tx-sender (as-contract tx-sender)))
        
        (map-set trading-orders order-id {
            order-type: "buy",
            trader: tx-sender,
            credit-type: credit-type,
            quantity: quantity,
            price-per-credit: price-per-credit,
            total-value: total-value,
            status: "active",
            created-at: stacks-block-height,
            expires-at: expires-at,
            filled-at: none
        })
        
        (var-set next-order-id (+ order-id u1))
        (var-set total-orders (+ (var-get total-orders) u1))
        (var-set platform-fees-collected (+ (var-get platform-fees-collected) trading-fee))
        
        (ok order-id)))

(define-public (create-sell-order (credit-id uint) (quantity uint) (price-per-credit uint) (expires-at uint))
    (let ((order-id (var-get next-order-id)))
        
        (asserts! (var-get contract-active) err-unauthorized)
        (asserts! (> quantity u0) err-invalid-parameters)
        (asserts! (> price-per-credit u0) err-invalid-parameters)
        (asserts! (> expires-at stacks-block-height) err-invalid-parameters)
        
        (map-set trading-orders order-id {
            order-type: "sell",
            trader: tx-sender,
            credit-type: "carbon-credit",
            quantity: quantity,
            price-per-credit: price-per-credit,
            total-value: (* quantity price-per-credit),
            status: "active",
            created-at: stacks-block-height,
            expires-at: expires-at,
            filled-at: none
        })
        
        (var-set next-order-id (+ order-id u1))
        (var-set total-orders (+ (var-get total-orders) u1))
        
        (ok order-id)))

(define-public (execute-trade (buy-order-id uint) (sell-order-id uint) (trade-quantity uint))
    (let ((buy-order (unwrap! (map-get? trading-orders buy-order-id) err-not-found))
          (sell-order (unwrap! (map-get? trading-orders sell-order-id) err-not-found))
          (trade-value (* trade-quantity (get price-per-credit buy-order))))
        
        (asserts! (var-get contract-active) err-unauthorized)
        (asserts! (is-eq (get order-type buy-order) "buy") err-invalid-parameters)
        (asserts! (is-eq (get order-type sell-order) "sell") err-invalid-parameters)
        (asserts! (is-eq (get status buy-order) "active") err-invalid-parameters)
        (asserts! (is-eq (get status sell-order) "active") err-invalid-parameters)
        (asserts! (<= trade-quantity (get quantity buy-order)) err-invalid-parameters)
        (asserts! (<= trade-quantity (get quantity sell-order)) err-invalid-parameters)
        
        ;; Transfer payment to seller
        (try! (as-contract (stx-transfer? trade-value tx-sender (get trader sell-order))))
        
        ;; Update order statuses
        (map-set trading-orders buy-order-id (merge buy-order {
            quantity: (- (get quantity buy-order) trade-quantity),
            status: (if (is-eq (- (get quantity buy-order) trade-quantity) u0) "filled" "active")
        }))
        
        (map-set trading-orders sell-order-id (merge sell-order {
            quantity: (- (get quantity sell-order) trade-quantity),
            status: (if (is-eq (- (get quantity sell-order) trade-quantity) u0) "filled" "active")
        }))
        
        ;; Market stats would be updated here
        
        (var-set total-volume (+ (var-get total-volume) trade-value))
        
        (ok trade-value)))

(define-public (cancel-order (order-id uint))
    (let ((order-data (unwrap! (map-get? trading-orders order-id) err-not-found)))
        
        (asserts! (is-eq tx-sender (get trader order-data)) err-unauthorized)
        (asserts! (is-eq (get status order-data) "active") err-invalid-parameters)
        
        ;; Refund buy order if applicable
        (if (is-eq (get order-type order-data) "buy")
            (try! (as-contract (stx-transfer? (get total-value order-data) tx-sender (get trader order-data))))
            true)
        
        (map-set trading-orders order-id (merge order-data {
            status: "cancelled"
        }))
        
        (ok true)))

;; read-only functions
(define-read-only (get-order-details (order-id uint))
    (map-get? trading-orders order-id))

(define-read-only (get-user-portfolio (user principal))
    (map-get? user-portfolios user))

(define-read-only (get-market-stats (credit-type (string-ascii 50)))
    (map-get? market-stats credit-type))

(define-read-only (get-trading-stats)
    {
        total-orders: (var-get total-orders),
        total-volume: (var-get total-volume),
        platform-fees-collected: (var-get platform-fees-collected),
        next-order-id: (var-get next-order-id),
        contract-active: (var-get contract-active)
    })

