;; Green Energy P2P Market
;; Peer-to-peer renewable energy trading platform

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-listing (err u103))
(define-constant err-insufficient-energy (err u104))
(define-constant err-oversupply (err u105))
(define-constant err-grid-violation (err u106))
(define-constant err-listing-expired (err u107))
(define-constant err-already-matched (err u108))

;; Data Variables
(define-data-var listing-nonce uint u0)
(define-data-var trade-nonce uint u0)
(define-data-var grid-capacity uint u100000) ;; kWh
(define-data-var current-grid-load uint u0)
(define-data-var base-price-per-kwh uint u10) ;; Base price in micro-STX

;; Energy Listings
(define-map energy-listings
  { listing-id: uint }
  {
    seller: principal,
    energy-amount: uint, ;; in kWh
    price-per-kwh: uint,
    listing-block: uint,
    expiry-block: uint,
    is-available: bool,
    meter-reading: uint,
    location-zone: (string-ascii 20)
  }
)

;; Energy Requests
(define-map energy-requests
  { request-id: uint }
  {
    buyer: principal,
    energy-needed: uint,
    max-price-per-kwh: uint,
    request-block: uint,
    is-fulfilled: bool,
    location-zone: (string-ascii 20)
  }
)

;; Completed Trades
(define-map completed-trades
  { trade-id: uint }
  {
    seller: principal,
    buyer: principal,
    energy-amount: uint,
    price-per-kwh: uint,
    total-cost: uint,
    trade-block: uint,
    grid-compliant: bool
  }
)

;; User Energy Balance
(define-map user-energy-balance
  { user: principal }
  {
    total-produced: uint,
    total-consumed: uint,
    total-sold: uint,
    total-bought: uint,
    reputation-score: uint
  }
)

;; Grid Compliance Checks
(define-map grid-status
  { zone: (string-ascii 20) }
  {
    current-load: uint,
    capacity: uint,
    is-accepting: bool
  }
)

;; Read-only functions

(define-read-only (get-listing (listing-id uint))
  (map-get? energy-listings { listing-id: listing-id })
)

(define-read-only (get-request (request-id uint))
  (map-get? energy-requests { request-id: request-id })
)

(define-read-only (get-trade (trade-id uint))
  (map-get? completed-trades { trade-id: trade-id })
)

(define-read-only (get-user-balance (user principal))
  (map-get? user-energy-balance { user: user })
)

(define-read-only (get-grid-capacity)
  (ok (var-get grid-capacity))
)

(define-read-only (get-current-grid-load)
  (ok (var-get current-grid-load))
)

(define-read-only (calculate-dynamic-price (energy-amount uint))
  (let
    (
      (base-price (var-get base-price-per-kwh))
      (grid-load (var-get current-grid-load))
      (capacity (var-get grid-capacity))
      (load-ratio (/ (* grid-load u100) capacity))
    )
    ;; Price increases with grid load
    (if (> load-ratio u80)
      (ok (* base-price u2)) ;; 2x price when grid at 80%+ capacity
      (ok base-price)
    )
  )
)

;; Private functions

(define-private (update-user-balance (user principal) (action (string-ascii 10)) (amount uint))
  (let
    (
      (current-balance (default-to 
        { total-produced: u0, total-consumed: u0, total-sold: u0, total-bought: u0, reputation-score: u100 }
        (map-get? user-energy-balance { user: user })))
    )
    (if (is-eq action "SELL")
      (map-set user-energy-balance
        { user: user }
        (merge current-balance { 
          total-sold: (+ (get total-sold current-balance) amount),
          reputation-score: (+ (get reputation-score current-balance) u1)
        })
      )
      (map-set user-energy-balance
        { user: user }
        (merge current-balance { 
          total-bought: (+ (get total-bought current-balance) amount),
          reputation-score: (+ (get reputation-score current-balance) u1)
        })
      )
    )
    true
  )
)

;; Public functions

(define-public (list-energy 
  (energy-amount uint) 
  (price-per-kwh uint) 
  (duration-blocks uint)
  (meter-reading uint)
  (location-zone (string-ascii 20)))
  (let
    (
      (listing-id (var-get listing-nonce))
    )
    (asserts! (> energy-amount u0) err-invalid-listing)
    (asserts! (> price-per-kwh u0) err-invalid-listing)
    (asserts! (> duration-blocks u0) err-invalid-listing)
    (map-set energy-listings
      { listing-id: listing-id }
      {
        seller: tx-sender,
        energy-amount: energy-amount,
        price-per-kwh: price-per-kwh,
        listing-block: stacks-block-height,
        expiry-block: (+ stacks-block-height duration-blocks),
        is-available: true,
        meter-reading: meter-reading,
        location-zone: location-zone
      }
    )
    (var-set listing-nonce (+ listing-id u1))
    (ok listing-id)
  )
)

(define-public (create-energy-request
  (energy-needed uint)
  (max-price-per-kwh uint)
  (location-zone (string-ascii 20)))
  (let
    (
      (request-id (var-get listing-nonce))
    )
    (asserts! (> energy-needed u0) err-invalid-listing)
    (asserts! (> max-price-per-kwh u0) err-invalid-listing)
    (map-set energy-requests
      { request-id: request-id }
      {
        buyer: tx-sender,
        energy-needed: energy-needed,
        max-price-per-kwh: max-price-per-kwh,
        request-block: stacks-block-height,
        is-fulfilled: false,
        location-zone: location-zone
      }
    )
    (ok request-id)
  )
)

(define-public (execute-trade (listing-id uint) (energy-amount uint))
  (let
    (
      (listing (unwrap! (map-get? energy-listings { listing-id: listing-id }) err-not-found))
      (trade-id (var-get trade-nonce))
      (total-cost (* energy-amount (get price-per-kwh listing)))
      (new-grid-load (+ (var-get current-grid-load) energy-amount))
    )
    (asserts! (get is-available listing) err-listing-expired)
    (asserts! (<= stacks-block-height (get expiry-block listing)) err-listing-expired)
    (asserts! (<= energy-amount (get energy-amount listing)) err-insufficient-energy)
    (asserts! (<= new-grid-load (var-get grid-capacity)) err-oversupply)
    (asserts! (not (is-eq tx-sender (get seller listing))) err-unauthorized)
    
    ;; Record trade
    (map-set completed-trades
      { trade-id: trade-id }
      {
        seller: (get seller listing),
        buyer: tx-sender,
        energy-amount: energy-amount,
        price-per-kwh: (get price-per-kwh listing),
        total-cost: total-cost,
        trade-block: stacks-block-height,
        grid-compliant: true
      }
    )
    
    ;; Update listing
    (if (is-eq energy-amount (get energy-amount listing))
      (map-set energy-listings
        { listing-id: listing-id }
        (merge listing { is-available: false })
      )
      (map-set energy-listings
        { listing-id: listing-id }
        (merge listing { energy-amount: (- (get energy-amount listing) energy-amount) })
      )
    )
    
    ;; Update balances
    (update-user-balance (get seller listing) "SELL" energy-amount)
    (update-user-balance tx-sender "BUY" energy-amount)
    
    ;; Update grid load
    (var-set current-grid-load new-grid-load)
    (var-set trade-nonce (+ trade-id u1))
    
    (ok trade-id)
  )
)

(define-public (cancel-listing (listing-id uint))
  (let
    (
      (listing (unwrap! (map-get? energy-listings { listing-id: listing-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get seller listing)) err-unauthorized)
    (map-set energy-listings
      { listing-id: listing-id }
      (merge listing { is-available: false })
    )
    (ok true)
  )
)

(define-public (update-grid-capacity (new-capacity uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set grid-capacity new-capacity)
    (ok true)
  )
)

(define-public (update-base-price (new-price uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> new-price u0) err-invalid-listing)
    (var-set base-price-per-kwh new-price)
    (ok true)
  )
)

(define-public (reduce-grid-load (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (>= (var-get current-grid-load) amount) err-grid-violation)
    (var-set current-grid-load (- (var-get current-grid-load) amount))
    (ok true)
  )
)

;; title: green-energy-p2p-market
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

