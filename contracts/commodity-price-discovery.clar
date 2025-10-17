;; Commodity Price Discovery Contract
;; Facilitate agricultural commodity price discovery and market transparency, aggregate supply and demand data,
;; provide pricing information, coordinate trading activities, and optimize market efficiency

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-input (err u102))
(define-constant err-insufficient-permissions (err u103))
(define-constant err-market-closed (err u104))
(define-constant err-insufficient-quantity (err u105))
(define-constant err-invalid-price (err u106))

;; Data Variables
(define-data-var next-commodity-id uint u1)
(define-data-var next-listing-id uint u1)
(define-data-var next-bid-id uint u1)
(define-data-var next-trade-id uint u1)
(define-data-var contract-admin principal tx-sender)
(define-data-var total-volume-traded uint u0)
(define-data-var total-transactions uint u0)
(define-data-var market-status (string-ascii 20) "open")

;; Data Maps
(define-map commodities
  { commodity-id: uint }
  {
    name: (string-ascii 50),
    category: (string-ascii 30),
    unit-of-measure: (string-ascii 20),
    quality-standards: (string-ascii 200),
    seasonal-factors: (string-ascii 100),
    created-by: principal,
    created-date: uint,
    active: bool
  }
)

(define-map supply-listings
  { listing-id: uint }
  {
    commodity-id: uint,
    farmer: principal,
    quantity-available: uint,
    asking-price: uint,
    quality-grade: (string-ascii 20),
    harvest-date: uint,
    location: (string-ascii 100),
    storage-facility: (string-ascii 100),
    delivery-terms: (string-ascii 50),
    listing-date: uint,
    expiry-date: uint,
    status: (string-ascii 20)
  }
)

(define-map demand-bids
  { bid-id: uint }
  {
    commodity-id: uint,
    buyer: principal,
    quantity-needed: uint,
    max-price: uint,
    quality-requirements: (string-ascii 200),
    delivery-location: (string-ascii 100),
    delivery-deadline: uint,
    bid-date: uint,
    bid-expiry: uint,
    status: (string-ascii 20)
  }
)

(define-map market-prices
  { commodity-id: uint, date: uint }
  {
    opening-price: uint,
    closing-price: uint,
    high-price: uint,
    low-price: uint,
    volume-traded: uint,
    number-of-trades: uint,
    price-change: int,
    volatility-index: uint
  }
)

(define-map trades
  { trade-id: uint }
  {
    listing-id: uint,
    bid-id: uint,
    commodity-id: uint,
    seller: principal,
    buyer: principal,
    quantity: uint,
    agreed-price: uint,
    trade-date: uint,
    settlement-date: uint,
    delivery-status: (string-ascii 20),
    payment-status: (string-ascii 20)
  }
)

(define-map market-statistics
  { commodity-id: uint, period: uint }
  {
    avg-price: uint,
    total-supply: uint,
    total-demand: uint,
    supply-demand-ratio: uint,
    price-trend: (string-ascii 20),
    market-liquidity: uint,
    active-traders: uint,
    price-volatility: uint
  }
)

(define-map farmer-profiles
  { farmer: principal }
  {
    farm-name: (string-ascii 100),
    location: (string-ascii 100),
    farm-size: uint,
    specialties: (string-ascii 200),
    certifications: (string-ascii 200),
    reputation-score: uint,
    total-trades: uint,
    registration-date: uint
  }
)

;; Private Functions

;; Authorization checks
(define-private (is-contract-admin (user principal))
  (is-eq user (var-get contract-admin))
)

(define-private (is-market-open)
  (is-eq (var-get market-status) "open")
)

;; Price calculation helpers
(define-private (calculate-weighted-average-price (commodity-id uint))
  (let (
    ;; Simplified calculation - in production would aggregate all recent trades
    (base-price u1000) ;; Base price per unit
    (supply-factor u100)
    (demand-factor u120)
  )
    (/ (* base-price demand-factor) supply-factor)
  )
)

(define-private (calculate-supply-demand-ratio (total-supply uint) (total-demand uint))
  (if (> total-demand u0)
    (/ (* total-supply u100) total-demand)
    u0
  )
)

(define-private (update-market-statistics (commodity-id uint) (trade-price uint) (quantity uint))
  (let (
    (current-period (/ stacks-block-height u1000)) ;; Simplified period calculation
    (current-stats (default-to 
      {
        avg-price: u0,
        total-supply: u0,
        total-demand: u0,
        supply-demand-ratio: u100,
        price-trend: "stable",
        market-liquidity: u0,
        active-traders: u0,
        price-volatility: u0
      }
      (map-get? market-statistics { commodity-id: commodity-id, period: current-period })
    ))
  )
    (map-set market-statistics
      { commodity-id: commodity-id, period: current-period }
      (merge current-stats {
        avg-price: (/ (+ (get avg-price current-stats) trade-price) u2),
        market-liquidity: (+ (get market-liquidity current-stats) quantity)
      })
    )
  )
)

;; Public Functions

;; Register commodity type
(define-public (register-commodity
  (name (string-ascii 50))
  (category (string-ascii 30))
  (unit-of-measure (string-ascii 20))
  (quality-standards (string-ascii 200))
  (seasonal-factors (string-ascii 100))
)
  (let (
    (commodity-id (var-get next-commodity-id))
  )
    (asserts! (> (len name) u0) err-invalid-input)
    (asserts! (> (len category) u0) err-invalid-input)
    
    (map-set commodities
      { commodity-id: commodity-id }
      {
        name: name,
        category: category,
        unit-of-measure: unit-of-measure,
        quality-standards: quality-standards,
        seasonal-factors: seasonal-factors,
        created-by: tx-sender,
        created-date: stacks-block-height,
        active: true
      }
    )
    
    (var-set next-commodity-id (+ commodity-id u1))
    (ok commodity-id)
  )
)

;; Register farmer profile
(define-public (register-farmer
  (farm-name (string-ascii 100))
  (location (string-ascii 100))
  (farm-size uint)
  (specialties (string-ascii 200))
  (certifications (string-ascii 200))
)
  (begin
    (asserts! (> (len farm-name) u0) err-invalid-input)
    (asserts! (> farm-size u0) err-invalid-input)
    
    (map-set farmer-profiles
      { farmer: tx-sender }
      {
        farm-name: farm-name,
        location: location,
        farm-size: farm-size,
        specialties: specialties,
        certifications: certifications,
        reputation-score: u100, ;; Starting reputation
        total-trades: u0,
        registration-date: stacks-block-height
      }
    )
    
    (ok true)
  )
)

;; Create supply listing
(define-public (create-supply-listing
  (commodity-id uint)
  (quantity-available uint)
  (asking-price uint)
  (quality-grade (string-ascii 20))
  (harvest-date uint)
  (location (string-ascii 100))
  (storage-facility (string-ascii 100))
  (delivery-terms (string-ascii 50))
  (expiry-days uint)
)
  (let (
    (listing-id (var-get next-listing-id))
    (commodity (unwrap! (map-get? commodities { commodity-id: commodity-id }) err-not-found))
    (expiry-date (+ stacks-block-height (* expiry-days u144))) ;; Approximate blocks per day
  )
    (asserts! (is-market-open) err-market-closed)
    (asserts! (> quantity-available u0) err-invalid-input)
    (asserts! (> asking-price u0) err-invalid-price)
    
    (map-set supply-listings
      { listing-id: listing-id }
      {
        commodity-id: commodity-id,
        farmer: tx-sender,
        quantity-available: quantity-available,
        asking-price: asking-price,
        quality-grade: quality-grade,
        harvest-date: harvest-date,
        location: location,
        storage-facility: storage-facility,
        delivery-terms: delivery-terms,
        listing-date: stacks-block-height,
        expiry-date: expiry-date,
        status: "active"
      }
    )
    
    (var-set next-listing-id (+ listing-id u1))
    (ok listing-id)
  )
)

;; Create demand bid
(define-public (create-demand-bid
  (commodity-id uint)
  (quantity-needed uint)
  (max-price uint)
  (quality-requirements (string-ascii 200))
  (delivery-location (string-ascii 100))
  (delivery-deadline uint)
  (bid-expiry-days uint)
)
  (let (
    (bid-id (var-get next-bid-id))
    (commodity (unwrap! (map-get? commodities { commodity-id: commodity-id }) err-not-found))
    (bid-expiry (+ stacks-block-height (* bid-expiry-days u144)))
  )
    (asserts! (is-market-open) err-market-closed)
    (asserts! (> quantity-needed u0) err-invalid-input)
    (asserts! (> max-price u0) err-invalid-price)
    
    (map-set demand-bids
      { bid-id: bid-id }
      {
        commodity-id: commodity-id,
        buyer: tx-sender,
        quantity-needed: quantity-needed,
        max-price: max-price,
        quality-requirements: quality-requirements,
        delivery-location: delivery-location,
        delivery-deadline: delivery-deadline,
        bid-date: stacks-block-height,
        bid-expiry: bid-expiry,
        status: "active"
      }
    )
    
    (var-set next-bid-id (+ bid-id u1))
    (ok bid-id)
  )
)

;; Execute trade
(define-public (execute-trade
  (listing-id uint)
  (bid-id uint)
  (quantity uint)
  (agreed-price uint)
)
  (let (
    (trade-id (var-get next-trade-id))
    (listing (unwrap! (map-get? supply-listings { listing-id: listing-id }) err-not-found))
    (bid (unwrap! (map-get? demand-bids { bid-id: bid-id }) err-not-found))
  )
    (asserts! (is-market-open) err-market-closed)
    (asserts! (is-eq (get commodity-id listing) (get commodity-id bid)) err-invalid-input)
    (asserts! (<= quantity (get quantity-available listing)) err-insufficient-quantity)
    (asserts! (<= quantity (get quantity-needed bid)) err-insufficient-quantity)
    (asserts! (<= agreed-price (get max-price bid)) err-invalid-price)
    (asserts! (>= agreed-price (get asking-price listing)) err-invalid-price)
    
    ;; Create trade record
    (map-set trades
      { trade-id: trade-id }
      {
        listing-id: listing-id,
        bid-id: bid-id,
        commodity-id: (get commodity-id listing),
        seller: (get farmer listing),
        buyer: (get buyer bid),
        quantity: quantity,
        agreed-price: agreed-price,
        trade-date: stacks-block-height,
        settlement-date: (+ stacks-block-height u144), ;; T+1 settlement
        delivery-status: "pending",
        payment-status: "pending"
      }
    )
    
    ;; Update listing quantity
    (map-set supply-listings
      { listing-id: listing-id }
      (merge listing {
        quantity-available: (- (get quantity-available listing) quantity),
        status: (if (is-eq (- (get quantity-available listing) quantity) u0) "completed" "partial")
      })
    )
    
    ;; Update bid quantity
    (map-set demand-bids
      { bid-id: bid-id }
      (merge bid {
        quantity-needed: (- (get quantity-needed bid) quantity),
        status: (if (is-eq (- (get quantity-needed bid) quantity) u0) "completed" "partial")
      })
    )
    
    ;; Update global statistics
    (var-set total-volume-traded (+ (var-get total-volume-traded) quantity))
    (var-set total-transactions (+ (var-get total-transactions) u1))
    (var-set next-trade-id (+ trade-id u1))
    
    ;; Update market statistics
    (update-market-statistics (get commodity-id listing) agreed-price quantity)
    
    (ok trade-id)
  )
)

;; Update market prices (daily)
(define-public (update-daily-prices (commodity-id uint))
  (let (
    (current-date (/ stacks-block-height u144)) ;; Simplified daily calculation
    (weighted-price (calculate-weighted-average-price commodity-id))
  )
    (asserts! (is-contract-admin tx-sender) err-owner-only)
    
    (map-set market-prices
      { commodity-id: commodity-id, date: current-date }
      {
        opening-price: weighted-price,
        closing-price: weighted-price,
        high-price: (+ weighted-price u50), ;; Simplified calculation
        low-price: (if (> weighted-price u50) (- weighted-price u50) u1),
        volume-traded: u0, ;; Would aggregate from trades
        number-of-trades: u0,
        price-change: 0, ;; Would calculate from previous day
        volatility-index: u10 ;; Simplified volatility measure
      }
    )
    
    (ok true)
  )
)

;; Set market status
(define-public (set-market-status (status (string-ascii 20)))
  (begin
    (asserts! (is-contract-admin tx-sender) err-owner-only)
    (var-set market-status status)
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-commodity (commodity-id uint))
  (map-get? commodities { commodity-id: commodity-id })
)

(define-read-only (get-supply-listing (listing-id uint))
  (map-get? supply-listings { listing-id: listing-id })
)

(define-read-only (get-demand-bid (bid-id uint))
  (map-get? demand-bids { bid-id: bid-id })
)

(define-read-only (get-trade (trade-id uint))
  (map-get? trades { trade-id: trade-id })
)

(define-read-only (get-market-price (commodity-id uint) (date uint))
  (map-get? market-prices { commodity-id: commodity-id, date: date })
)

(define-read-only (get-market-statistics (commodity-id uint) (period uint))
  (map-get? market-statistics { commodity-id: commodity-id, period: period })
)

(define-read-only (get-farmer-profile (farmer principal))
  (map-get? farmer-profiles { farmer: farmer })
)

(define-read-only (get-current-market-price (commodity-id uint))
  (let (
    (current-date (/ stacks-block-height u144))
  )
    (map-get? market-prices { commodity-id: commodity-id, date: current-date })
  )
)

(define-read-only (get-platform-stats)
  {
    admin: (var-get contract-admin),
    total-commodities: (- (var-get next-commodity-id) u1),
    total-listings: (- (var-get next-listing-id) u1),
    total-bids: (- (var-get next-bid-id) u1),
    total-trades: (- (var-get next-trade-id) u1),
    volume-traded: (var-get total-volume-traded),
    transactions: (var-get total-transactions),
    market-status: (var-get market-status)
  }
)

