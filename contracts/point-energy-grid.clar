;; ===============================================
;; DECENTRALIZED COMMUNITY ENERGY GRID
;; ===============================================
;; A comprehensive platform for community energy sharing,
;; distribution, and governance with advanced monitoring
;; and abundance creation mechanisms.

;; ===============================================
;; CONTRACT 1: ENERGY GRID CORE
;; contracts/energy-grid-core.clar
;; ===============================================

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INSUFFICIENT-ENERGY (err u101))
(define-constant ERR-INVALID-AMOUNT (err u102))
(define-constant ERR-NODE-NOT-FOUND (err u103))
(define-constant ERR-ALREADY-EXISTS (err u104))
(define-constant ERR-INVALID-COORDINATES (err u105))

;; Energy unit scaling (1 unit = 1000 watts)
(define-constant ENERGY-SCALE u1000)
(define-constant MAX-ENERGY-UNITS u1000000)

;; Data Variables
(define-data-var total-grid-energy uint u0)
(define-data-var active-nodes uint u0)
(define-data-var energy-price-per-unit uint u100) ;; in microSTX
(define-data-var grid-efficiency uint u9500) ;; 95% efficiency (basis points)

;; Energy Node Structure
(define-map energy-nodes
  { node-id: uint }
  {
    owner: principal,
    location-x: int,
    location-y: int,
    energy-capacity: uint,
    current-output: uint,
    energy-generated: uint,
    energy-consumed: uint,
    online-since: uint,
    node-type: (string-ascii 20),
    efficiency-rating: uint
  }
)

;; Community Member Energy Accounts
(define-map energy-accounts
  { member: principal }
  {
    energy-balance: uint,
    total-contributed: uint,
    total-consumed: uint,
    reputation-score: uint,
    joined-at: uint
  }
)

;; Energy Distribution Records
(define-map energy-distributions
  { distribution-id: uint }
  {
    from-node: uint,
    to-member: principal,
    energy-amount: uint,
    timestamp: uint,
    distribution-cost: uint
  }
)

;; Grid Monitoring Data
(define-map grid-metrics
  { metric-block: uint }
  {
    total-energy-flow: uint,
    efficiency-rating: uint,
    active-node-count: uint,
    community-satisfaction: uint,
    timestamp: uint
  }
)

;; Quantum Field Simulation Data
(define-map quantum-field-data
  { field-id: uint }
  {
    field-strength: uint,
    coherence-level: uint,
    fluctuation-rate: uint,
    harvest-potential: uint,
    last-measurement: uint
  }
)

;; Next ID Counters
(define-data-var next-node-id uint u1)
(define-data-var next-distribution-id uint u1)
(define-data-var next-field-id uint u1)

;; ===============================================
;; NODE MANAGEMENT FUNCTIONS
;; ===============================================

;; Register new energy node
(define-public (register-node (location-x int) (location-y int) (capacity uint) (node-type (string-ascii 20)))
  (let
    (
      (node-id (var-get next-node-id))
      (current-block stacks-block-height)
    )
    (asserts! (> capacity u0) ERR-INVALID-AMOUNT)
    (asserts! (<= capacity MAX-ENERGY-UNITS) ERR-INVALID-AMOUNT)
    (asserts! (and (>= location-x -1000) (<= location-x 1000)) ERR-INVALID-COORDINATES)
    (asserts! (and (>= location-y -1000) (<= location-y 1000)) ERR-INVALID-COORDINATES)

    (map-set energy-nodes
      { node-id: node-id }
      {
        owner: tx-sender,
        location-x: location-x,
        location-y: location-y,
        energy-capacity: capacity,
        current-output: u0,
        energy-generated: u0,
        energy-consumed: u0,
        online-since: current-block,
        node-type: node-type,
        efficiency-rating: u8000 ;; Default 80% efficiency
      }
    )

    ;; Initialize energy account if not exists
    (if (is-none (map-get? energy-accounts { member: tx-sender }))
      (map-set energy-accounts
        { member: tx-sender }
        {
          energy-balance: u0,
          total-contributed: u0,
          total-consumed: u0,
          reputation-score: u1000,
          joined-at: current-block
        }
      )
      true
    )

    (var-set next-node-id (+ node-id u1))
    (var-set active-nodes (+ (var-get active-nodes) u1))

    (ok node-id)
  )
)

;; Update node energy output
(define-public (update-node-output (node-id uint) (new-output uint))
  (let
    (
      (node-data (unwrap! (map-get? energy-nodes { node-id: node-id }) ERR-NODE-NOT-FOUND))
      (current-block stacks-block-height)
    )
    (asserts! (is-eq (get owner node-data) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-output (get energy-capacity node-data)) ERR-INVALID-AMOUNT)

    (map-set energy-nodes
      { node-id: node-id }
      (merge node-data {
        current-output: new-output,
        energy-generated: (+ (get energy-generated node-data) new-output)
      })
    )

    ;; Update total grid energy
    (var-set total-grid-energy (+ (var-get total-grid-energy) new-output))

    ;; Update member's contribution
    (let
      (
        (account (unwrap! (map-get? energy-accounts { member: tx-sender }) ERR-NOT-AUTHORIZED))
      )
      (map-set energy-accounts
        { member: tx-sender }
        (merge account {
          energy-balance: (+ (get energy-balance account) new-output),
          total-contributed: (+ (get total-contributed account) new-output),
          reputation-score: (+ (get reputation-score account) (/ new-output u100))
        })
      )
    )

    (ok true)
  )
)

;; ===============================================
;; ENERGY DISTRIBUTION FUNCTIONS
;; ===============================================

;; Distribute energy to community member
(define-public (distribute-energy (to-member principal) (energy-amount uint))
  (let
    (
      (distribution-id (var-get next-distribution-id))
      (current-block stacks-block-height)
      (distribution-cost (/ (* energy-amount (var-get energy-price-per-unit)) u1000))
      (sender-account (unwrap! (map-get? energy-accounts { member: tx-sender }) ERR-NOT-AUTHORIZED))
      (recipient-account (unwrap! (map-get? energy-accounts { member: to-member }) ERR-NOT-AUTHORIZED))
    )
    (asserts! (> energy-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (>= (get energy-balance sender-account) energy-amount) ERR-INSUFFICIENT-ENERGY)

    ;; Update sender's account
    (map-set energy-accounts
      { member: tx-sender }
      (merge sender-account {
        energy-balance: (- (get energy-balance sender-account) energy-amount)
      })
    )

    ;; Update recipient's account
    (map-set energy-accounts
      { member: to-member }
      (merge recipient-account {
        energy-balance: (+ (get energy-balance recipient-account) energy-amount),
        total-consumed: (+ (get total-consumed recipient-account) energy-amount)
      })
    )

    ;; Record distribution
    (map-set energy-distributions
      { distribution-id: distribution-id }
      {
        from-node: u0, ;; Direct member-to-member transfer
        to-member: to-member,
        energy-amount: energy-amount,
        timestamp: current-block,
        distribution-cost: distribution-cost
      }
    )

    (var-set next-distribution-id (+ distribution-id u1))

    (ok distribution-id)
  )
)

;; ===============================================
;; QUANTUM FIELD SIMULATION FUNCTIONS
;; ===============================================

;; Simulate quantum field measurement and energy harvesting
(define-public (measure-quantum-field (field-x int) (field-y int))
  (let
    (
      (field-id (var-get next-field-id))
      (current-block stacks-block-height)
      ;; Simulate field measurements using block data
      (field-strength (mod (+ (to-uint field-x) (to-uint field-y) current-block) u10000))
      (coherence-level (mod (* current-block u7) u1000))
      (fluctuation-rate (mod (+ field-strength coherence-level) u500))
      (harvest-potential (/ (* field-strength coherence-level) u100))
    )

    (map-set quantum-field-data
      { field-id: field-id }
      {
        field-strength: field-strength,
        coherence-level: coherence-level,
        fluctuation-rate: fluctuation-rate,
        harvest-potential: harvest-potential,
        last-measurement: current-block
      }
    )

    ;; Add harvested energy to measuring member's account
    (let
      (
        (account (unwrap! (map-get? energy-accounts { member: tx-sender }) ERR-NOT-AUTHORIZED))
        (harvested-energy (/ harvest-potential u10)) ;; Scale down for realism
      )
      (map-set energy-accounts
        { member: tx-sender }
        (merge account {
          energy-balance: (+ (get energy-balance account) harvested-energy),
          total-contributed: (+ (get total-contributed account) harvested-energy),
          reputation-score: (+ (get reputation-score account) u10)
        })
      )
    )

    (var-set next-field-id (+ field-id u1))
    (var-set total-grid-energy (+ (var-get total-grid-energy) (/ harvest-potential u10)))

    (ok field-id)
  )
)

;; ===============================================
;; MONITORING AND METRICS FUNCTIONS
;; ===============================================

;; Record grid performance metrics
(define-public (record-grid-metrics)
  (let
    (
      (current-block stacks-block-height)
      (total-flow (var-get total-grid-energy))
      (efficiency (var-get grid-efficiency))
      (node-count (var-get active-nodes))
      ;; Calculate community satisfaction based on energy distribution
      (satisfaction (min-uint u10000 (/ (* total-flow u10000) (+ node-count u1))))
    )

    (map-set grid-metrics
      { metric-block: current-block }
      {
        total-energy-flow: total-flow,
        efficiency-rating: efficiency,
        active-node-count: node-count,
        community-satisfaction: satisfaction,
        timestamp: current-block
      }
    )

    (ok current-block)
  )
)

;; ===============================================
;; UTILITY FUNCTIONS
;; ===============================================

;; Helper function to get minimum of two values
(define-private (min-uint (a uint) (b uint))
  (if (<= a b) a b)
)

;; Helper function to get maximum of two values
(define-private (max-uint (a uint) (b uint))
  (if (>= a b) a b)
)

;; ===============================================
;; READ-ONLY FUNCTIONS
;; ===============================================

;; Get node information
(define-read-only (get-node-info (node-id uint))
  (map-get? energy-nodes { node-id: node-id })
)

;; Get energy account information
(define-read-only (get-energy-account (member principal))
  (map-get? energy-accounts { member: member })
)

;; Get quantum field data
(define-read-only (get-quantum-field (field-id uint))
  (map-get? quantum-field-data { field-id: field-id })
)

;; Get grid metrics for a specific block
(define-read-only (get-grid-metrics (metric-block uint))
  (map-get? grid-metrics { metric-block: metric-block })
)

;; Get current grid status
(define-read-only (get-grid-status)
  {
    total-energy: (var-get total-grid-energy),
    active-nodes: (var-get active-nodes),
    energy-price: (var-get energy-price-per-unit),
    efficiency: (var-get grid-efficiency),
    current-block: stacks-block-height
  }
)

;; Calculate energy distribution cost
(define-read-only (calculate-distribution-cost (energy-amount uint))
  (/ (* energy-amount (var-get energy-price-per-unit)) u1000)
)

;; Get member's energy statistics
(define-read-only (get-member-stats (member principal))
  (match (map-get? energy-accounts { member: member })
    account-data
      {
        balance: (get energy-balance account-data),
        contributed: (get total-contributed account-data),
        consumed: (get total-consumed account-data),
        reputation: (get reputation-score account-data),
        efficiency: (if (> (get total-contributed account-data) u0)
                      (/ (* (get energy-balance account-data) u10000) (get total-contributed account-data))
                      u0),
        member-since: (get joined-at account-data)
      }
    {
      balance: u0,
      contributed: u0,
      consumed: u0,
      reputation: u0,
      efficiency: u0,
      member-since: u0
    }
  )
)
