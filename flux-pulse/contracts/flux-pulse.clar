;; FluxPulse - Dynamic Decentralized Storage Infrastructure

;; Error Constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-STORAGE-NODE (err u101))
(define-constant ERR-INSUFFICIENT-BALANCE (err u102))
(define-constant ERR-NODE-NOT-FOUND (err u103))
(define-constant ERR-INVALID-STORAGE-CLUSTER (err u104))
(define-constant ERR-GOVERNANCE-EXPIRED (err u105))
(define-constant ERR-ALREADY-VOTED (err u106))
(define-constant ERR-INSUFFICIENT-GOVERNANCE-TOKENS (err u107))
(define-constant ERR-MARKET-MANIPULATION (err u108))
(define-constant ERR-NODE-LOCKED (err u109))
(define-constant ERR-INVALID-PERFORMANCE-LEVEL (err u110))
(define-constant ERR-LEASE-ACTIVE (err u111))
(define-constant ERR-OPTIMIZATION-COOLDOWN (err u112))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u113))

;; Contract Owner
(define-constant CONTRACT-OWNER tx-sender)

;; Data Variables
(define-data-var next-node-id uint u1)
(define-data-var next-cluster-id uint u1)
(define-data-var next-proposal-id uint u1)
(define-data-var governance-quorum uint u1000)
(define-data-var optimization-cooldown uint u144) ;; blocks
(define-data-var market-fee-rate uint u250) ;; 2.5%
(define-data-var performance-multiplier uint u150) ;; 1.5x base rate
(define-data-var anti-whale-threshold uint u10000)

;; Dynamic Storage Node Structure
(define-map storage-nodes
  { node-id: uint }
  {
    owner: principal,
    node-type: (string-ascii 32),
    performance-points: uint,
    efficiency-level: uint,
    optimization-tier: uint,
    last-used: uint,
    cross-chain-benefits: (list 10 uint),
    is-leasable: bool,
    lease-price: uint,
    is-locked: bool,
    creation-block: uint
  }
)

;; Node Optimization Pathways
(define-map optimization-paths
  { node-type: (string-ascii 32), tier: uint }
  {
    required-performance: uint,
    new-capabilities: (list 5 (string-ascii 32)),
    efficiency-bonuses: (list 5 uint),
    unlock-requirements: (list 3 uint)
  }
)

;; Storage Cluster Registry
(define-map storage-clusters
  { cluster-id: uint }
  {
    name: (string-ascii 64),
    storage-type: (string-ascii 32),
    operator: principal,
    active-nodes: uint,
    total-capacity: uint,
    performance-multiplier: uint,
    is-active: bool,
    creation-block: uint
  }
)

;; Cross-Chain Bridge Mappings
(define-map cross-chain-benefits
  { from-cluster: uint, to-cluster: uint, node-type: (string-ascii 32) }
  {
    benefit-type: (string-ascii 32),
    benefit-value: uint,
    requirements: (list 3 uint),
    is-active: bool
  }
)

;; Governance Proposals
(define-map governance-proposals
  { proposal-id: uint }
  {
    proposer: principal,
    proposal-type: (string-ascii 32),
    description: (string-ascii 256),
    voting-power-required: uint,
    votes-for: uint,
    votes-against: uint,
    expiry-block: uint,
    is-executed: bool,
    parameters: (list 5 uint)
  }
)

;; Operator Governance Tokens
(define-map governance-tokens
  { operator: principal }
  {
    balance: uint,
    earned-through-operations: uint,
    voting-power: uint,
    last-earned: uint,
    total-votes-cast: uint
  }
)

;; Operator Performance Levels
(define-map operator-performance
  { operator: principal, performance-type: (string-ascii 32) }
  {
    level: uint,
    experience: uint,
    achievements: (list 10 uint),
    efficiency-rating: uint,
    last-updated: uint
  }
)

;; Node Leases
(define-map node-leases
  { node-id: uint }
  {
    lessee: principal,
    lease-start: uint,
    lease-duration: uint,
    lease-fee: uint,
    auto-renew: bool
  }
)

;; Storage Liquidity Pools
(define-map liquidity-pools
  { node-type: (string-ascii 32) }
  {
    total-liquidity: uint,
    price: uint,
    volume-24h: uint,
    last-trade: uint,
    whale-protection-active: bool
  }
)

;; Operator Voting Records
(define-map operator-votes
  { operator: principal, proposal-id: uint }
  {
    vote: bool,
    voting-power-used: uint,
    timestamp: uint
  }
)

;; Helper function to calculate performance level based on performance points
(define-private (calculate-performance-level (performance-points uint))
  (if (<= performance-points u100) u1
    (if (<= performance-points u500) u2
      (if (<= performance-points u1500) u3
        (if (<= performance-points u3500) u4
          (if (<= performance-points u7500) u5
            u6))))))

;; Helper function to get performance bonus
(define-private (get-performance-bonus (operator principal) (performance-type (string-ascii 32)))
  (let ((performance-data (map-get? operator-performance { operator: operator, performance-type: performance-type })))
    (match performance-data
      performance (get level performance)
      u0)))

;; Helper function to award governance tokens
(define-private (award-governance-tokens (operator principal) (amount uint))
  (let ((current-tokens (default-to 
    { balance: u0, earned-through-operations: u0, voting-power: u0, last-earned: u0, total-votes-cast: u0 }
    (map-get? governance-tokens { operator: operator }))))
    (map-set governance-tokens 
      { operator: operator }
      (merge current-tokens {
        balance: (+ (get balance current-tokens) amount),
        earned-through-operations: (+ (get earned-through-operations current-tokens) amount),
        voting-power: (+ (get voting-power current-tokens) amount),
        last-earned: block-height
      }))
    (ok true)))

;; Create Dynamic Storage Node
(define-public (create-storage-node (node-type (string-ascii 32)) (recipient principal))
  (let ((node-id (var-get next-node-id)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> (len node-type) u0) ERR-INVALID-STORAGE-NODE)
    
    (map-set storage-nodes 
      { node-id: node-id }
      {
        owner: recipient,
        node-type: node-type,
        performance-points: u0,
        efficiency-level: u1,
        optimization-tier: u1,
        last-used: block-height,
        cross-chain-benefits: (list),
        is-leasable: false,
        lease-price: u0,
        is-locked: false,
        creation-block: block-height
      }
    )
    
    (var-set next-node-id (+ node-id u1))
    (ok node-id)
  )
)

;; Optimize Node Through Operations
(define-public (optimize-node (node-id uint) (cluster-id uint) (performance-gained uint))
  (let (
    (node (unwrap! (map-get? storage-nodes { node-id: node-id }) ERR-NODE-NOT-FOUND))
    (cluster (unwrap! (map-get? storage-clusters { cluster-id: cluster-id }) ERR-INVALID-STORAGE-CLUSTER))
    (current-performance (get performance-points node))
    (new-performance (+ current-performance performance-gained))
    (performance-bonus (get-performance-bonus tx-sender (get node-type node)))
  )
    (asserts! (is-eq (get owner node) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (not (get is-locked node)) ERR-NODE-LOCKED)
    (asserts! (get is-active cluster) ERR-INVALID-STORAGE-CLUSTER)
    (asserts! (> (- block-height (get last-used node)) (var-get optimization-cooldown)) ERR-OPTIMIZATION-COOLDOWN)
    
    (map-set storage-nodes 
      { node-id: node-id }
      (merge node {
        performance-points: (+ new-performance performance-bonus),
        last-used: block-height,
        efficiency-level: (calculate-performance-level (+ new-performance performance-bonus))
      })
    )
    
    ;; Award governance tokens based on performance
    (unwrap-panic (award-governance-tokens tx-sender (* performance-gained (/ (var-get performance-multiplier) u100))))
    (ok true)
  )
)

;; Register New Storage Cluster
(define-public (register-storage-cluster (name (string-ascii 64)) (storage-type (string-ascii 32)) (cluster-performance-multiplier uint))
  (let ((cluster-id (var-get next-cluster-id)))
    (asserts! (> (len name) u0) ERR-INVALID-STORAGE-CLUSTER)
    (asserts! (> cluster-performance-multiplier u0) ERR-INVALID-STORAGE-CLUSTER)
    
    (map-set storage-clusters 
      { cluster-id: cluster-id }
      {
        name: name,
        storage-type: storage-type,
        operator: tx-sender,
        active-nodes: u0,
        total-capacity: u0,
        performance-multiplier: cluster-performance-multiplier,
        is-active: true,
        creation-block: block-height
      }
    )
    
    (var-set next-cluster-id (+ cluster-id u1))
    (ok cluster-id)
  )
)

;; Create Governance Proposal
(define-public (create-proposal (proposal-type (string-ascii 32)) (description (string-ascii 256)) (parameters (list 5 uint)))
  (let (
    (proposal-id (var-get next-proposal-id))
    (operator-tokens (default-to { balance: u0, earned-through-operations: u0, voting-power: u0, last-earned: u0, total-votes-cast: u0 } 
                                (map-get? governance-tokens { operator: tx-sender })))
  )
    (asserts! (>= (get voting-power operator-tokens) u100) ERR-INSUFFICIENT-GOVERNANCE-TOKENS)
    (asserts! (> (len description) u10) ERR-NOT-AUTHORIZED)
    
    (map-set governance-proposals 
      { proposal-id: proposal-id }
      {
        proposer: tx-sender,
        proposal-type: proposal-type,
        description: description,
        voting-power-required: (var-get governance-quorum),
        votes-for: u0,
        votes-against: u0,
        expiry-block: (+ block-height u1008), ;; ~1 week
        is-executed: false,
        parameters: parameters
      }
    )
    
    (var-set next-proposal-id (+ proposal-id u1))
    (ok proposal-id)
  )
)

;; Vote on Governance Proposal
(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
  (let (
    (proposal (unwrap! (map-get? governance-proposals { proposal-id: proposal-id }) ERR-PROPOSAL-NOT-FOUND))
    (operator-tokens (unwrap! (map-get? governance-tokens { operator: tx-sender }) ERR-INSUFFICIENT-GOVERNANCE-TOKENS))
    (existing-vote (map-get? operator-votes { operator: tx-sender, proposal-id: proposal-id }))
    (voting-power (get voting-power operator-tokens))
  )
    (asserts! (is-none existing-vote) ERR-ALREADY-VOTED)
    (asserts! (< block-height (get expiry-block proposal)) ERR-GOVERNANCE-EXPIRED)
    (asserts! (> voting-power u0) ERR-INSUFFICIENT-GOVERNANCE-TOKENS)
    
    (map-set operator-votes 
      { operator: tx-sender, proposal-id: proposal-id }
      {
        vote: vote-for,
        voting-power-used: voting-power,
        timestamp: block-height
      }
    )
    
    (if vote-for
      (map-set governance-proposals 
        { proposal-id: proposal-id }
        (merge proposal { votes-for: (+ (get votes-for proposal) voting-power) }))
      (map-set governance-proposals 
        { proposal-id: proposal-id }
        (merge proposal { votes-against: (+ (get votes-against proposal) voting-power) })))
    
    ;; Update operator's total votes cast
    (map-set governance-tokens 
      { operator: tx-sender }
      (merge operator-tokens { total-votes-cast: (+ (get total-votes-cast operator-tokens) u1) }))
    
    (ok true)
  )
)

;; Set node performance data
(define-public (set-node-performance (operator principal) (performance-type (string-ascii 32)) (level uint) (experience uint))
  (begin
    (asserts! (or (is-eq tx-sender CONTRACT-OWNER) (is-eq tx-sender operator)) ERR-NOT-AUTHORIZED)
    (asserts! (<= level u10) ERR-INVALID-PERFORMANCE-LEVEL)
    
    (map-set operator-performance
      { operator: operator, performance-type: performance-type }
      {
        level: level,
        experience: experience,
        achievements: (list),
        efficiency-rating: (* level u100),
        last-updated: block-height
      })
    
    (ok true)))

;; Update cluster statistics
(define-public (update-cluster-stats (cluster-id uint) (active-nodes uint) (total-capacity uint))
  (let ((cluster (unwrap! (map-get? storage-clusters { cluster-id: cluster-id }) ERR-INVALID-STORAGE-CLUSTER)))
    (asserts! (or (is-eq tx-sender CONTRACT-OWNER) (is-eq tx-sender (get operator cluster))) ERR-NOT-AUTHORIZED)
    
    (map-set storage-clusters
      { cluster-id: cluster-id }
      (merge cluster {
        active-nodes: active-nodes,
        total-capacity: total-capacity
      }))
    
    (ok true)))

;; Lease a storage node
(define-public (lease-node (node-id uint) (duration uint) (fee uint))
  (let ((node (unwrap! (map-get? storage-nodes { node-id: node-id }) ERR-NODE-NOT-FOUND)))
    (asserts! (get is-leasable node) ERR-LEASE-ACTIVE)
    (asserts! (not (get is-locked node)) ERR-NODE-LOCKED)
    (asserts! (> duration u0) ERR-INVALID-STORAGE-NODE)
    
    (map-set node-leases
      { node-id: node-id }
      {
        lessee: tx-sender,
        lease-start: block-height,
        lease-duration: duration,
        lease-fee: fee,
        auto-renew: false
      })
    
    (map-set storage-nodes
      { node-id: node-id }
      (merge node { is-locked: true }))
    
    (ok true)))

;; Release node lease
(define-public (release-lease (node-id uint))
  (let (
    (node (unwrap! (map-get? storage-nodes { node-id: node-id }) ERR-NODE-NOT-FOUND))
    (lease (unwrap! (map-get? node-leases { node-id: node-id }) ERR-LEASE-ACTIVE))
  )
    (asserts! (or (is-eq tx-sender (get lessee lease)) (is-eq tx-sender (get owner node))) ERR-NOT-AUTHORIZED)
    
    (map-delete node-leases { node-id: node-id })
    (map-set storage-nodes
      { node-id: node-id }
      (merge node { is-locked: false }))
    
    (ok true)))

;; Get storage node information
(define-read-only (get-storage-node (node-id uint))
  (map-get? storage-nodes { node-id: node-id })
)

;; Get storage cluster information
(define-read-only (get-storage-cluster (cluster-id uint))
  (map-get? storage-clusters { cluster-id: cluster-id })
)

;; Get governance proposal information
(define-read-only (get-proposal (proposal-id uint))
  (map-get? governance-proposals { proposal-id: proposal-id })
)

;; Get operator governance tokens
(define-read-only (get-governance-tokens (operator principal))
  (map-get? governance-tokens { operator: operator })
)

;; Get operator performance
(define-read-only (get-operator-performance (operator principal) (performance-type (string-ascii 32)))
  (map-get? operator-performance { operator: operator, performance-type: performance-type })
)

;; Get node lease information
(define-read-only (get-node-lease (node-id uint))
  (map-get? node-leases { node-id: node-id })
)

;; Get optimization path information
(define-read-only (get-optimization-path (node-type (string-ascii 32)) (tier uint))
  (map-get? optimization-paths { node-type: node-type, tier: tier })
)

;; Get liquidity pool information
(define-read-only (get-liquidity-pool (node-type (string-ascii 32)))
  (map-get? liquidity-pools { node-type: node-type })
)