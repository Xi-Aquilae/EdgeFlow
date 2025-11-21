;; title: EdgeFlow
;; version: 1.0.0
;; summary: Network infrastructure protocol providing synthetic exposure to 5G proliferation, edge computing deployment, and distributed compute advancement
;; description: EdgeFlow enables users to stake tokens, track infrastructure metrics, and earn rewards based on network deployment milestones

;; traits
;;

;; token definitions
;; EdgeFlow fungible token for protocol participation
(define-fungible-token edgeflow-token)

;; constants
;;
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-insufficient-balance (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-node-not-found (err u104))
(define-constant err-node-already-exists (err u105))
(define-constant err-invalid-node-type (err u106))
(define-constant err-staking-period-active (err u107))
(define-constant err-no-rewards-available (err u108))

;; Node types representing different infrastructure categories
(define-constant node-type-5g u1)
(define-constant node-type-edge u2)
(define-constant node-type-distributed u3)

;; Reward rates per block (basis points, where 10000 = 100%)
(define-constant reward-rate-5g u50) ;; 0.5% per 1000 blocks
(define-constant reward-rate-edge u75) ;; 0.75% per 1000 blocks
(define-constant reward-rate-distributed u100) ;; 1% per 1000 blocks

;; data vars
;;
(define-data-var total-nodes-deployed uint u0)
(define-data-var total-staked uint u0)
(define-data-var protocol-active bool true)
(define-data-var min-stake-amount uint u1000)

;; data maps
;;
;; Track infrastructure nodes by ID
(define-map infrastructure-nodes
  { node-id: uint }
  {
    owner: principal,
    node-type: uint,
    capacity: uint,
    deployed-at: uint,
    active: bool
  }
)

;; Track user stakes
(define-map user-stakes
  { staker: principal }
  {
    amount: uint,
    staked-at: uint,
    last-claim: uint,
    total-rewards: uint
  }
)

;; Track node metrics for each type
(define-map node-metrics
  { node-type: uint }
  {
    total-deployed: uint,
    total-capacity: uint,
    reward-multiplier: uint
  }
)

;; Track user's nodes
(define-map user-nodes
  { owner: principal, node-id: uint }
  { exists: bool }
)

;; public functions
;;

;; Initialize token supply for the contract owner
(define-public (initialize-supply (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (try! (ft-mint? edgeflow-token amount tx-sender))
    (ok true)
  )
)

;; Deploy a new infrastructure node
(define-public (deploy-node (node-id uint) (node-type uint) (capacity uint))
  (let
    (
      (current-nodes (var-get total-nodes-deployed))
    )
    ;; Validate inputs
    (asserts! (var-get protocol-active) err-not-authorized)
    (asserts! (is-none (map-get? infrastructure-nodes { node-id: node-id })) err-node-already-exists)
    (asserts! (or (is-eq node-type node-type-5g)
                  (is-eq node-type node-type-edge)
                  (is-eq node-type node-type-distributed)) err-invalid-node-type)
    (asserts! (> capacity u0) err-invalid-amount)

    ;; Register the node
    (map-set infrastructure-nodes
      { node-id: node-id }
      {
        owner: tx-sender,
        node-type: node-type,
        capacity: capacity,
        deployed-at: stacks-block-height,
        active: true
      }
    )

    ;; Track user's node
    (map-set user-nodes
      { owner: tx-sender, node-id: node-id }
      { exists: true }
    )

    ;; Update metrics
    (update-node-metrics node-type capacity)

    ;; Update total nodes
    (var-set total-nodes-deployed (+ current-nodes u1))

    (ok node-id)
  )
)

;; Stake tokens to earn rewards
(define-public (stake-tokens (amount uint))
  (let
    (
      (current-stake (get-user-stake tx-sender))
      (new-amount (+ (get amount current-stake) amount))
    )
    ;; Validate
    (asserts! (var-get protocol-active) err-not-authorized)
    (asserts! (>= amount (var-get min-stake-amount)) err-invalid-amount)

    ;; Transfer tokens to contract
    (try! (ft-transfer? edgeflow-token amount tx-sender (as-contract tx-sender)))

    ;; Update stake record
    (map-set user-stakes
      { staker: tx-sender }
      {
        amount: new-amount,
        staked-at: (if (is-eq (get amount current-stake) u0) stacks-block-height (get staked-at current-stake)),
        last-claim: stacks-block-height,
        total-rewards: (get total-rewards current-stake)
      }
    )

    ;; Update total staked
    (var-set total-staked (+ (var-get total-staked) amount))

    (ok new-amount)
  )
)

;; Claim staking rewards
(define-public (claim-rewards)
  (let
    (
      (stake-info (get-user-stake tx-sender))
      (rewards (calculate-rewards tx-sender))
    )
    ;; Validate
    (asserts! (> (get amount stake-info) u0) err-insufficient-balance)
    (asserts! (> rewards u0) err-no-rewards-available)

    ;; Mint rewards to user
    (try! (as-contract (ft-mint? edgeflow-token rewards tx-sender)))

    ;; Update stake record
    (map-set user-stakes
      { staker: tx-sender }
      {
        amount: (get amount stake-info),
        staked-at: (get staked-at stake-info),
        last-claim: stacks-block-height,
        total-rewards: (+ (get total-rewards stake-info) rewards)
      }
    )

    (ok rewards)
  )
)

;; Unstake tokens
(define-public (unstake-tokens (amount uint))
  (let
    (
      (stake-info (get-user-stake tx-sender))
      (staked-amount (get amount stake-info))
    )
    ;; Validate
    (asserts! (>= staked-amount amount) err-insufficient-balance)
    (asserts! (> amount u0) err-invalid-amount)

    ;; First claim any pending rewards
    (try! (claim-rewards))

    ;; Transfer tokens back to user
    (try! (as-contract (ft-transfer? edgeflow-token amount tx-sender tx-sender)))

    ;; Update stake record
    (map-set user-stakes
      { staker: tx-sender }
      {
        amount: (- staked-amount amount),
        staked-at: (get staked-at stake-info),
        last-claim: stacks-block-height,
        total-rewards: (get total-rewards stake-info)
      }
    )

    ;; Update total staked
    (var-set total-staked (- (var-get total-staked) amount))

    (ok amount)
  )
)

;; Deactivate a node
(define-public (deactivate-node (node-id uint))
  (let
    (
      (node (unwrap! (map-get? infrastructure-nodes { node-id: node-id }) err-node-not-found))
    )
    ;; Validate ownership
    (asserts! (is-eq (get owner node) tx-sender) err-not-authorized)
    (asserts! (get active node) err-not-authorized)

    ;; Update node status
    (map-set infrastructure-nodes
      { node-id: node-id }
      (merge node { active: false })
    )

    (ok true)
  )
)

;; Admin: Toggle protocol active status
(define-public (toggle-protocol-status)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set protocol-active (not (var-get protocol-active)))
    (ok (var-get protocol-active))
  )
)

;; Admin: Update minimum stake amount
(define-public (update-min-stake (new-min uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> new-min u0) err-invalid-amount)
    (var-set min-stake-amount new-min)
    (ok new-min)
  )
)

;; read only functions
;;

;; Get node information
(define-read-only (get-node-info (node-id uint))
  (map-get? infrastructure-nodes { node-id: node-id })
)

;; Get user stake information
(define-read-only (get-user-stake (staker principal))
  (default-to
    {
      amount: u0,
      staked-at: u0,
      last-claim: u0,
      total-rewards: u0
    }
    (map-get? user-stakes { staker: staker })
  )
)

;; Get node metrics by type
(define-read-only (get-node-metrics-by-type (node-type uint))
  (default-to
    {
      total-deployed: u0,
      total-capacity: u0,
      reward-multiplier: u100
    }
    (map-get? node-metrics { node-type: node-type })
  )
)

;; Calculate pending rewards for a staker
(define-read-only (calculate-rewards (staker principal))
  (let
    (
      (stake-info (get-user-stake staker))
      (staked-amount (get amount stake-info))
      (last-claim-height (get last-claim stake-info))
      (blocks-elapsed (- stacks-block-height last-claim-height))
    )
    (if (is-eq staked-amount u0)
      u0
      ;; Calculate rewards based on staked amount and blocks elapsed
      ;; Formula: (staked-amount * blocks-elapsed * reward-rate) / (1000 * 10000)
      (/ (* (* staked-amount blocks-elapsed) reward-rate-edge) u10000000)
    )
  )
)

;; Get protocol statistics
(define-read-only (get-protocol-stats)
  {
    total-nodes: (var-get total-nodes-deployed),
    total-staked: (var-get total-staked),
    protocol-active: (var-get protocol-active),
    min-stake: (var-get min-stake-amount)
  }
)

;; Get token balance
(define-read-only (get-balance (account principal))
  (ok (ft-get-balance edgeflow-token account))
)

;; Get token supply
(define-read-only (get-total-supply)
  (ok (ft-get-supply edgeflow-token))
)

;; Check if user owns a specific node
(define-read-only (user-owns-node (owner principal) (node-id uint))
  (default-to false (get exists (map-get? user-nodes { owner: owner, node-id: node-id })))
)

;; private functions
;;

;; Update node metrics when a new node is deployed
(define-private (update-node-metrics (node-type uint) (capacity uint))
  (let
    (
      (current-metrics (get-node-metrics-by-type node-type))
    )
    (map-set node-metrics
      { node-type: node-type }
      {
        total-deployed: (+ (get total-deployed current-metrics) u1),
        total-capacity: (+ (get total-capacity current-metrics) capacity),
        reward-multiplier: (get reward-multiplier current-metrics)
      }
    )
  )
)
