;; ThunderCast - Decentralized Monitoring & Analytics Infrastructure
;; A blockchain-native service for real-time dApp performance monitoring

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-insufficient-stake (err u102))
(define-constant err-already-registered (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-score (err u105))
(define-constant err-insufficient-balance (err u106))

;; Minimum stake required for oracle nodes (1000 tokens)
(define-constant min-stake-amount u1000000000)

;; Data Variables
(define-data-var total-nodes uint u0)
(define-data-var total-reports uint u0)
(define-data-var reward-pool uint u0)

;; Data Maps
;; Oracle Node Registry
(define-map oracle-nodes
    principal
    {
        stake-amount: uint,
        accuracy-score: uint,
        total-reports: uint,
        is-active: bool,
        registered-at: uint
    }
)

;; Performance Reports
(define-map performance-reports
    uint
    {
        reporter: principal,
        dapp-id: (string-ascii 64),
        gas-usage: uint,
        success-rate: uint,
        response-time: uint,
        timestamp: uint,
        validated: bool
    }
)

;; dApp Subscriptions
(define-map dapp-subscriptions
    (string-ascii 64)
    {
        owner: principal,
        subscription-end: uint,
        is-active: bool,
        payment-amount: uint
    }
)

;; Node Rewards Tracking
(define-map node-rewards
    principal
    uint
)

;; Public Functions

;; Register as an Oracle Node
(define-public (register-oracle-node (stake-amount uint))
    (let
        (
            (caller tx-sender)
            (existing-node (map-get? oracle-nodes caller))
        )
        (asserts! (is-none existing-node) err-already-registered)
        (asserts! (>= stake-amount min-stake-amount) err-insufficient-stake)
        
        ;; Transfer stake to contract
        (try! (stx-transfer? stake-amount caller (as-contract tx-sender)))
        
        ;; Register node
        (map-set oracle-nodes caller
            {
                stake-amount: stake-amount,
                accuracy-score: u100,
                total-reports: u0,
                is-active: true,
                registered-at: block-height
            }
        )
        
        (var-set total-nodes (+ (var-get total-nodes) u1))
        (ok true)
    )
)

;; Submit Performance Report
(define-public (submit-report 
    (dapp-id (string-ascii 64))
    (gas-usage uint)
    (success-rate uint)
    (response-time uint))
    (let
        (
            (caller tx-sender)
            (node-data (unwrap! (map-get? oracle-nodes caller) err-not-found))
            (report-id (var-get total-reports))
        )
        (asserts! (get is-active node-data) err-unauthorized)
        (asserts! (<= success-rate u100) err-invalid-score)
        
        ;; Store report
        (map-set performance-reports report-id
            {
                reporter: caller,
                dapp-id: dapp-id,
                gas-usage: gas-usage,
                success-rate: success-rate,
                response-time: response-time,
                timestamp: block-height,
                validated: false
            }
        )
        
        ;; Update node stats
        (map-set oracle-nodes caller
            (merge node-data { total-reports: (+ (get total-reports node-data) u1) })
        )
        
        (var-set total-reports (+ report-id u1))
        (ok report-id)
    )
)

;; Subscribe dApp to Monitoring Service
(define-public (subscribe-dapp 
    (dapp-id (string-ascii 64))
    (duration uint)
    (payment uint))
    (let
        (
            (caller tx-sender)
            (subscription-end (+ block-height duration))
        )
        (asserts! (>= payment u100000000) err-insufficient-balance)
        
        ;; Transfer payment to reward pool
        (try! (stx-transfer? payment caller (as-contract tx-sender)))
        
        ;; Create subscription
        (map-set dapp-subscriptions dapp-id
            {
                owner: caller,
                subscription-end: subscription-end,
                is-active: true,
                payment-amount: payment
            }
        )
        
        ;; Add to reward pool
        (var-set reward-pool (+ (var-get reward-pool) payment))
        (ok true)
    )
)

;; Validate Report (simplified consensus mechanism)
(define-public (validate-report (report-id uint))
    (let
        (
            (caller tx-sender)
            (report (unwrap! (map-get? performance-reports report-id) err-not-found))
            (node-data (unwrap! (map-get? oracle-nodes caller) err-not-found))
        )
        (asserts! (get is-active node-data) err-unauthorized)
        (asserts! (not (get validated report)) err-unauthorized)
        
        ;; Mark report as validated
        (map-set performance-reports report-id
            (merge report { validated: true })
        )
        
        ;; Increase accuracy score for reporter
        (let
            (
                (reporter-data (unwrap! (map-get? oracle-nodes (get reporter report)) err-not-found))
                (current-score (get accuracy-score reporter-data))
                (new-score (if (>= current-score u100) u100 (+ current-score u1)))
            )
            (map-set oracle-nodes (get reporter report)
                (merge reporter-data { accuracy-score: new-score })
            )
        )
        
        (ok true)
    )
)

;; Claim Rewards
(define-public (claim-rewards)
    (let
        (
            (caller tx-sender)
            (node-data (unwrap! (map-get? oracle-nodes caller) err-not-found))
            (reward-amount (default-to u0 (map-get? node-rewards caller)))
        )
        (asserts! (> reward-amount u0) err-insufficient-balance)
        
        ;; Transfer rewards
        (try! (as-contract (stx-transfer? reward-amount tx-sender caller)))
        
        ;; Reset rewards
        (map-set node-rewards caller u0)
        (ok reward-amount)
    )
)

;; Distribute Rewards (Owner only)
(define-public (distribute-rewards (node principal) (amount uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-some (map-get? oracle-nodes node)) err-not-found)
        
        (let
            (
                (current-rewards (default-to u0 (map-get? node-rewards node)))
            )
            (map-set node-rewards node (+ current-rewards amount))
            (ok true)
        )
    )
)

;; Unstake and Deregister Node
(define-public (unstake-node)
    (let
        (
            (caller tx-sender)
            (node-data (unwrap! (map-get? oracle-nodes caller) err-not-found))
        )
        (asserts! (get is-active node-data) err-unauthorized)
        
        ;; Return stake
        (try! (as-contract (stx-transfer? (get stake-amount node-data) tx-sender caller)))
        
        ;; Deactivate node
        (map-set oracle-nodes caller
            (merge node-data { is-active: false })
        )
        
        (ok true)
    )
)

;; Read-only Functions

(define-read-only (get-node-info (node principal))
    (map-get? oracle-nodes node)
)

(define-read-only (get-report (report-id uint))
    (map-get? performance-reports report-id)
)

(define-read-only (get-subscription (dapp-id (string-ascii 64)))
    (map-get? dapp-subscriptions dapp-id)
)

(define-read-only (get-node-rewards (node principal))
    (default-to u0 (map-get? node-rewards node))
)

(define-read-only (get-total-nodes)
    (ok (var-get total-nodes))
)

(define-read-only (get-total-reports)
    (ok (var-get total-reports))
)

(define-read-only (get-reward-pool)
    (ok (var-get reward-pool))
)

(define-read-only (is-subscription-active (dapp-id (string-ascii 64)))
    (match (map-get? dapp-subscriptions dapp-id)
        subscription (and 
            (get is-active subscription)
            (> (get subscription-end subscription) block-height)
        )
        false
    )
)