;; LendHollowFlow Protocol - Stacks Implementation
;; A cross-chain lending protocol with dynamic liquidity management

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-insufficient-balance (err u101))
(define-constant err-invalid-amount (err u102))
(define-constant err-channel-not-found (err u103))
(define-constant err-channel-expired (err u104))
(define-constant err-unauthorized (err u105))
(define-constant err-token-mint-failed (err u106))

;; Data Variables
(define-data-var total-liquidity uint u0)
(define-data-var protocol-fee-rate uint u250) ;; 2.5% in basis points
(define-data-var channel-counter uint u0)

;; Data Maps
(define-map liquidity-pools
    { provider: principal }
    { 
        amount: uint,
        yield-earned: uint,
        last-update: uint
    }
)

(define-map hollow-channels
    { channel-id: uint }
    {
        creator: principal,
        amount: uint,
        target-chain: (string-ascii 20),
        created-at: uint,
        expires-at: uint,
        status: (string-ascii 10),
        yield-generated: uint
    }
)

(define-map flow-tokens
    { holder: principal }
    { balance: uint }
)

(define-map yield-routes
    { route-id: uint }
    {
        from-chain: (string-ascii 20),
        to-chain: (string-ascii 20),
        expected-yield: uint,
        success-rate: uint
    }
)

;; Read-only functions

(define-read-only (get-liquidity-pool (provider principal))
    (map-get? liquidity-pools { provider: provider })
)

(define-read-only (get-hollow-channel (channel-id uint))
    (map-get? hollow-channels { channel-id: channel-id })
)

(define-read-only (get-flow-token-balance (holder principal))
    (default-to 
        { balance: u0 }
        (map-get? flow-tokens { holder: holder })
    )
)

(define-read-only (get-total-liquidity)
    (ok (var-get total-liquidity))
)

(define-read-only (get-protocol-fee-rate)
    (ok (var-get protocol-fee-rate))
)

;; Private functions

(define-private (mint-flow-tokens (recipient principal) (amount uint))
    (let
        (
            (current-balance (get balance (get-flow-token-balance recipient)))
        )
        (asserts! (> amount u0) err-invalid-amount)
        (begin
            (map-set flow-tokens
                { holder: recipient }
                { balance: (+ current-balance amount) }
            )
            (ok true)
        )
    )
)

(define-private (burn-flow-tokens (holder principal) (amount uint))
    (let
        (
            (current-balance (get balance (get-flow-token-balance holder)))
        )
        (asserts! (>= current-balance amount) err-insufficient-balance)
        (begin
            (map-set flow-tokens
                { holder: holder }
                { balance: (- current-balance amount) }
            )
            (ok true)
        )
    )
)

(define-private (calculate-yield (amount uint) (blocks uint))
    ;; Simple yield calculation: 0.1% per 100 blocks
    (/ (* amount blocks) u100000)
)

(define-private (distribute-yield (recipient principal) (amount uint))
    (let
        (
            (current-pool (unwrap! (map-get? liquidity-pools { provider: recipient }) err-insufficient-balance))
        )
        (begin
            (map-set liquidity-pools
                { provider: recipient }
                {
                    amount: (get amount current-pool),
                    yield-earned: (+ (get yield-earned current-pool) amount),
                    last-update: block-height
                }
            )
            (ok true)
        )
    )
)

;; Public functions

(define-public (provide-liquidity (amount uint))
    (let
        (
            (current-pool (default-to 
                { amount: u0, yield-earned: u0, last-update: block-height }
                (map-get? liquidity-pools { provider: tx-sender })
            ))
        )
        (asserts! (> amount u0) err-invalid-amount)
        
        ;; Update liquidity pool
        (map-set liquidity-pools
            { provider: tx-sender }
            {
                amount: (+ (get amount current-pool) amount),
                yield-earned: (get yield-earned current-pool),
                last-update: block-height
            }
        )
        
        ;; Mint FLOW tokens (1:1 ratio)
        (try! (mint-flow-tokens tx-sender amount))
        
        ;; Update total liquidity
        (var-set total-liquidity (+ (var-get total-liquidity) amount))
        
        (ok true)
    )
)

(define-public (create-hollow-channel (amount uint) (target-chain (string-ascii 20)) (duration uint))
    (let
        (
            (channel-id (+ (var-get channel-counter) u1))
            (user-pool (unwrap! (map-get? liquidity-pools { provider: tx-sender }) err-insufficient-balance))
        )
        (asserts! (>= (get amount user-pool) amount) err-insufficient-balance)
        (asserts! (> amount u0) err-invalid-amount)
        
        ;; Create hollow channel
        (map-set hollow-channels
            { channel-id: channel-id }
            {
                creator: tx-sender,
                amount: amount,
                target-chain: target-chain,
                created-at: block-height,
                expires-at: (+ block-height duration),
                status: "active",
                yield-generated: u0
            }
        )
        
        ;; Increment channel counter
        (var-set channel-counter channel-id)
        
        (ok channel-id)
    )
)

(define-public (close-hollow-channel (channel-id uint))
    (let
        (
            (channel (unwrap! (map-get? hollow-channels { channel-id: channel-id }) err-channel-not-found))
            (yield-amount (calculate-yield (get amount channel) (- block-height (get created-at channel))))
        )
        (asserts! (is-eq tx-sender (get creator channel)) err-unauthorized)
        (asserts! (>= block-height (get expires-at channel)) err-channel-expired)
        
        ;; Update channel status
        (map-set hollow-channels
            { channel-id: channel-id }
            (merge channel { 
                status: "closed",
                yield-generated: yield-amount
            })
        )
        
        ;; Distribute yield to creator
        (try! (distribute-yield tx-sender yield-amount))
        
        (ok true)
    )
)

(define-public (withdraw-liquidity (amount uint))
    (let
        (
            (current-pool (unwrap! (map-get? liquidity-pools { provider: tx-sender }) err-insufficient-balance))
        )
        (asserts! (<= amount (get amount current-pool)) err-insufficient-balance)
        (asserts! (> amount u0) err-invalid-amount)
        
        ;; Update liquidity pool
        (map-set liquidity-pools
            { provider: tx-sender }
            {
                amount: (- (get amount current-pool) amount),
                yield-earned: (get yield-earned current-pool),
                last-update: block-height
            }
        )
        
        ;; Burn FLOW tokens
        (try! (burn-flow-tokens tx-sender amount))
        
        ;; Update total liquidity
        (var-set total-liquidity (- (var-get total-liquidity) amount))
        
        (ok true)
    )
)

(define-public (claim-yield)
    (let
        (
            (current-pool (unwrap! (map-get? liquidity-pools { provider: tx-sender }) err-insufficient-balance))
            (yield-amount (get yield-earned current-pool))
        )
        (asserts! (> yield-amount u0) err-invalid-amount)
        
        ;; Reset yield earned
        (map-set liquidity-pools
            { provider: tx-sender }
            (merge current-pool { yield-earned: u0 })
        )
        
        (ok yield-amount)
    )
)

;; Admin functions

(define-public (set-protocol-fee-rate (new-rate uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-rate u1000) err-invalid-amount) ;; Max 10%
        (var-set protocol-fee-rate new-rate)
        (ok true)
    )
)