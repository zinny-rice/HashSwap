;; title: HashSwap
;; version: 1.0.0
;; summary: AMM pool for trading tokenized Bitcoin hashrate against STX
;; description: An automated market maker that enables trading of Bitcoin hashpower derivatives (HASH tokens) against STX tokens using a constant product formula (x * y = k)

;; traits
;;

;; token definitions
;; Define the HASH token representing tokenized Bitcoin hashrate
(define-fungible-token hash-token)
(define-fungible-token lp-token)

;; constants
;;
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-insufficient-liquidity (err u101))
(define-constant err-insufficient-amount (err u102))
(define-constant err-slippage-exceeded (err u103))
(define-constant err-zero-amount (err u104))
(define-constant err-pool-exists (err u105))
(define-constant err-pool-not-initialized (err u106))
(define-constant err-invalid-token (err u107))
(define-constant err-transfer-failed (err u108))

;; Fee: 0.3% (30 basis points)
(define-constant fee-basis-points u30)
(define-constant basis-points-scale u10000)

;; Minimum liquidity locked permanently
(define-constant minimum-liquidity u1000)

;; data vars
;;
(define-data-var pool-initialized bool false)
(define-data-var stx-reserve uint u0)
(define-data-var hash-reserve uint u0)
(define-data-var total-lp-supply uint u0)

;; Total hashrate represented (in TH/s)
(define-data-var total-hashrate uint u0)

;; data maps
;;
;; Track liquidity provider shares
(define-map liquidity-providers principal uint)

;; Track hashrate allocations per address
(define-map hashrate-allocations principal uint)

;; public functions
;;

;; Initialize the liquidity pool with initial reserves
(define-public (initialize-pool (initial-stx uint) (initial-hash uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (not (var-get pool-initialized)) err-pool-exists)
        (asserts! (> initial-stx u0) err-zero-amount)
        (asserts! (> initial-hash u0) err-zero-amount)

        ;; Transfer STX from sender to contract
        (try! (stx-transfer? initial-stx tx-sender (as-contract tx-sender)))

        ;; Mint initial HASH tokens to sender then transfer to contract
        (try! (ft-mint? hash-token initial-hash tx-sender))
        (try! (ft-transfer? hash-token initial-hash tx-sender (as-contract tx-sender)))

        ;; Calculate initial LP tokens (geometric mean)
        (let ((initial-lp (sqrt (* initial-stx initial-hash))))
            ;; Lock minimum liquidity permanently
            (try! (ft-mint? lp-token minimum-liquidity (as-contract tx-sender)))

            ;; Mint LP tokens to provider minus minimum liquidity
            (let ((provider-lp (- initial-lp minimum-liquidity)))
                (try! (ft-mint? lp-token provider-lp tx-sender))

                ;; Update state
                (var-set stx-reserve initial-stx)
                (var-set hash-reserve initial-hash)
                (var-set total-lp-supply initial-lp)
                (var-set pool-initialized true)
                (map-set liquidity-providers tx-sender provider-lp)

                (ok {lp-tokens: provider-lp, stx-amount: initial-stx, hash-amount: initial-hash})
            )
        )
    )
)

;; Add liquidity to the pool
(define-public (add-liquidity (stx-amount uint) (hash-amount uint) (min-lp-tokens uint))
    (let (
        (current-stx (var-get stx-reserve))
        (current-hash (var-get hash-reserve))
        (current-lp-supply (var-get total-lp-supply))
        (sender tx-sender)
    )
        (asserts! (var-get pool-initialized) err-pool-not-initialized)
        (asserts! (> stx-amount u0) err-zero-amount)
        (asserts! (> hash-amount u0) err-zero-amount)

        ;; Calculate optimal amounts and LP tokens
        (let (
            (stx-ratio (/ (* stx-amount current-hash) current-stx))
            (hash-ratio (/ (* hash-amount current-stx) current-hash))
            (optimal-hash (if (<= stx-ratio hash-amount) stx-ratio hash-amount))
            (optimal-stx (if (<= hash-ratio stx-amount) hash-ratio stx-amount))
            (lp-tokens-from-stx (/ (* optimal-stx current-lp-supply) current-stx))
            (lp-tokens-from-hash (/ (* optimal-hash current-lp-supply) current-hash))
            (lp-tokens (if (< lp-tokens-from-stx lp-tokens-from-hash) lp-tokens-from-stx lp-tokens-from-hash))
        )
            (asserts! (>= lp-tokens min-lp-tokens) err-slippage-exceeded)

            ;; Transfer assets from sender to contract
            (try! (stx-transfer? optimal-stx sender (as-contract tx-sender)))
            (try! (ft-transfer? hash-token optimal-hash sender (as-contract tx-sender)))

            ;; Mint LP tokens to sender
            (try! (ft-mint? lp-token lp-tokens sender))

            ;; Update reserves and LP supply
            (var-set stx-reserve (+ current-stx optimal-stx))
            (var-set hash-reserve (+ current-hash optimal-hash))
            (var-set total-lp-supply (+ current-lp-supply lp-tokens))

            ;; Update provider balance
            (map-set liquidity-providers sender
                (+ (default-to u0 (map-get? liquidity-providers sender)) lp-tokens))

            (ok {lp-tokens: lp-tokens, stx-amount: optimal-stx, hash-amount: optimal-hash})
        )
    )
)

;; Remove liquidity from the pool
(define-public (remove-liquidity (lp-tokens uint) (min-stx uint) (min-hash uint))
    (let (
        (current-stx (var-get stx-reserve))
        (current-hash (var-get hash-reserve))
        (current-lp-supply (var-get total-lp-supply))
        (sender tx-sender)
        (sender-lp-balance (unwrap! (get-lp-balance sender) err-insufficient-liquidity))
    )
        (asserts! (var-get pool-initialized) err-pool-not-initialized)
        (asserts! (> lp-tokens u0) err-zero-amount)
        (asserts! (<= lp-tokens sender-lp-balance) err-insufficient-liquidity)

        ;; Calculate amounts to return
        (let (
            (stx-amount (/ (* lp-tokens current-stx) current-lp-supply))
            (hash-amount (/ (* lp-tokens current-hash) current-lp-supply))
        )
            (asserts! (>= stx-amount min-stx) err-slippage-exceeded)
            (asserts! (>= hash-amount min-hash) err-slippage-exceeded)

            ;; Burn LP tokens
            (try! (ft-burn? lp-token lp-tokens sender))

            ;; Transfer assets from contract to sender
            (try! (as-contract (stx-transfer? stx-amount tx-sender sender)))
            (try! (as-contract (ft-transfer? hash-token hash-amount tx-sender sender)))

            ;; Update reserves and LP supply
            (var-set stx-reserve (- current-stx stx-amount))
            (var-set hash-reserve (- current-hash hash-amount))
            (var-set total-lp-supply (- current-lp-supply lp-tokens))

            ;; Update provider balance
            (map-set liquidity-providers sender (- sender-lp-balance lp-tokens))

            (ok {stx-amount: stx-amount, hash-amount: hash-amount})
        )
    )
)

;; Swap STX for HASH tokens
(define-public (swap-stx-for-hash (stx-amount uint) (min-hash-out uint))
    (let (
        (current-stx (var-get stx-reserve))
        (current-hash (var-get hash-reserve))
        (sender tx-sender)
    )
        (asserts! (var-get pool-initialized) err-pool-not-initialized)
        (asserts! (> stx-amount u0) err-zero-amount)

        ;; Calculate output amount with fee
        (let (
            (stx-after-fee (- stx-amount (/ (* stx-amount fee-basis-points) basis-points-scale)))
            (hash-out (/ (* stx-after-fee current-hash) (+ current-stx stx-after-fee)))
        )
            (asserts! (>= hash-out min-hash-out) err-slippage-exceeded)
            (asserts! (< hash-out current-hash) err-insufficient-liquidity)

            ;; Transfer STX from sender to contract
            (try! (stx-transfer? stx-amount sender (as-contract tx-sender)))

            ;; Transfer HASH from contract to sender
            (try! (as-contract (ft-transfer? hash-token hash-out tx-sender sender)))

            ;; Update reserves
            (var-set stx-reserve (+ current-stx stx-amount))
            (var-set hash-reserve (- current-hash hash-out))

            (ok {hash-out: hash-out, stx-in: stx-amount})
        )
    )
)

;; Swap HASH tokens for STX
(define-public (swap-hash-for-stx (hash-amount uint) (min-stx-out uint))
    (let (
        (current-stx (var-get stx-reserve))
        (current-hash (var-get hash-reserve))
        (sender tx-sender)
    )
        (asserts! (var-get pool-initialized) err-pool-not-initialized)
        (asserts! (> hash-amount u0) err-zero-amount)

        ;; Calculate output amount with fee
        (let (
            (hash-after-fee (- hash-amount (/ (* hash-amount fee-basis-points) basis-points-scale)))
            (stx-out (/ (* hash-after-fee current-stx) (+ current-hash hash-after-fee)))
        )
            (asserts! (>= stx-out min-stx-out) err-slippage-exceeded)
            (asserts! (< stx-out current-stx) err-insufficient-liquidity)

            ;; Transfer HASH from sender to contract
            (try! (ft-transfer? hash-token hash-amount sender (as-contract tx-sender)))

            ;; Transfer STX from contract to sender
            (try! (as-contract (stx-transfer? stx-out tx-sender sender)))

            ;; Update reserves
            (var-set stx-reserve (- current-stx stx-out))
            (var-set hash-reserve (+ current-hash hash-amount))

            (ok {stx-out: stx-out, hash-in: hash-amount})
        )
    )
)

;; Mint new HASH tokens (representing new hashrate added to the pool)
;; Only contract owner can mint (e.g., when verified hashrate is added)
(define-public (mint-hash-tokens (amount uint) (recipient principal) (hashrate-ths uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> amount u0) err-zero-amount)

        ;; Mint HASH tokens
        (try! (ft-mint? hash-token amount recipient))

        ;; Track hashrate allocation
        (map-set hashrate-allocations recipient
            (+ (default-to u0 (map-get? hashrate-allocations recipient)) hashrate-ths))
        (var-set total-hashrate (+ (var-get total-hashrate) hashrate-ths))

        (ok {minted: amount, recipient: recipient, hashrate: hashrate-ths})
    )
)

;; Burn HASH tokens (e.g., when hashrate is removed or expires)
(define-public (burn-hash-tokens (amount uint))
    (let (
        (sender tx-sender)
        (sender-hashrate (default-to u0 (map-get? hashrate-allocations sender)))
        (sender-balance (ft-get-balance hash-token sender))
    )
        (asserts! (> amount u0) err-zero-amount)
        (asserts! (> sender-balance u0) err-insufficient-amount)

        ;; Calculate proportional hashrate reduction before burning
        (let ((hashrate-reduction (/ (* sender-hashrate amount) sender-balance)))
            ;; Burn tokens
            (try! (ft-burn? hash-token amount sender))

            ;; Update hashrate tracking
            (map-set hashrate-allocations sender (- sender-hashrate hashrate-reduction))
            (var-set total-hashrate (- (var-get total-hashrate) hashrate-reduction))

            (ok {burned: amount, hashrate-reduced: hashrate-reduction})
        )
    )
)

;; read only functions
;;

;; Get current pool reserves
(define-read-only (get-pool-reserves)
    (ok {
        stx-reserve: (var-get stx-reserve),
        hash-reserve: (var-get hash-reserve),
        lp-supply: (var-get total-lp-supply)
    })
)

;; Get LP token balance for an address
(define-read-only (get-lp-balance (address principal))
    (ok (ft-get-balance lp-token address))
)

;; Get HASH token balance for an address
(define-read-only (get-hash-balance (address principal))
    (ok (ft-get-balance hash-token address))
)

;; Calculate output amount for STX to HASH swap
(define-read-only (get-stx-to-hash-price (stx-amount uint))
    (let (
        (current-stx (var-get stx-reserve))
        (current-hash (var-get hash-reserve))
        (stx-after-fee (- stx-amount (/ (* stx-amount fee-basis-points) basis-points-scale)))
    )
        (ok (/ (* stx-after-fee current-hash) (+ current-stx stx-after-fee)))
    )
)

;; Calculate output amount for HASH to STX swap
(define-read-only (get-hash-to-stx-price (hash-amount uint))
    (let (
        (current-stx (var-get stx-reserve))
        (current-hash (var-get hash-reserve))
        (hash-after-fee (- hash-amount (/ (* hash-amount fee-basis-points) basis-points-scale)))
    )
        (ok (/ (* hash-after-fee current-stx) (+ current-hash hash-after-fee)))
    )
)

;; Get hashrate allocation for an address
(define-read-only (get-hashrate-allocation (address principal))
    (ok (default-to u0 (map-get? hashrate-allocations address)))
)

;; Get total hashrate in the system
(define-read-only (get-total-hashrate)
    (ok (var-get total-hashrate))
)

;; Check if pool is initialized
(define-read-only (is-pool-initialized)
    (ok (var-get pool-initialized))
)

;; Get spot price (STX per HASH)
(define-read-only (get-spot-price)
    (let (
        (current-stx (var-get stx-reserve))
        (current-hash (var-get hash-reserve))
    )
        (if (> current-hash u0)
            (ok (/ current-stx current-hash))
            err-pool-not-initialized
        )
    )
)

;; private functions
;;

;; Integer square root using Babylonian method (Newton's method)
;; Returns the largest integer less than or equal to the square root of n
;; This is a simplified iterative implementation to avoid interdependency issues
(define-private (sqrt (n uint))
    (if (<= n u1)
        n
        ;; Start with x = n/2 and iterate a fixed number of times
        ;; This avoids recursive calls and interdependencies
        (let ((x0 (/ n u2)))
            (let ((x1 (/ (+ x0 (/ n x0)) u2)))
                (let ((x2 (/ (+ x1 (/ n x1)) u2)))
                    (let ((x3 (/ (+ x2 (/ n x2)) u2)))
                        (let ((x4 (/ (+ x3 (/ n x3)) u2)))
                            (let ((x5 (/ (+ x4 (/ n x4)) u2)))
                                x5
                            )
                        )
                    )
                )
            )
        )
    )
)
