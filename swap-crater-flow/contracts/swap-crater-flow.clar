;; SwapCraterFlow - Volcanic Yield Mining Protocol
;; A DeFi derivatives protocol with three volcanic phases

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-insufficient-balance (err u101))
(define-constant err-invalid-phase (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-already-staked (err u104))
(define-constant err-not-staked (err u105))

;; Volcanic Phases
(define-constant phase-dormant u1)
(define-constant phase-rumbling u2)
(define-constant phase-eruption u3)

;; APY rates (basis points: 1% = 100)
(define-constant dormant-apy-min u800)   ;; 8%
(define-constant dormant-apy-max u1200)  ;; 12%
(define-constant rumbling-apy-min u2500) ;; 25%
(define-constant rumbling-apy-max u4000) ;; 40%
(define-constant eruption-apy-max u20000) ;; 200%

;; Data Variables
(define-data-var current-phase uint phase-dormant)
(define-data-var phase-start-block uint block-height)
(define-data-var total-staked uint u0)
(define-data-var magma-reserve uint u0)
(define-data-var volatility-index uint u0) ;; VIX-inspired metric (0-100)

;; Data Maps
(define-map user-stakes
  principal
  {
    amount: uint,
    entry-block: uint,
    entry-phase: uint,
    rewards-claimed: uint
  }
)

(define-map crater-tokens principal uint)
(define-map flow-tokens principal uint)

;; Read-only functions

(define-read-only (get-current-phase)
  (var-get current-phase)
)

(define-read-only (get-volatility-index)
  (var-get volatility-index)
)

(define-read-only (get-user-stake (user principal))
  (map-get? user-stakes user)
)

(define-read-only (get-crater-balance (user principal))
  (default-to u0 (map-get? crater-tokens user))
)

(define-read-only (get-flow-balance (user principal))
  (default-to u0 (map-get? flow-tokens user))
)

(define-read-only (get-total-staked)
  (var-get total-staked)
)

(define-read-only (get-magma-reserve)
  (var-get magma-reserve)
)

(define-read-only (calculate-apy)
  (let ((phase (var-get current-phase))
        (vix (var-get volatility-index)))
    (if (is-eq phase phase-dormant)
      dormant-apy-min
      (if (is-eq phase phase-rumbling)
        (+ rumbling-apy-min (/ (* (- rumbling-apy-max rumbling-apy-min) vix) u100))
        (/ (* eruption-apy-max vix) u100)
      )
    )
  )
)

(define-read-only (calculate-rewards (user principal))
  (match (map-get? user-stakes user)
    stake-info (let (
      (blocks-staked (- block-height (get entry-block stake-info)))
      (apy (calculate-apy))
      (amount (get amount stake-info))
    )
      ;; Simple reward calculation: (amount * apy * blocks) / (blocks-per-year * 10000)
      ;; Assuming ~52560 blocks per year on Stacks
      (/ (* (* amount apy) blocks-staked) u525600000)
    )
    u0
  )
)

;; Public functions

(define-public (stake (amount uint))
  (let (
    (sender tx-sender)
    (existing-stake (map-get? user-stakes sender))
  )
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (is-none existing-stake) err-already-staked)
    
    ;; Record stake
    (map-set user-stakes sender {
      amount: amount,
      entry-block: block-height,
      entry-phase: (var-get current-phase),
      rewards-claimed: u0
    })
    
    ;; Update total staked
    (var-set total-staked (+ (var-get total-staked) amount))
    
    ;; Mint Crater tokens (1:1 ratio)
    (map-set crater-tokens sender (+ (get-crater-balance sender) amount))
    
    (ok true)
  )
)

(define-public (unstake)
  (let (
    (sender tx-sender)
    (stake-data (unwrap! (map-get? user-stakes sender) err-not-staked))
    (amount (get amount stake-data))
    (rewards (calculate-rewards sender))
    (total-payout (+ amount rewards))
    (current-phase-val (var-get current-phase))
  )
    ;; Check if penalty-free exit (only in rumbling or dormant phases)
    (asserts! (or (is-eq current-phase-val phase-dormant) 
                  (is-eq current-phase-val phase-rumbling)) 
              err-invalid-phase)
    
    ;; Remove stake
    (map-delete user-stakes sender)
    
    ;; Update total staked
    (var-set total-staked (- (var-get total-staked) amount))
    
    ;; Burn Crater tokens
    (map-set crater-tokens sender 
      (if (>= (get-crater-balance sender) amount)
        (- (get-crater-balance sender) amount)
        u0
      )
    )
    
    ;; Mint Flow tokens as rewards
    (map-set flow-tokens sender (+ (get-flow-balance sender) rewards))
    
    (ok total-payout)
  )
)

(define-public (claim-rewards)
  (let (
    (sender tx-sender)
    (rewards (calculate-rewards sender))
    (stake-data (unwrap! (map-get? user-stakes sender) err-not-staked))
  )
    (asserts! (> rewards u0) err-invalid-amount)
    
    ;; Update claimed rewards
    (map-set user-stakes sender 
      (merge stake-data { rewards-claimed: (+ (get rewards-claimed stake-data) rewards) })
    )
    
    ;; Mint Flow tokens
    (map-set flow-tokens sender (+ (get-flow-balance sender) rewards))
    
    (ok rewards)
  )
)

;; Admin functions

(define-public (set-phase (new-phase uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (and (>= new-phase phase-dormant) (<= new-phase phase-eruption)) err-invalid-phase)
    
    (var-set current-phase new-phase)
    (var-set phase-start-block block-height)
    
    (ok true)
  )
)

(define-public (update-volatility-index (new-vix uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-vix u100) err-invalid-amount)
    
    (var-set volatility-index new-vix)
    
    ;; Automatic phase transition based on volatility
    (if (< new-vix u30)
      (var-set current-phase phase-dormant)
      (if (< new-vix u60)
        (var-set current-phase phase-rumbling)
        (var-set current-phase phase-eruption)
      )
    )
    
    (ok true)
  )
)

(define-public (fund-magma-reserve (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set magma-reserve (+ (var-get magma-reserve) amount))
    (ok true)
  )
)

;; Initialize
(begin
  (var-set current-phase phase-dormant)
  (var-set volatility-index u20)
)