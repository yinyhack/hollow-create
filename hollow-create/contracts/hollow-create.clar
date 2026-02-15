;; HollowCreate Protocol - Simplified Implementation
;; A three-token stablecoin system with governance and yield mechanisms

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-insufficient-balance (err u101))
(define-constant err-insufficient-collateral (err u102))
(define-constant err-not-authorized (err u103))
(define-constant err-paused (err u104))
(define-constant err-invalid-amount (err u105))

;; Minimum collateralization ratio (150% = 150)
(define-constant min-collateral-ratio u150)

;; Data Variables
(define-data-var protocol-paused bool false)
(define-data-var total-stable-supply uint u0)
(define-data-var total-collateral-locked uint u0)
(define-data-var current-collateral-ratio uint u150)

;; Data Maps
;; HOLLOW - Governance Token
(define-map hollow-balances principal uint)
(define-map hollow-allowances {owner: principal, spender: principal} uint)

;; STABLE - Stablecoin
(define-map stable-balances principal uint)
(define-map stable-allowances {owner: principal, spender: principal} uint)

;; YIELD - Reward Token
(define-map yield-balances principal uint)

;; User collateral positions
(define-map collateral-positions principal uint)
(define-map debt-positions principal uint)

;; Governance
(define-map governance-votes principal uint)

;; Read-only functions

(define-read-only (get-hollow-balance (account principal))
  (default-to u0 (map-get? hollow-balances account))
)

(define-read-only (get-stable-balance (account principal))
  (default-to u0 (map-get? stable-balances account))
)

(define-read-only (get-yield-balance (account principal))
  (default-to u0 (map-get? yield-balances account))
)

(define-read-only (get-collateral-position (account principal))
  (default-to u0 (map-get? collateral-positions account))
)

(define-read-only (get-debt-position (account principal))
  (default-to u0 (map-get? debt-positions account))
)

(define-read-only (get-protocol-status)
  {
    paused: (var-get protocol-paused),
    total-stable: (var-get total-stable-supply),
    total-collateral: (var-get total-collateral-locked),
    collateral-ratio: (var-get current-collateral-ratio)
  }
)

(define-read-only (calculate-max-mintable (collateral-amount uint))
  ;; Max mintable = (collateral * 100) / collateral-ratio
  (/ (* collateral-amount u100) (var-get current-collateral-ratio))
)

(define-read-only (is-position-healthy (account principal))
  (let (
    (collateral (get-collateral-position account))
    (debt (get-debt-position account))
  )
    (if (is-eq debt u0)
      true
      (>= (/ (* collateral u100) debt) (var-get current-collateral-ratio))
    )
  )
)

;; Private functions

(define-private (transfer-hollow (sender principal) (recipient principal) (amount uint))
  (let (
    (sender-balance (get-hollow-balance sender))
  )
    (asserts! (>= sender-balance amount) err-insufficient-balance)
    (map-set hollow-balances sender (- sender-balance amount))
    (map-set hollow-balances recipient (+ (get-hollow-balance recipient) amount))
    (ok true)
  )
)

(define-private (mint-stable (recipient principal) (amount uint))
  (begin
    (map-set stable-balances recipient (+ (get-stable-balance recipient) amount))
    (var-set total-stable-supply (+ (var-get total-stable-supply) amount))
    (ok true)
  )
)

(define-private (burn-stable (account principal) (amount uint))
  (let (
    (balance (get-stable-balance account))
  )
    (asserts! (>= balance amount) err-insufficient-balance)
    (map-set stable-balances account (- balance amount))
    (var-set total-stable-supply (- (var-get total-stable-supply) amount))
    (ok true)
  )
)

(define-private (mint-yield (recipient principal) (amount uint))
  (begin
    (map-set yield-balances recipient (+ (get-yield-balance recipient) amount))
    (ok true)
  )
)

;; Public functions

;; Deposit collateral and mint STABLE tokens
(define-public (deposit-and-mint (collateral-amount uint) (stable-amount uint))
  (let (
    (max-mintable (calculate-max-mintable collateral-amount))
  )
    (asserts! (not (var-get protocol-paused)) err-paused)
    (asserts! (> collateral-amount u0) err-invalid-amount)
    (asserts! (<= stable-amount max-mintable) err-insufficient-collateral)
    
    ;; Update collateral position
    (map-set collateral-positions tx-sender 
      (+ (get-collateral-position tx-sender) collateral-amount))
    
    ;; Update debt position
    (map-set debt-positions tx-sender 
      (+ (get-debt-position tx-sender) stable-amount))
    
    ;; Update total collateral
    (var-set total-collateral-locked 
      (+ (var-get total-collateral-locked) collateral-amount))
    
    ;; Mint STABLE tokens
    (unwrap! (mint-stable tx-sender stable-amount) err-insufficient-balance)
    
    ;; Mint YIELD rewards (1% of minted STABLE as rewards)
    (unwrap! (mint-yield tx-sender (/ stable-amount u100)) err-insufficient-balance)
    
    (ok {collateral: collateral-amount, minted: stable-amount})
  )
)

;; Burn STABLE and withdraw collateral
(define-public (burn-and-withdraw (stable-amount uint) (collateral-amount uint))
  (let (
    (current-debt (get-debt-position tx-sender))
    (current-collateral (get-collateral-position tx-sender))
    (remaining-debt (- current-debt stable-amount))
    (remaining-collateral (- current-collateral collateral-amount))
  )
    (asserts! (not (var-get protocol-paused)) err-paused)
    (asserts! (<= stable-amount current-debt) err-insufficient-balance)
    (asserts! (<= collateral-amount current-collateral) err-insufficient-balance)
    
    ;; Check if remaining position would be healthy
    (asserts! 
      (or 
        (is-eq remaining-debt u0)
        (>= (/ (* remaining-collateral u100) remaining-debt) (var-get current-collateral-ratio))
      )
      err-insufficient-collateral
    )
    
    ;; Burn STABLE
    (unwrap! (burn-stable tx-sender stable-amount) err-insufficient-balance)
    
    ;; Update positions
    (map-set debt-positions tx-sender remaining-debt)
    (map-set collateral-positions tx-sender remaining-collateral)
    
    ;; Update total collateral
    (var-set total-collateral-locked 
      (- (var-get total-collateral-locked) collateral-amount))
    
    (ok {burned: stable-amount, withdrawn: collateral-amount})
  )
)

;; Transfer STABLE tokens
(define-public (transfer-stable (recipient principal) (amount uint))
  (let (
    (sender-balance (get-stable-balance tx-sender))
  )
    (asserts! (not (var-get protocol-paused)) err-paused)
    (asserts! (>= sender-balance amount) err-insufficient-balance)
    
    (map-set stable-balances tx-sender (- sender-balance amount))
    (map-set stable-balances recipient (+ (get-stable-balance recipient) amount))
    (ok true)
  )
)

;; Transfer YIELD tokens
(define-public (transfer-yield (recipient principal) (amount uint))
  (let (
    (sender-balance (get-yield-balance tx-sender))
  )
    (asserts! (>= sender-balance amount) err-insufficient-balance)
    
    (map-set yield-balances tx-sender (- sender-balance amount))
    (map-set yield-balances recipient (+ (get-yield-balance recipient) amount))
    (ok true)
  )
)

;; Governance: Update collateral ratio (owner only)
(define-public (update-collateral-ratio (new-ratio uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (>= new-ratio min-collateral-ratio) err-invalid-amount)
    (var-set current-collateral-ratio new-ratio)
    (ok new-ratio)
  )
)

;; Emergency pause (owner only)
(define-public (toggle-pause)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set protocol-paused (not (var-get protocol-paused)))
    (ok (var-get protocol-paused))
  )
)

;; Distribute YIELD rewards (owner only)
(define-public (distribute-yield (recipient principal) (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (unwrap! (mint-yield recipient amount) err-insufficient-balance)
    (ok true)
  )
)

;; Initialize - Mint initial HOLLOW governance tokens to contract owner
(define-public (initialize)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set hollow-balances contract-owner u1000000000) ;; 1 billion HOLLOW
    (ok true)
  )
)