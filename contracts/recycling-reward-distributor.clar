;; Recycling Reward Distributor Contract
;; Distribute tokens for recycling activities and manage circular economy incentives

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u600))
(define-constant err-invalid-user (err u601))
(define-constant err-insufficient-balance (err u602))
(define-constant err-reward-already-claimed (err u603))
(define-constant err-invalid-activity (err u604))
(define-constant err-invalid-amount (err u605))

;; Token Constants
(define-constant token-name "EcoReward Token")
(define-constant token-symbol "ECO")
(define-constant token-decimals u6)
(define-constant total-supply u1000000000000) ;; 1M tokens with 6 decimals

;; Data Variables
(define-data-var next-reward-id uint u1)
(define-data-var base-reward-rate uint u1000) ;; 1 ECO per kg
(define-data-var total-rewards-distributed uint u0)
(define-data-var carbon-price-per-kg uint u5) ;; 5 ECO per kg of carbon saved

;; Token Maps
(define-map token-balances principal uint)
(define-map token-allowances { owner: principal, spender: principal } uint)

;; Reward Maps
(define-map user-rewards
  { user-id: uint }
  {
    total-earned: uint,
    total-claimed: uint,
    recycling-rewards: uint,
    carbon-rewards: uint,
    bonus-rewards: uint,
    last-activity: uint
  }
)

(define-map reward-claims
  { reward-id: uint }
  {
    user-id: uint,
    activity-type: (string-ascii 50),
    base-amount: uint,
    bonus-multiplier: uint,
    total-reward: uint,
    claim-date: uint,
    waste-id: (optional uint),
    claimed: bool
  }
)

(define-map circular-economy-metrics
  { user-id: uint }
  {
    materials-recovered: uint,
    carbon-impact-reduced: uint,
    economic-value-created: uint,
    participation-score: uint,
    sustainability-level: (string-ascii 20)
  }
)

(define-map reward-multipliers
  { activity-type: (string-ascii 50) }
  {
    base-multiplier: uint,
    quality-bonus: uint,
    frequency-bonus: uint,
    impact-bonus: uint
  }
)

;; SIP-010 Token Implementation

(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
  (let
    (
      (sender-balance (get-balance sender))
    )
    (asserts! (>= sender-balance amount) (err u1))
    (if (is-eq sender recipient)
      (ok true)
      (begin
        (map-set token-balances sender (- sender-balance amount))
        (map-set token-balances recipient (+ (get-balance recipient) amount))
        (print { type: "sip010-transfer", sender: sender, recipient: recipient, amount: amount, memo: memo })
        (ok true)
      )
    )
  )
)

(define-read-only (get-name)
  (ok token-name)
)

(define-read-only (get-symbol)
  (ok token-symbol)
)

(define-read-only (get-decimals)
  (ok token-decimals)
)

(define-read-only (get-balance (account principal))
  (default-to u0 (map-get? token-balances account))
)

(define-read-only (get-total-supply)
  (ok total-supply)
)

(define-read-only (get-token-uri)
  (ok none)
)

;; Reward Functions

;; Calculate and distribute recycling rewards
(define-public (distribute-recycling-reward
  (user-id uint)
  (waste-id uint)
  (weight-kg uint)
  (material-type (string-ascii 50))
  (quality-score uint))
  (let
    (
      (reward-id (var-get next-reward-id))
      (base-reward (* weight-kg (var-get base-reward-rate)))
      (quality-bonus (/ (* base-reward quality-score) u100))
      (material-multiplier (get-material-multiplier material-type))
      (total-reward (+ base-reward (+ quality-bonus material-multiplier)))
    )
    (asserts! (> weight-kg u0) err-invalid-amount)
    (asserts! (<= quality-score u100) err-invalid-amount)
    
    ;; Record reward claim
    (map-set reward-claims
      { reward-id: reward-id }
      {
        user-id: user-id,
        activity-type: "recycling",
        base-amount: base-reward,
        bonus-multiplier: (+ u100 (/ (* quality-score u50) u100)),
        total-reward: total-reward,
        claim-date: block-height,
        waste-id: (some waste-id),
        claimed: false
      }
    )
    
    ;; Update user rewards
    (let
      (
        (user-reward-data (default-to
          { total-earned: u0, total-claimed: u0, recycling-rewards: u0, carbon-rewards: u0, bonus-rewards: u0, last-activity: u0 }
          (map-get? user-rewards { user-id: user-id })
        ))
      )
      (map-set user-rewards
        { user-id: user-id }
        (merge user-reward-data {
          total-earned: (+ (get total-earned user-reward-data) total-reward),
          recycling-rewards: (+ (get recycling-rewards user-reward-data) base-reward),
          bonus-rewards: (+ (get bonus-rewards user-reward-data) quality-bonus),
          last-activity: block-height
        })
      )
    )
    
    (var-set next-reward-id (+ reward-id u1))
    (ok reward-id)
  )
)

;; Distribute carbon impact rewards
(define-public (distribute-carbon-reward
  (user-id uint)
  (carbon-saved-kg uint)
  (verification-proof (buff 32)))
  (let
    (
      (reward-id (var-get next-reward-id))
      (carbon-reward (* carbon-saved-kg (var-get carbon-price-per-kg)))
    )
    (asserts! (> carbon-saved-kg u0) err-invalid-amount)
    
    (map-set reward-claims
      { reward-id: reward-id }
      {
        user-id: user-id,
        activity-type: "carbon-reduction",
        base-amount: carbon-reward,
        bonus-multiplier: u100,
        total-reward: carbon-reward,
        claim-date: block-height,
        waste-id: none,
        claimed: false
      }
    )
    
    ;; Update user carbon rewards
    (let
      (
        (user-reward-data (unwrap-panic (map-get? user-rewards { user-id: user-id })))
      )
      (map-set user-rewards
        { user-id: user-id }
        (merge user-reward-data {
          total-earned: (+ (get total-earned user-reward-data) carbon-reward),
          carbon-rewards: (+ (get carbon-rewards user-reward-data) carbon-reward),
          last-activity: block-height
        })
      )
    )
    
    (var-set next-reward-id (+ reward-id u1))
    (ok reward-id)
  )
)

;; Claim accumulated rewards
(define-public (claim-rewards (user-id uint) (amount uint))
  (let
    (
      (user-reward-data (unwrap! (map-get? user-rewards { user-id: user-id }) err-invalid-user))
      (unclaimed-balance (- (get total-earned user-reward-data) (get total-claimed user-reward-data)))
    )
    (asserts! (>= unclaimed-balance amount) err-insufficient-balance)
    (asserts! (> amount u0) err-invalid-amount)
    
    ;; Transfer tokens to user
    (map-set token-balances tx-sender (+ (get-balance tx-sender) amount))
    
    ;; Update claimed amount
    (map-set user-rewards
      { user-id: user-id }
      (merge user-reward-data {
        total-claimed: (+ (get total-claimed user-reward-data) amount)
      })
    )
    
    (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) amount))
    (ok amount)
  )
)

;; Update circular economy metrics
(define-public (update-circular-metrics
  (user-id uint)
  (materials-recovered uint)
  (carbon-impact uint)
  (economic-value uint))
  (let
    (
      (current-metrics (default-to
        { materials-recovered: u0, carbon-impact-reduced: u0, economic-value-created: u0, participation-score: u0, sustainability-level: "bronze" }
        (map-get? circular-economy-metrics { user-id: user-id })
      ))
      (new-participation-score (+ (get participation-score current-metrics) u1))
      (new-level (calculate-sustainability-level new-participation-score))
    )
    (map-set circular-economy-metrics
      { user-id: user-id }
      {
        materials-recovered: (+ (get materials-recovered current-metrics) materials-recovered),
        carbon-impact-reduced: (+ (get carbon-impact-reduced current-metrics) carbon-impact),
        economic-value-created: (+ (get economic-value-created current-metrics) economic-value),
        participation-score: new-participation-score,
        sustainability-level: new-level
      }
    )
    (ok true)
  )
)

;; Admin function to set reward multipliers
(define-public (set-reward-multiplier
  (activity-type (string-ascii 50))
  (base-multiplier uint)
  (quality-bonus uint)
  (frequency-bonus uint)
  (impact-bonus uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set reward-multipliers
      { activity-type: activity-type }
      {
        base-multiplier: base-multiplier,
        quality-bonus: quality-bonus,
        frequency-bonus: frequency-bonus,
        impact-bonus: impact-bonus
      }
    )
    (ok true)
  )
)

;; Private Functions

(define-private (get-material-multiplier (material-type (string-ascii 50)))
  (if (is-eq material-type "plastic")
    u150  ;; 1.5x multiplier for plastic
    (if (is-eq material-type "metal")
      u200  ;; 2x multiplier for metal
      (if (is-eq material-type "glass")
        u120  ;; 1.2x multiplier for glass
        u100  ;; 1x multiplier for other materials
      )
    )
  )
)

(define-private (calculate-sustainability-level (score uint))
  (if (>= score u100)
    "diamond"
    (if (>= score u50)
      "gold"
      (if (>= score u25)
        "silver"
        "bronze"
      )
    )
  )
)

;; Read-only Functions

;; Get user reward summary
(define-read-only (get-user-rewards (user-id uint))
  (map-get? user-rewards { user-id: user-id })
)

;; Get reward claim details
(define-read-only (get-reward-claim (reward-id uint))
  (map-get? reward-claims { reward-id: reward-id })
)

;; Get circular economy metrics
(define-read-only (get-circular-metrics (user-id uint))
  (map-get? circular-economy-metrics { user-id: user-id })
)

;; Get unclaimed reward balance
(define-read-only (get-unclaimed-balance (user-id uint))
  (match (map-get? user-rewards { user-id: user-id })
    reward-data
    (- (get total-earned reward-data) (get total-claimed reward-data))
    u0
  )
)

;; Get reward multipliers
(define-read-only (get-reward-multipliers (activity-type (string-ascii 50)))
  (map-get? reward-multipliers { activity-type: activity-type })
)

;; Get system reward statistics
(define-read-only (get-system-reward-stats)
  {
    total-rewards-distributed: (var-get total-rewards-distributed),
    base-reward-rate: (var-get base-reward-rate),
    carbon-price-per-kg: (var-get carbon-price-per-kg),
    total-reward-claims: (- (var-get next-reward-id) u1)
  }
)

