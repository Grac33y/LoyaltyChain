;; LoyaltyChain - Decentralized Rewards & Loyalty Points System
;; Transparent merchant loyalty programs with point tracking

;; Data storage
(define-map merchant-programs principal {
  active: bool,
  total-points-issued: uint,
  total-points-redeemed: uint,
  customer-count: uint,
  tier-multiplier: uint,
  created-at: uint
})

(define-map customer-accounts {merchant: principal, customer: principal} {
  points-balance: uint,
  tier-level: uint,
  total-earned: uint,
  total-redeemed: uint,
  last-activity: uint
})

(define-map redemption-records {merchant: principal, customer: principal, redemption-id: uint} {
  points-spent: uint,
  reward-value: uint,
  timestamp: uint,
  status: (string-ascii 32)
})

(define-map point-expiration {merchant: principal, customer: principal} {
  expiration-date: uint,
  points-expiring: uint
})

;; Constants
(define-constant ERR_NOT_AUTHORIZED (err u300))
(define-constant ERR_INVALID_PARAMS (err u301))
(define-constant ERR_MERCHANT_NOT_FOUND (err u302))
(define-constant ERR_CUSTOMER_NOT_FOUND (err u303))
(define-constant ERR_INSUFFICIENT_POINTS (err u304))
(define-constant ERR_ALREADY_REGISTERED (err u305))
(define-constant ERR_INVALID_PRINCIPAL (err u306))
(define-constant ERR_POINTS_EXPIRED (err u307))
(define-constant ERR_INVALID_TIER (err u308))

(define-constant ZERO_ADDRESS 'SP000000000000000000002Q6VF78)
(define-constant MIN_POINTS_ISSUE u100)
(define-constant MAX_TIER_LEVEL u5)
(define-constant POINTS_EXPIRATION_PERIOD u5184000)
(define-constant MIN_REDEMPTION_POINTS u50)

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var next-redemption-id uint u1)
(define-data-var platform-fee-percent uint u3)
(define-data-var platform-balance uint u0)

;; Admin functions
(define-public (set-contract-owner (new-owner principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq new-owner ZERO_ADDRESS)) ERR_INVALID_PRINCIPAL)
    (ok (var-set contract-owner new-owner))))

(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_NOT_AUTHORIZED)
    (asserts! (<= new-fee u10) ERR_INVALID_PARAMS)
    (ok (var-set platform-fee-percent new-fee))))

;; Merchant functions
(define-public (register-merchant (tier-multiplier uint))
  (begin
    (asserts! (is-none (map-get? merchant-programs tx-sender)) ERR_ALREADY_REGISTERED)
    (asserts! (and (> tier-multiplier u0) (<= tier-multiplier u10)) ERR_INVALID_PARAMS)
    (ok (map-set merchant-programs tx-sender {
      active: true,
      total-points-issued: u0,
      total-points-redeemed: u0,
      customer-count: u0,
      tier-multiplier: tier-multiplier,
      created-at: u0
    }))))

(define-public (deactivate-merchant)
  (let ((merchant (unwrap! (map-get? merchant-programs tx-sender) ERR_MERCHANT_NOT_FOUND)))
    (ok (map-set merchant-programs tx-sender (merge merchant {active: false})))))

(define-public (reactivate-merchant)
  (let ((merchant (unwrap! (map-get? merchant-programs tx-sender) ERR_MERCHANT_NOT_FOUND)))
    (ok (map-set merchant-programs tx-sender (merge merchant {active: true})))))

;; Point issuance functions
(define-public (issue-points (customer principal) (points uint))
  (let (
    (merchant (unwrap! (map-get? merchant-programs tx-sender) ERR_MERCHANT_NOT_FOUND))
    (account-key {merchant: tx-sender, customer: customer})
    (current-account (default-to {points-balance: u0, tier-level: u1, total-earned: u0, total-redeemed: u0, last-activity: u0} (map-get? customer-accounts account-key)))
  )
    (asserts! (get active merchant) ERR_MERCHANT_NOT_FOUND)
    (asserts! (not (is-eq customer ZERO_ADDRESS)) ERR_INVALID_PRINCIPAL)
    (asserts! (>= points MIN_POINTS_ISSUE) ERR_INVALID_PARAMS)
    
    (let ((new-balance (+ (get points-balance current-account) points)))
      (map-set customer-accounts account-key (merge current-account {
        points-balance: new-balance,
        total-earned: (+ (get total-earned current-account) points),
        last-activity: u0
      }))
      
      (map-set merchant-programs tx-sender (merge merchant {
        total-points-issued: (+ (get total-points-issued merchant) points)
      }))
      
      (ok new-balance))))

(define-public (redeem-points (merchant principal) (points uint))
  (let (
    (account-key {merchant: merchant, customer: tx-sender})
    (account (unwrap! (map-get? customer-accounts account-key) ERR_CUSTOMER_NOT_FOUND))
    (merchant-data (unwrap! (map-get? merchant-programs merchant) ERR_MERCHANT_NOT_FOUND))
  )
    (asserts! (>= (get points-balance account) points) ERR_INSUFFICIENT_POINTS)
    (asserts! (>= points MIN_REDEMPTION_POINTS) ERR_INVALID_PARAMS)
    
    (let (
      (tier-bonus (/ (* points (get tier-multiplier merchant-data)) u100))
      (reward-value (+ points tier-bonus))
      (redemption-id (var-get next-redemption-id))
    )
      (map-set customer-accounts account-key (merge account {
        points-balance: (- (get points-balance account) points),
        total-redeemed: (+ (get total-redeemed account) points)
      }))
      
      (map-set redemption-records {merchant: merchant, customer: tx-sender, redemption-id: redemption-id} {
        points-spent: points,
        reward-value: reward-value,
        timestamp: u0,
        status: "completed"
      })
      
      (map-set merchant-programs merchant (merge merchant-data {
        total-points-redeemed: (+ (get total-points-redeemed merchant-data) points)
      }))
      
      (var-set next-redemption-id (+ redemption-id u1))
      
      (ok reward-value))))

(define-public (upgrade-tier (merchant principal) (new-tier uint))
  (let (
    (account-key {merchant: merchant, customer: tx-sender})
    (account (unwrap! (map-get? customer-accounts account-key) ERR_CUSTOMER_NOT_FOUND))
  )
    (asserts! (and (> new-tier u0) (<= new-tier MAX_TIER_LEVEL)) ERR_INVALID_TIER)
    (asserts! (> new-tier (get tier-level account)) ERR_INVALID_PARAMS)
    
    (ok (map-set customer-accounts account-key (merge account {tier-level: new-tier})))))

(define-public (withdraw-platform-fees)
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_NOT_AUTHORIZED)
    (let ((amount (var-get platform-balance)))
      (asserts! (> amount u0) ERR_INSUFFICIENT_POINTS)
      
      (try! (as-contract (stx-transfer? amount tx-sender (var-get contract-owner))))
      
      (var-set platform-balance u0)
      
      (ok amount))))

;; Read-only functions
(define-read-only (get-merchant-program (merchant principal))
  (map-get? merchant-programs merchant))

(define-read-only (get-customer-account (merchant principal) (customer principal))
  (map-get? customer-accounts {merchant: merchant, customer: customer}))

(define-read-only (get-redemption-record (merchant principal) (customer principal) (redemption-id uint))
  (map-get? redemption-records {merchant: merchant, customer: customer, redemption-id: redemption-id}))

(define-read-only (get-platform-fee)
  (var-get platform-fee-percent))

(define-read-only (get-platform-balance)
  (var-get platform-balance))