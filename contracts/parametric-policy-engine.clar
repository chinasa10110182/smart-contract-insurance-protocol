
;; title: parametric-policy-engine
;; version: 1.0
;; summary: Smart contract for parametric insurance policies
;; description: Defines insurance policy terms with specific trigger conditions, monitors data feeds
;;             for trigger events, automatically calculates and executes payouts when conditions are met,
;;             and manages premium collection and risk pooling.

;; Error codes
(define-constant ERR-UNAUTHORIZED u100)
(define-constant ERR-INVALID-PREMIUM u101)
(define-constant ERR-INVALID-COVERAGE u102)
(define-constant ERR-POLICY-EXISTS u103)
(define-constant ERR-POLICY-NOT-FOUND u104)
(define-constant ERR-POLICY-EXPIRED u105)
(define-constant ERR-POLICY-INACTIVE u106)
(define-constant ERR-INSUFFICIENT-FUNDS u107)
(define-constant ERR-TRIGGER-CONDITION-NOT-MET u108)
(define-constant ERR-ALREADY-PAID u109)
(define-constant ERR-POOL-INSUFFICIENT u110)

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant MINIMUM-PREMIUM u10000) ;; in micro-STX (0.01 STX)
(define-constant MAXIMUM-COVERAGE u100000000) ;; in micro-STX (100 STX)
(define-constant MINIMUM-POLICY-DURATION u1440) ;; blocks (approx 10 days)
(define-constant PLATFORM-FEE-PERCENT u5) ;; 5% fee on premiums

;; Policy status enumeration
(define-data-var next-policy-id uint u1)

;; Pool balance for policy payouts
(define-data-var insurance-pool uint u0)
(define-data-var platform-fees uint u0)

;; Policy types
(define-constant POLICY-TYPE-FLIGHT-DELAY u1)
(define-constant POLICY-TYPE-CROP-WEATHER u2)
(define-constant POLICY-TYPE-EVENT-CANCEL u3)

;; Data structures
;; Represents an insurance policy with its terms and status
(define-map policies 
  uint 
  {
    owner: principal,
    policy-type: uint,
    premium-paid: uint,
    coverage-amount: uint,
    start-block: uint,
    expiration-block: uint,
    is-active: bool,
    is-paid-out: bool,
    data-feed-key: (string-ascii 64),
    trigger-value: uint, ;; The threshold value that triggers the payout
    trigger-comparison: (string-ascii 8), ;; "gt", "lt", "eq", "gte", "lte"
    metadata: (optional (string-ascii 256))
  }
)

;; Tracking policy IDs by owner
(define-map policies-by-owner
  principal
  (list 50 uint)
)

;; Premium receipt for policy purchases
(define-map premium-receipts
  uint  ;; policy-id
  {
    amount: uint,
    block-height: uint,
    tx-id: (string-ascii 64)
  }
)

;; Payout records
(define-map payout-records
  uint  ;; policy-id
  {
    amount: uint,
    block-height: uint,
    tx-id: (string-ascii 64),
    data-value: uint, ;; The actual value that triggered the payout
    trigger-timestamp: uint
  }
)

;; Public functions

;; Create a new insurance policy by paying premium
(define-public (create-policy 
                (policy-type uint) 
                (premium uint) 
                (coverage-amount uint) 
                (duration-blocks uint) 
                (data-feed-key (string-ascii 64))
                (trigger-value uint)
                (trigger-comparison (string-ascii 8))
                (metadata (optional (string-ascii 256))))
  (let (
        (policy-id (var-get next-policy-id))
        (start-block burn-block-height)
        (expiration-block (+ burn-block-height duration-blocks))
        (platform-fee (calculate-platform-fee premium))
        (pool-contribution (- premium platform-fee))
        (owner-policies (default-to (list) (map-get? policies-by-owner tx-sender)))
      )
    ;; Validations
    (asserts! (>= premium MINIMUM-PREMIUM) (err ERR-INVALID-PREMIUM))
    (asserts! (<= coverage-amount MAXIMUM-COVERAGE) (err ERR-INVALID-COVERAGE))
    (asserts! (>= duration-blocks MINIMUM-POLICY-DURATION) (err ERR-POLICY-EXPIRED))
    (asserts! (is-valid-trigger-comparison trigger-comparison) (err ERR-UNAUTHORIZED))

    ;; Transfer premium from user to contract
    (try! (stx-transfer? premium tx-sender (as-contract tx-sender)))
    
    ;; Create new policy
    (map-set policies policy-id {
      owner: tx-sender,
      policy-type: policy-type,
      premium-paid: premium,
      coverage-amount: coverage-amount,
      start-block: start-block,
      expiration-block: expiration-block,
      is-active: true,
      is-paid-out: false,
      data-feed-key: data-feed-key,
      trigger-value: trigger-value,
      trigger-comparison: trigger-comparison,
      metadata: metadata
    })
    
    ;; Record premium receipt
    (map-set premium-receipts policy-id {
      amount: premium,
      block-height: burn-block-height,
      tx-id: (unwrap-panic (get-txid))
    })
    
    ;; Update owner's policies list
    (map-set policies-by-owner tx-sender (unwrap-panic (as-max-len? (append owner-policies policy-id) u50)))
    
    ;; Update platform fees and insurance pool
    (var-set platform-fees (+ (var-get platform-fees) platform-fee))
    (var-set insurance-pool (+ (var-get insurance-pool) pool-contribution))
    
    ;; Increment policy ID counter
    (var-set next-policy-id (+ policy-id u1))
    
    ;; Return policy ID
    (ok policy-id)
  )
)

;; Cancel policy and receive partial refund if policy hasn't expired
(define-public (cancel-policy (policy-id uint))
  (let (
        (policy (unwrap! (map-get? policies policy-id) (err ERR-POLICY-NOT-FOUND)))
        (refund-amount (calculate-refund-amount (get premium-paid policy) 
                                              (get start-block policy) 
                                              (get expiration-block policy)))
      )
    ;; Only policy owner can cancel
    (asserts! (is-eq (get owner policy) tx-sender) (err ERR-UNAUTHORIZED))
    ;; Policy must be active and not paid out
    (asserts! (get is-active policy) (err ERR-POLICY-INACTIVE))
    (asserts! (not (get is-paid-out policy)) (err ERR-ALREADY-PAID))
    
    ;; Update policy status
    (map-set policies policy-id (merge policy {
      is-active: false
    }))
    
    ;; Process refund
    (if (> refund-amount u0)
      (begin
        ;; Reduce insurance pool balance
        (var-set insurance-pool (- (var-get insurance-pool) refund-amount))
        ;; Transfer refund to policy owner
        (unwrap-panic (as-contract (stx-transfer? refund-amount tx-sender (get owner policy))))
        true
      )
      ;; No refund available
      true
    )
    
    (ok refund-amount)
  )
)

;; Process policy payout when trigger conditions are met
;; This would typically be called by an authorized oracle or data provider
(define-public (process-policy-payout (policy-id uint) (data-value uint) (trigger-timestamp uint))
  (let (
        (policy (unwrap! (map-get? policies policy-id) (err ERR-POLICY-NOT-FOUND)))
        (coverage-amount (get coverage-amount policy))
      )
    ;; Only contract owner or oracle can trigger payouts
    (asserts! (is-eq CONTRACT-OWNER tx-sender) (err ERR-UNAUTHORIZED))
    
    ;; Verify policy status
    (asserts! (get is-active policy) (err ERR-POLICY-INACTIVE))
    (asserts! (not (get is-paid-out policy)) (err ERR-ALREADY-PAID))
    (asserts! (<= burn-block-height (get expiration-block policy)) (err ERR-POLICY-EXPIRED))
    
    ;; Check if trigger conditions are met
    (asserts! (is-trigger-condition-met 
               (get trigger-comparison policy) 
               data-value 
               (get trigger-value policy)) 
              (err ERR-TRIGGER-CONDITION-NOT-MET))
    
    ;; Check if pool has enough funds
    (asserts! (>= (var-get insurance-pool) coverage-amount) (err ERR-POOL-INSUFFICIENT))
    
    ;; Update policy status
    (map-set policies policy-id (merge policy {
      is-active: false,
      is-paid-out: true
    }))
    
    ;; Record payout
    (map-set payout-records policy-id {
      amount: coverage-amount,
      block-height: burn-block-height,
      tx-id: (unwrap-panic (get-txid)),
      data-value: data-value,
      trigger-timestamp: trigger-timestamp
    })
    
    ;; Update insurance pool
    (var-set insurance-pool (- (var-get insurance-pool) coverage-amount))
    
    ;; Transfer payout to policy owner
    (as-contract (try! (stx-transfer? coverage-amount tx-sender (get owner policy))))
    
    (ok coverage-amount)
  )
)

;; Withdraw platform fees (only contract owner)
(define-public (withdraw-fees (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (asserts! (<= amount (var-get platform-fees)) (err ERR-INSUFFICIENT-FUNDS))
    
    ;; Update platform fees balance
    (var-set platform-fees (- (var-get platform-fees) amount))
    
    ;; Transfer fees to contract owner
    (as-contract (try! (stx-transfer? amount tx-sender CONTRACT-OWNER)))
    
    (ok amount)
  )
)

;; Read only functions

;; Get policy details
(define-read-only (get-policy (policy-id uint))
  (map-get? policies policy-id)
)

;; Get policies by owner
(define-read-only (get-policies-by-owner (owner principal))
  (default-to (list) (map-get? policies-by-owner owner))
)

;; Get payout record for a policy
(define-read-only (get-payout-record (policy-id uint))
  (map-get? payout-records policy-id)
)

;; Get premium receipt for a policy
(define-read-only (get-premium-receipt (policy-id uint))
  (map-get? premium-receipts policy-id)
)

;; Get insurance pool balance
(define-read-only (get-insurance-pool-balance)
  (var-get insurance-pool)
)

;; Get platform fees balance
(define-read-only (get-platform-fees-balance)
  (var-get platform-fees)
)

;; Check if policy is active
(define-read-only (is-policy-active (policy-id uint))
  (let ((policy (map-get? policies policy-id)))
    (if (is-some policy)
      (get is-active (unwrap-panic policy))
      false
    )
  )
)

;; Private functions

;; Calculate platform fee
(define-private (calculate-platform-fee (premium uint))
  (/ (* premium PLATFORM-FEE-PERCENT) u100)
)

;; Calculate refund amount based on time remaining
(define-private (calculate-refund-amount (premium uint) (start-block uint) (expiration-block uint))
  (let (
        (total-duration (- expiration-block start-block))
        (elapsed-duration (- burn-block-height start-block))
        (remaining-duration (- expiration-block burn-block-height))
        (platform-fee (calculate-platform-fee premium))
        (premium-net (- premium platform-fee))
      )
    ;; If policy expired, no refund
    (if (>= burn-block-height expiration-block)
      u0
      ;; Otherwise prorate based on remaining duration
      (/ (* premium-net remaining-duration) total-duration)
    )
  )
)

;; Check if trigger conditions are met
(define-private (is-trigger-condition-met (comparison (string-ascii 8)) (actual-value uint) (trigger-value uint))
  (if (is-eq comparison "gt")
    (> actual-value trigger-value)
    (if (is-eq comparison "lt")
      (< actual-value trigger-value)
      (if (is-eq comparison "eq")
        (is-eq actual-value trigger-value)
        (if (is-eq comparison "gte")
          (>= actual-value trigger-value)
          (if (is-eq comparison "lte")
            (<= actual-value trigger-value)
            false
          )
        )
      )
    )
  )
)

;; Validate trigger comparison operator
(define-private (is-valid-trigger-comparison (comparison (string-ascii 8)))
  (or (is-eq comparison "gt")
      (is-eq comparison "lt")
      (is-eq comparison "eq")
      (is-eq comparison "gte")
      (is-eq comparison "lte"))
)

;; Get transaction ID
(define-private (get-txid)
  ;; In real implementation, would extract tx ID
  ;; Use a simple approach for now that returns a hardcoded string
  (ok "tx-id-placeholder")
)
