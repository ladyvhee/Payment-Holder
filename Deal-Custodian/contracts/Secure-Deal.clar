;; BUSINESS TRANSACTION ESCROW PLATFORM
;; A secure, trustless escrow system for B2B transactions with automated fund release,
;; dispute resolution, multi-stage order tracking, and platform fee management.
;; Enables safe commerce between businesses by holding funds until delivery confirmation.

;; ERROR CONSTANTS
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-OWNER-ONLY-OPERATION (err u101))
(define-constant ERR-ORDER-NOT-FOUND (err u102))
(define-constant ERR-ORDER-ALREADY-EXISTS (err u103))
(define-constant ERR-INVALID-ORDER-STATE (err u104))
(define-constant ERR-INSUFFICIENT-BALANCE (err u105))
(define-constant ERR-PAYMENT-TRANSFER-FAILED (err u106))
(define-constant ERR-ORDER-EXPIRED (err u107))
(define-constant ERR-ORDER-NOT-YET-EXPIRED (err u108))
(define-constant ERR-INVALID-PAYMENT-AMOUNT (err u109))
(define-constant ERR-DISPUTE-NOT-FOUND (err u110))
(define-constant ERR-DISPUTE-ALREADY-RESOLVED (err u111))
(define-constant ERR-SAME-PARTY-TRANSACTION (err u112))
(define-constant ERR-INVALID-EXPIRATION-DURATION (err u113))
(define-constant ERR-INVALID-DESCRIPTION (err u114))
(define-constant ERR-INVALID-DISPUTE-REASON (err u115))
(define-constant ERR-INVALID-WINDOW-DURATION (err u116))

;; ORDER STATE CONSTANTS
(define-constant ORDER-STATE-AWAITING-PAYMENT u0)
(define-constant ORDER-STATE-PAYMENT-RECEIVED u1)
(define-constant ORDER-STATE-GOODS-IN-TRANSIT u2)
(define-constant ORDER-STATE-DELIVERY-CONFIRMED u3)
(define-constant ORDER-STATE-FUNDS-RELEASED u4)
(define-constant ORDER-STATE-UNDER-DISPUTE u5)
(define-constant ORDER-STATE-CANCELLED u6)
(define-constant ORDER-STATE-REFUND-PROCESSED u7)

;; OPERATIONAL CONSTANTS
(define-constant contract-administrator tx-sender)
(define-constant basis-points-denominator u10000)
(define-constant maximum-fee-percentage u1000) ;; 10% maximum
(define-constant blocks-per-day u144) ;; Approximate: 10 min per block
(define-constant maximum-orders-per-user u200)
(define-constant minimum-expiration-blocks u144) ;; Minimum 1 day
(define-constant maximum-expiration-blocks u20160) ;; Maximum ~140 days
(define-constant minimum-description-length u1)
(define-constant minimum-dispute-reason-length u10)
(define-constant minimum-window-duration u144) ;; Minimum 1 day
(define-constant maximum-window-duration u4320) ;; Maximum ~30 days

;; CONFIGURATION VARIABLES
(define-data-var next-order-identifier uint u1)
(define-data-var platform-commission-rate uint u250) ;; 2.5% in basis points
(define-data-var dispute-resolution-period uint u1440) ;; ~10 days in blocks

;; DATA STORAGE MAPS
;; Primary order information storage
(define-map transaction-records
  uint
  {
    purchasing-party: principal,
    supplying-party: principal,
    transaction-value: uint,
    order-details: (string-ascii 256),
    current-state: uint,
    timestamp-created: uint,
    timestamp-funded: (optional uint),
    timestamp-shipped: (optional uint),
    timestamp-delivered: (optional uint),
    timestamp-finalized: (optional uint),
    expiration-block-height: uint
  }
)

;; Dispute tracking and resolution
(define-map dispute-records
  uint
  {
    dispute-initiator: principal,
    dispute-justification: (string-ascii 512),
    timestamp-raised: uint,
    is-resolved: bool,
    resolution-details: (optional (string-ascii 256))
  }
)

;; User order history tracking
(define-map participant-order-history
  principal
  (list 200 uint)
)

;; Platform revenue tracking per transaction
(define-map accumulated-platform-fees
  principal
  uint
)

;; PRIVATE HELPER FUNCTIONS
;; Associates an order with a user's transaction history
(define-private (register-order-for-participant (participant principal) (transaction-id uint))
  (let
    (
      (existing-orders (default-to (list) (map-get? participant-order-history participant)))
    )
    (map-set participant-order-history 
      participant 
      (unwrap-panic (as-max-len? (append existing-orders transaction-id) u200))
    )
  )
)

;; Calculates platform commission based on transaction value
(define-private (compute-platform-commission (transaction-value uint))
  (/ (* transaction-value (var-get platform-commission-rate)) basis-points-denominator)
)

;; Calculates net amount payable to seller after commission
(define-private (compute-seller-payout (transaction-value uint))
  (- transaction-value (compute-platform-commission transaction-value))
)

;; Validates if caller is authorized for the transaction
(define-private (validate-transaction-participant (transaction-id uint) (caller principal))
  (match (map-get? transaction-records transaction-id)
    order-data (or 
      (is-eq caller (get purchasing-party order-data))
      (is-eq caller (get supplying-party order-data))
    )
    false
  )
)

;; Records platform commission for accounting
(define-private (record-commission-payment (recipient principal) (commission-amount uint))
  (map-set accumulated-platform-fees 
    recipient
    (+ (default-to u0 (map-get? accumulated-platform-fees recipient)) commission-amount)
  )
)

;; Validates description is not empty
(define-private (validate-description (description (string-ascii 256)))
  (>= (len description) minimum-description-length)
)

;; Validates dispute reason meets minimum length
(define-private (validate-dispute-reason (reason (string-ascii 512)))
  (>= (len reason) minimum-dispute-reason-length)
)

;; PUBLIC READ-ONLY FUNCTIONS
(define-read-only (fetch-order-details (transaction-id uint))
  (ok (map-get? transaction-records transaction-id))
)

(define-read-only (fetch-dispute-information (transaction-id uint))
  (ok (map-get? dispute-records transaction-id))
)

(define-read-only (fetch-user-transaction-history (participant principal))
  (ok (default-to (list) (map-get? participant-order-history participant)))
)

(define-read-only (get-current-commission-rate)
  (ok (var-get platform-commission-rate))
)

(define-read-only (get-dispute-window-duration)
  (ok (var-get dispute-resolution-period))
)

(define-read-only (fetch-accumulated-fees (recipient principal))
  (ok (default-to u0 (map-get? accumulated-platform-fees recipient)))
)

(define-read-only (get-next-order-id)
  (ok (var-get next-order-identifier))
)

(define-read-only (calculate-fee-breakdown (transaction-value uint))
  (ok {
    total-amount: transaction-value,
    platform-fee: (compute-platform-commission transaction-value),
    seller-receives: (compute-seller-payout transaction-value)
  })
)

;; ORDER CREATION AND INITIALIZATION
(define-public (initialize-business-transaction 
    (supplier principal) 
    (payment-amount uint) 
    (transaction-description (string-ascii 256)) 
    (validity-duration-blocks uint))
  (let
    (
      (new-transaction-id (var-get next-order-identifier))
      (expiration-height (+ stacks-block-height validity-duration-blocks))
    )
    ;; Validation checks
    (asserts! (> payment-amount u0) ERR-INVALID-PAYMENT-AMOUNT)
    (asserts! (not (is-eq tx-sender supplier)) ERR-SAME-PARTY-TRANSACTION)
    (asserts! (validate-description transaction-description) ERR-INVALID-DESCRIPTION)
    (asserts! (>= validity-duration-blocks minimum-expiration-blocks) ERR-INVALID-EXPIRATION-DURATION)
    (asserts! (<= validity-duration-blocks maximum-expiration-blocks) ERR-INVALID-EXPIRATION-DURATION)
    
    ;; Create order record
    (map-set transaction-records new-transaction-id
      {
        purchasing-party: tx-sender,
        supplying-party: supplier,
        transaction-value: payment-amount,
        order-details: transaction-description,
        current-state: ORDER-STATE-AWAITING-PAYMENT,
        timestamp-created: stacks-block-height,
        timestamp-funded: none,
        timestamp-shipped: none,
        timestamp-delivered: none,
        timestamp-finalized: none,
        expiration-block-height: expiration-height
      }
    )
    
    ;; Register order with both parties
    (register-order-for-participant tx-sender new-transaction-id)
    (register-order-for-participant supplier new-transaction-id)
    
    ;; Increment order counter
    (var-set next-order-identifier (+ new-transaction-id u1))
    
    (ok new-transaction-id)
  )
)

;; PAYMENT AND FUNDING OPERATIONS
(define-public (deposit-payment-to-escrow (transaction-id uint))
  (let
    (
      (order-info (unwrap! (map-get? transaction-records transaction-id) ERR-ORDER-NOT-FOUND))
      (payment-value (get transaction-value order-info))
    )
    ;; Authorization and state validation
    (asserts! (is-eq tx-sender (get purchasing-party order-info)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get current-state order-info) ORDER-STATE-AWAITING-PAYMENT) ERR-INVALID-ORDER-STATE)
    (asserts! (< stacks-block-height (get expiration-block-height order-info)) ERR-ORDER-EXPIRED)
    
    ;; Transfer funds to escrow
    (try! (stx-transfer? payment-value tx-sender (as-contract tx-sender)))
    
    ;; Update order state
    (map-set transaction-records transaction-id
      (merge order-info {
        current-state: ORDER-STATE-PAYMENT-RECEIVED,
        timestamp-funded: (some stacks-block-height)
      })
    )
    
    (ok true)
  )
)

;; SHIPMENT AND DELIVERY TRACKING
(define-public (update-shipment-status (transaction-id uint) (shipment-tracking (string-ascii 256)))
  (let
    (
      (order-info (unwrap! (map-get? transaction-records transaction-id) ERR-ORDER-NOT-FOUND))
    )
    ;; Authorization and state validation
    (asserts! (is-eq tx-sender (get supplying-party order-info)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get current-state order-info) ORDER-STATE-PAYMENT-RECEIVED) ERR-INVALID-ORDER-STATE)
    (asserts! (validate-description shipment-tracking) ERR-INVALID-DESCRIPTION)
    
    ;; Update to shipped state
    (map-set transaction-records transaction-id
      (merge order-info {
        current-state: ORDER-STATE-GOODS-IN-TRANSIT,
        timestamp-shipped: (some stacks-block-height),
        order-details: shipment-tracking
      })
    )
    
    (ok true)
  )
)

(define-public (acknowledge-successful-delivery (transaction-id uint))
  (let
    (
      (order-info (unwrap! (map-get? transaction-records transaction-id) ERR-ORDER-NOT-FOUND))
    )
    ;; Authorization and state validation
    (asserts! (is-eq tx-sender (get purchasing-party order-info)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get current-state order-info) ORDER-STATE-GOODS-IN-TRANSIT) ERR-INVALID-ORDER-STATE)
    
    ;; Mark as delivered
    (map-set transaction-records transaction-id
      (merge order-info {
        current-state: ORDER-STATE-DELIVERY-CONFIRMED,
        timestamp-delivered: (some stacks-block-height)
      })
    )
    
    (ok true)
  )
)

;; FUND RELEASE AND COMPLETION
(define-public (finalize-transaction-and-release-funds (transaction-id uint))
  (let
    (
      (order-info (unwrap! (map-get? transaction-records transaction-id) ERR-ORDER-NOT-FOUND))
      (total-amount (get transaction-value order-info))
      (commission-fee (compute-platform-commission total-amount))
      (seller-payment (compute-seller-payout total-amount))
      (supplier (get supplying-party order-info))
    )
    ;; Authorization and state validation
    (asserts! (is-eq tx-sender (get purchasing-party order-info)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get current-state order-info) ORDER-STATE-DELIVERY-CONFIRMED) ERR-INVALID-ORDER-STATE)
    
    ;; Release funds to seller
    (try! (as-contract (stx-transfer? seller-payment tx-sender supplier)))
    
    ;; Record platform commission
    (record-commission-payment supplier commission-fee)
    
    ;; Mark as completed
    (map-set transaction-records transaction-id
      (merge order-info {
        current-state: ORDER-STATE-FUNDS-RELEASED,
        timestamp-finalized: (some stacks-block-height)
      })
    )
    
    (ok true)
  )
)

;; DISPUTE MANAGEMENT
(define-public (initiate-transaction-dispute (transaction-id uint) (dispute-reason (string-ascii 512)))
  (let
    (
      (order-info (unwrap! (map-get? transaction-records transaction-id) ERR-ORDER-NOT-FOUND))
    )
    ;; Verify caller is transaction participant
    (asserts! (validate-transaction-participant transaction-id tx-sender) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Validate dispute reason
    (asserts! (validate-dispute-reason dispute-reason) ERR-INVALID-DISPUTE-REASON)
    
    ;; Verify order is in disputable state
    (asserts! (or
      (is-eq (get current-state order-info) ORDER-STATE-PAYMENT-RECEIVED)
      (is-eq (get current-state order-info) ORDER-STATE-GOODS-IN-TRANSIT)
      (is-eq (get current-state order-info) ORDER-STATE-DELIVERY-CONFIRMED)
    ) ERR-INVALID-ORDER-STATE)
    
    ;; Create dispute record
    (map-set dispute-records transaction-id
      {
        dispute-initiator: tx-sender,
        dispute-justification: dispute-reason,
        timestamp-raised: stacks-block-height,
        is-resolved: false,
        resolution-details: none
      }
    )
    
    ;; Update order state
    (map-set transaction-records transaction-id
      (merge order-info { current-state: ORDER-STATE-UNDER-DISPUTE })
    )
    
    (ok true)
  )
)

(define-public (adjudicate-dispute 
    (transaction-id uint) 
    (refund-to-buyer bool) 
    (resolution-explanation (string-ascii 256)))
  (let
    (
      (order-info (unwrap! (map-get? transaction-records transaction-id) ERR-ORDER-NOT-FOUND))
      (dispute-info (unwrap! (map-get? dispute-records transaction-id) ERR-DISPUTE-NOT-FOUND))
      (total-amount (get transaction-value order-info))
    )
    ;; Administrative authorization
    (asserts! (is-eq tx-sender contract-administrator) ERR-OWNER-ONLY-OPERATION)
    (asserts! (is-eq (get current-state order-info) ORDER-STATE-UNDER-DISPUTE) ERR-INVALID-ORDER-STATE)
    (asserts! (not (get is-resolved dispute-info)) ERR-DISPUTE-ALREADY-RESOLVED)
    (asserts! (validate-description resolution-explanation) ERR-INVALID-DESCRIPTION)
    
    ;; Execute resolution
    (if refund-to-buyer
      ;; Option A: Refund buyer
      (begin
        (try! (as-contract (stx-transfer? total-amount tx-sender (get purchasing-party order-info))))
        (map-set transaction-records transaction-id
          (merge order-info {
            current-state: ORDER-STATE-REFUND-PROCESSED,
            timestamp-finalized: (some stacks-block-height)
          })
        )
      )
      ;; Option B: Pay seller
      (begin
        (let
          (
            (commission-amount (compute-platform-commission total-amount))
            (seller-payout (compute-seller-payout total-amount))
          )
          (try! (as-contract (stx-transfer? seller-payout tx-sender (get supplying-party order-info))))
          (record-commission-payment (get supplying-party order-info) commission-amount)
          (map-set transaction-records transaction-id
            (merge order-info {
              current-state: ORDER-STATE-FUNDS-RELEASED,
              timestamp-finalized: (some stacks-block-height)
            })
          )
        )
      )
    )
    
    ;; Mark dispute as resolved
    (map-set dispute-records transaction-id
      (merge dispute-info {
        is-resolved: true,
        resolution-details: (some resolution-explanation)
      })
    )
    
    (ok true)
  )
)

;; ORDER CANCELLATION AND REFUNDS
(define-public (cancel-pending-transaction (transaction-id uint))
  (let
    (
      (order-info (unwrap! (map-get? transaction-records transaction-id) ERR-ORDER-NOT-FOUND))
    )
    ;; Verify caller is transaction participant
    (asserts! (validate-transaction-participant transaction-id tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get current-state order-info) ORDER-STATE-AWAITING-PAYMENT) ERR-INVALID-ORDER-STATE)
    
    ;; Cancel order
    (map-set transaction-records transaction-id
      (merge order-info { current-state: ORDER-STATE-CANCELLED })
    )
    
    (ok true)
  )
)

(define-public (process-expiration-refund (transaction-id uint))
  (let
    (
      (order-info (unwrap! (map-get? transaction-records transaction-id) ERR-ORDER-NOT-FOUND))
      (refund-amount (get transaction-value order-info))
    )
    ;; Validate expiration conditions
    (asserts! (is-eq (get current-state order-info) ORDER-STATE-PAYMENT-RECEIVED) ERR-INVALID-ORDER-STATE)
    (asserts! (>= stacks-block-height (get expiration-block-height order-info)) ERR-ORDER-NOT-YET-EXPIRED)
    
    ;; Process refund
    (try! (as-contract (stx-transfer? refund-amount tx-sender (get purchasing-party order-info))))
    
    ;; Update order state
    (map-set transaction-records transaction-id
      (merge order-info {
        current-state: ORDER-STATE-REFUND-PROCESSED,
        timestamp-finalized: (some stacks-block-height)
      })
    )
    
    (ok true)
  )
)

;; ADMINISTRATIVE FUNCTIONS
(define-public (configure-platform-commission (new-commission-rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-administrator) ERR-OWNER-ONLY-OPERATION)
    (asserts! (<= new-commission-rate maximum-fee-percentage) ERR-INVALID-PAYMENT-AMOUNT)
    (var-set platform-commission-rate new-commission-rate)
    (ok true)
  )
)

(define-public (configure-dispute-window (new-window-duration uint))
  (begin
    (asserts! (is-eq tx-sender contract-administrator) ERR-OWNER-ONLY-OPERATION)
    (asserts! (>= new-window-duration minimum-window-duration) ERR-INVALID-WINDOW-DURATION)
    (asserts! (<= new-window-duration maximum-window-duration) ERR-INVALID-WINDOW-DURATION)
    (var-set dispute-resolution-period new-window-duration)
    (ok true)
  )
)

(define-public (withdraw-accumulated-commissions (withdrawal-amount uint))
  (let
    (
      (available-balance (default-to u0 (map-get? accumulated-platform-fees contract-administrator)))
    )
    (asserts! (is-eq tx-sender contract-administrator) ERR-OWNER-ONLY-OPERATION)
    (asserts! (<= withdrawal-amount available-balance) ERR-INSUFFICIENT-BALANCE)
    
    ;; Transfer fees to administrator
    (try! (as-contract (stx-transfer? withdrawal-amount tx-sender contract-administrator)))
    
    ;; Update balance
    (map-set accumulated-platform-fees contract-administrator (- available-balance withdrawal-amount))
    
    (ok true)
  )
)