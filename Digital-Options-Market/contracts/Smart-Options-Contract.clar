;; Decentralized Options Trading Platform Smart Contract
;; This contract enables users to create, trade, and exercise financial options

;; CONSTANTS AND ERROR DEFINITIONS
(define-constant CONTRACT-OWNER-ADDRESS tx-sender)

;; Error Constants - Descriptive error messages
(define-constant ERROR-OWNER-ONLY-OPERATION (err u100))
(define-constant ERROR-OPTION-CONTRACT-NOT-FOUND (err u101))
(define-constant ERROR-UNAUTHORIZED-ACCESS-DENIED (err u102))
(define-constant ERROR-INVALID-AMOUNT-PROVIDED (err u103))
(define-constant ERROR-OPTION-CONTRACT-EXPIRED (err u104))
(define-constant ERROR-OPTION-CONTRACT-NOT-EXPIRED (err u105))
(define-constant ERROR-INSUFFICIENT-BALANCE-AMOUNT (err u106))
(define-constant ERROR-OPTION-ALREADY-EXERCISED (err u107))
(define-constant ERROR-INVALID-STRIKE-PRICE-VALUE (err u108))
(define-constant ERROR-INVALID-EXPIRY-DATE-PROVIDED (err u109))
(define-constant ERROR-OPTION-NOT-EXERCISABLE-STATE (err u110))
(define-constant ERROR-USER-OPTIONS-PORTFOLIO-FULL (err u111))
(define-constant ERROR-INVALID-ASSET-CONTRACT-ADDRESS (err u112))
(define-constant ERROR-INVALID-OPTION-TYPE-SELECTED (err u113))

;; Option Type Constants - Clear option type identifiers
(define-constant CALL-OPTION-TYPE-IDENTIFIER u1)
(define-constant PUT-OPTION-TYPE-IDENTIFIER u2)

;; Maximum values for validation - Security constraints
(define-constant MAXIMUM-OPTION-IDENTIFIER-VALUE u999999999)
(define-constant MAXIMUM-AMOUNT-VALUE u340282366920938463463374607431768211455) ;; max uint
(define-constant MINIMUM-STRIKE-PRICE-VALUE u1)
(define-constant MAXIMUM-FEE-BASIS-POINTS-ALLOWED u1000) ;; 10%

;; DATA VARIABLES - Platform State Management
(define-data-var next-option-contract-identifier uint u0)
(define-data-var platform-trading-fee-basis-points uint u100) ;; 1% fee (100 basis points)

;; DATA MAPS - Core Data Structures
;; Core options contracts storage
(define-map option-contracts-registry
  { option-contract-identifier: uint }
  {
    option-creator-principal: principal,
    current-option-holder-principal: principal,
    underlying-asset-contract-address: principal,
    financial-option-type-identifier: uint,
    exercise-strike-price-amount: uint,
    option-premium-payment-amount: uint,
    expiration-block-height-number: uint,
    underlying-asset-quantity-amount: uint,
    option-has-been-exercised-flag: bool,
    creation-block-height-number: uint
  }
)

;; User asset balances tracking system
(define-map user-asset-balances-registry
  { account-holder-principal: principal, asset-contract-address-principal: principal }
  { current-balance-amount-value: uint }
)

;; User-owned options portfolio tracking
(define-map account-owned-options-portfolio
  { account-address-principal: principal }
  { owned-option-identifiers-list: (list 1000 uint) }
)

;; PRIVATE HELPER FUNCTIONS - Internal Operations
;; Retrieve user's current balance for a specific asset
(define-private (get-account-asset-balance-amount (account-address-principal principal) (asset-contract-address-principal principal))
  (default-to u0 
    (get current-balance-amount-value 
      (map-get? user-asset-balances-registry 
        { 
          account-holder-principal: account-address-principal, 
          asset-contract-address-principal: asset-contract-address-principal 
        }
      )
    )
  )
)

;; Set user's balance for a specific asset
(define-private (update-account-asset-balance-amount (account-address-principal principal) (asset-contract-address-principal principal) (new-balance-amount-value uint))
  (map-set user-asset-balances-registry 
    { 
      account-holder-principal: account-address-principal, 
      asset-contract-address-principal: asset-contract-address-principal 
    } 
    { 
      current-balance-amount-value: new-balance-amount-value 
    }
  )
)

;; Add amount to user's existing balance
(define-private (increase-account-balance-amount (account-address-principal principal) (asset-contract-address-principal principal) (amount-to-add-value uint))
  (let ((existing-balance-amount (get-account-asset-balance-amount account-address-principal asset-contract-address-principal)))
    (update-account-asset-balance-amount account-address-principal asset-contract-address-principal (+ existing-balance-amount amount-to-add-value))
  )
)

;; Subtract amount from user's balance with validation
(define-private (decrease-account-balance-amount (account-address-principal principal) (asset-contract-address-principal principal) (amount-to-subtract-value uint))
  (let ((existing-balance-amount (get-account-asset-balance-amount account-address-principal asset-contract-address-principal)))
    (if (>= existing-balance-amount amount-to-subtract-value)
      (begin
        (update-account-asset-balance-amount account-address-principal asset-contract-address-principal (- existing-balance-amount amount-to-subtract-value))
        (ok true)
      )
      ERROR-INSUFFICIENT-BALANCE-AMOUNT
    )
  )
)

;; Calculate platform trading fee based on transaction amount
(define-private (compute-platform-trading-fee-amount (transaction-amount-value uint))
  (/ (* transaction-amount-value (var-get platform-trading-fee-basis-points)) u10000)
)

;; Check if option contract has expired based on current block height
(define-private (check-if-option-contract-expired (option-expiry-block-height uint))
  (> stacks-block-height option-expiry-block-height)
)

;; Add option identifier to user's owned options portfolio
(define-private (add-option-to-user-portfolio-list (account-address-principal principal) (new-option-identifier-value uint))
  (let ((existing-options-list (default-to (list) 
    (get owned-option-identifiers-list 
      (map-get? account-owned-options-portfolio 
        { account-address-principal: account-address-principal }
      )
    )
  )))
    (match (as-max-len? (append existing-options-list new-option-identifier-value) u1000)
      updated-options-list-result (begin
        (map-set account-owned-options-portfolio 
          { account-address-principal: account-address-principal }
          { owned-option-identifiers-list: updated-options-list-result }
        )
        (ok true)
      )
      ERROR-USER-OPTIONS-PORTFOLIO-FULL
    )
  )
)

;; Validate that asset contract address is not the zero address
(define-private (is-valid-asset-contract-address (asset-contract-address-principal principal))
  (not (is-eq asset-contract-address-principal 'SP000000000000000000002Q6VF78))
)

;; PUBLIC FUNCTIONS - OPTION CREATION AND TRADING
;; Create a new options contract with comprehensive validation
(define-public (create-new-option-contract-with-parameters 
  (underlying-asset-contract-address-principal principal)
  (desired-option-type-identifier uint)
  (desired-strike-price-amount uint)
  (required-premium-payment-amount uint)
  (expiration-block-height-number uint)
  (underlying-asset-quantity-amount uint)
)
  (let 
    (
      (new-option-contract-identifier-value (+ (var-get next-option-contract-identifier) u1))
      (required-collateral-amount-value (if (is-eq desired-option-type-identifier CALL-OPTION-TYPE-IDENTIFIER) 
                                          underlying-asset-quantity-amount 
                                          (* desired-strike-price-amount underlying-asset-quantity-amount)))
    )
    ;; Comprehensive input validation checks
    (asserts! (> underlying-asset-quantity-amount u0) ERROR-INVALID-AMOUNT-PROVIDED)
    (asserts! (<= underlying-asset-quantity-amount MAXIMUM-AMOUNT-VALUE) ERROR-INVALID-AMOUNT-PROVIDED)
    (asserts! (>= desired-strike-price-amount MINIMUM-STRIKE-PRICE-VALUE) ERROR-INVALID-STRIKE-PRICE-VALUE)
    (asserts! (<= desired-strike-price-amount MAXIMUM-AMOUNT-VALUE) ERROR-INVALID-STRIKE-PRICE-VALUE)
    (asserts! (> required-premium-payment-amount u0) ERROR-INVALID-AMOUNT-PROVIDED)
    (asserts! (<= required-premium-payment-amount MAXIMUM-AMOUNT-VALUE) ERROR-INVALID-AMOUNT-PROVIDED)
    (asserts! (> expiration-block-height-number stacks-block-height) ERROR-INVALID-EXPIRY-DATE-PROVIDED)
    (asserts! (or (is-eq desired-option-type-identifier CALL-OPTION-TYPE-IDENTIFIER) (is-eq desired-option-type-identifier PUT-OPTION-TYPE-IDENTIFIER)) ERROR-INVALID-OPTION-TYPE-SELECTED)
    (asserts! (is-valid-asset-contract-address underlying-asset-contract-address-principal) ERROR-INVALID-ASSET-CONTRACT-ADDRESS)
    
    ;; Verify creator has sufficient collateral amount
    (asserts! (>= (get-account-asset-balance-amount tx-sender underlying-asset-contract-address-principal) required-collateral-amount-value) ERROR-INSUFFICIENT-BALANCE-AMOUNT)
    
    ;; Lock required collateral in the contract
    (try! (decrease-account-balance-amount tx-sender underlying-asset-contract-address-principal required-collateral-amount-value))
    
    ;; Create new option contract record in registry
    (map-set option-contracts-registry
      { option-contract-identifier: new-option-contract-identifier-value }
      {
        option-creator-principal: tx-sender,
        current-option-holder-principal: tx-sender,
        underlying-asset-contract-address: underlying-asset-contract-address-principal,
        financial-option-type-identifier: desired-option-type-identifier,
        exercise-strike-price-amount: desired-strike-price-amount,
        option-premium-payment-amount: required-premium-payment-amount,
        expiration-block-height-number: expiration-block-height-number,
        underlying-asset-quantity-amount: underlying-asset-quantity-amount,
        option-has-been-exercised-flag: false,
        creation-block-height-number: stacks-block-height
      }
    )
    
    ;; Update option identifier counter for next contract
    (var-set next-option-contract-identifier new-option-contract-identifier-value)
    
    ;; Add option to creator's portfolio
    (try! (add-option-to-user-portfolio-list tx-sender new-option-contract-identifier-value))
    
    (ok new-option-contract-identifier-value)
  )
)

;; Purchase an existing option contract from the market
(define-public (purchase-option-contract-from-market (target-option-identifier-value uint))
  (let 
    (
      (option-contract-data-record (unwrap! (map-get? option-contracts-registry { option-contract-identifier: target-option-identifier-value }) ERROR-OPTION-CONTRACT-NOT-FOUND))
      (premium-payment-amount-required (get option-premium-payment-amount option-contract-data-record))
      (option-creator-address-principal (get option-creator-principal option-contract-data-record))
      (platform-fee-amount-calculated (compute-platform-trading-fee-amount premium-payment-amount-required))
      (creator-net-payment-amount (- premium-payment-amount-required platform-fee-amount-calculated))
    )
    ;; Input validation checks
    (asserts! (> target-option-identifier-value u0) ERROR-OPTION-CONTRACT-NOT-FOUND)
    (asserts! (<= target-option-identifier-value MAXIMUM-OPTION-IDENTIFIER-VALUE) ERROR-OPTION-CONTRACT-NOT-FOUND)
    
    ;; Business logic validation checks
    (asserts! (not (check-if-option-contract-expired (get expiration-block-height-number option-contract-data-record))) ERROR-OPTION-CONTRACT-EXPIRED)
    (asserts! (is-eq (get current-option-holder-principal option-contract-data-record) option-creator-address-principal) ERROR-UNAUTHORIZED-ACCESS-DENIED)
    (asserts! (not (is-eq tx-sender option-creator-address-principal)) ERROR-UNAUTHORIZED-ACCESS-DENIED)
    (asserts! (>= (get-account-asset-balance-amount tx-sender (get underlying-asset-contract-address option-contract-data-record)) premium-payment-amount-required) ERROR-INSUFFICIENT-BALANCE-AMOUNT)
    
    ;; Process premium payment transaction (buyer to creator minus platform fee)
    (try! (decrease-account-balance-amount tx-sender (get underlying-asset-contract-address option-contract-data-record) premium-payment-amount-required))
    (increase-account-balance-amount option-creator-address-principal (get underlying-asset-contract-address option-contract-data-record) creator-net-payment-amount)
    (increase-account-balance-amount CONTRACT-OWNER-ADDRESS (get underlying-asset-contract-address option-contract-data-record) platform-fee-amount-calculated)
    
    ;; Transfer option ownership to buyer
    (map-set option-contracts-registry
      { option-contract-identifier: target-option-identifier-value }
      (merge option-contract-data-record { current-option-holder-principal: tx-sender })
    )
    
    ;; Add option to buyer's portfolio
    (try! (add-option-to-user-portfolio-list tx-sender target-option-identifier-value))
    
    (ok true)
  )
)

;; PUBLIC FUNCTIONS - OPTION EXERCISE AND SETTLEMENT
;; Exercise an owned option contract before expiration
(define-public (exercise-owned-option-contract (target-option-identifier-value uint))
  (let 
    (
      (option-contract-data-record (unwrap! (map-get? option-contracts-registry { option-contract-identifier: target-option-identifier-value }) ERROR-OPTION-CONTRACT-NOT-FOUND))
      (contract-strike-price-amount (get exercise-strike-price-amount option-contract-data-record))
      (underlying-quantity-amount (get underlying-asset-quantity-amount option-contract-data-record))
      (contract-option-type-identifier (get financial-option-type-identifier option-contract-data-record))
      (underlying-asset-address-principal (get underlying-asset-contract-address option-contract-data-record))
      (original-creator-address-principal (get option-creator-principal option-contract-data-record))
    )
    ;; Input validation checks
    (asserts! (> target-option-identifier-value u0) ERROR-OPTION-CONTRACT-NOT-FOUND)
    (asserts! (<= target-option-identifier-value MAXIMUM-OPTION-IDENTIFIER-VALUE) ERROR-OPTION-CONTRACT-NOT-FOUND)
    
    ;; Exercise authorization and state validation
    (asserts! (is-eq tx-sender (get current-option-holder-principal option-contract-data-record)) ERROR-UNAUTHORIZED-ACCESS-DENIED)
    (asserts! (not (get option-has-been-exercised-flag option-contract-data-record)) ERROR-OPTION-ALREADY-EXERCISED)
    (asserts! (not (check-if-option-contract-expired (get expiration-block-height-number option-contract-data-record))) ERROR-OPTION-CONTRACT-EXPIRED)
    
    ;; Execute option settlement based on option type
    (if (is-eq contract-option-type-identifier CALL-OPTION-TYPE-IDENTIFIER)
      ;; Call option exercise: holder pays strike price, receives underlying assets
      (begin
        (asserts! (>= (get-account-asset-balance-amount tx-sender underlying-asset-address-principal) (* contract-strike-price-amount underlying-quantity-amount)) ERROR-INSUFFICIENT-BALANCE-AMOUNT)
        (try! (decrease-account-balance-amount tx-sender underlying-asset-address-principal (* contract-strike-price-amount underlying-quantity-amount)))
        (increase-account-balance-amount original-creator-address-principal underlying-asset-address-principal (* contract-strike-price-amount underlying-quantity-amount))
        (increase-account-balance-amount tx-sender underlying-asset-address-principal underlying-quantity-amount)
      )
      ;; Put option exercise: holder provides underlying assets, receives strike price payment
      (begin
        (asserts! (>= (get-account-asset-balance-amount tx-sender underlying-asset-address-principal) underlying-quantity-amount) ERROR-INSUFFICIENT-BALANCE-AMOUNT)
        (try! (decrease-account-balance-amount tx-sender underlying-asset-address-principal underlying-quantity-amount))
        (increase-account-balance-amount original-creator-address-principal underlying-asset-address-principal underlying-quantity-amount)
        (increase-account-balance-amount tx-sender underlying-asset-address-principal (* contract-strike-price-amount underlying-quantity-amount))
      )
    )
    
    ;; Mark option contract as exercised to prevent re-exercise
    (map-set option-contracts-registry
      { option-contract-identifier: target-option-identifier-value }
      (merge option-contract-data-record { option-has-been-exercised-flag: true })
    )
    
    (ok true)
  )
)

;; Reclaim collateral from expired unexercised option contracts
(define-public (reclaim-expired-option-collateral-amount (expired-option-identifier-value uint))
  (let 
    (
      (option-contract-data-record (unwrap! (map-get? option-contracts-registry { option-contract-identifier: expired-option-identifier-value }) ERROR-OPTION-CONTRACT-NOT-FOUND))
      (underlying-quantity-amount (get underlying-asset-quantity-amount option-contract-data-record))
      (contract-strike-price-amount (get exercise-strike-price-amount option-contract-data-record))
      (contract-option-type-identifier (get financial-option-type-identifier option-contract-data-record))
      (underlying-asset-address-principal (get underlying-asset-contract-address option-contract-data-record))
      (locked-collateral-amount-value (if (is-eq contract-option-type-identifier CALL-OPTION-TYPE-IDENTIFIER) 
                                        underlying-quantity-amount 
                                        (* contract-strike-price-amount underlying-quantity-amount)))
    )
    ;; Input validation checks
    (asserts! (> expired-option-identifier-value u0) ERROR-OPTION-CONTRACT-NOT-FOUND)
    (asserts! (<= expired-option-identifier-value MAXIMUM-OPTION-IDENTIFIER-VALUE) ERROR-OPTION-CONTRACT-NOT-FOUND)
    
    ;; Validation for collateral reclaim eligibility
    (asserts! (is-eq tx-sender (get option-creator-principal option-contract-data-record)) ERROR-UNAUTHORIZED-ACCESS-DENIED)
    (asserts! (not (get option-has-been-exercised-flag option-contract-data-record)) ERROR-OPTION-ALREADY-EXERCISED)
    (asserts! (check-if-option-contract-expired (get expiration-block-height-number option-contract-data-record)) ERROR-OPTION-CONTRACT-NOT-EXPIRED)
    
    ;; Return locked collateral to original creator
    (increase-account-balance-amount tx-sender underlying-asset-address-principal locked-collateral-amount-value)
    
    ;; Mark option as exercised to prevent double claiming
    (map-set option-contracts-registry
      { option-contract-identifier: expired-option-identifier-value }
      (merge option-contract-data-record { option-has-been-exercised-flag: true })
    )
    
    (ok true)
  )
)

;; PUBLIC FUNCTIONS - ASSET MANAGEMENT
;; Deposit assets into the trading platform
(define-public (deposit-assets-to-trading-platform (target-asset-contract-address-principal principal) (deposit-amount-value uint))
  (begin
    ;; Input validation checks
    (asserts! (> deposit-amount-value u0) ERROR-INVALID-AMOUNT-PROVIDED)
    (asserts! (<= deposit-amount-value MAXIMUM-AMOUNT-VALUE) ERROR-INVALID-AMOUNT-PROVIDED)
    (asserts! (is-valid-asset-contract-address target-asset-contract-address-principal) ERROR-INVALID-ASSET-CONTRACT-ADDRESS)
    
    ;; Note: In production, this would integrate with actual token transfer protocols
    ;; For this implementation, we directly credit the user's balance
    (increase-account-balance-amount tx-sender target-asset-contract-address-principal deposit-amount-value)
    (ok true)
  )
)

;; Withdraw assets from the trading platform
(define-public (withdraw-assets-from-trading-platform (target-asset-contract-address-principal principal) (withdrawal-amount-value uint))
  (begin
    ;; Input validation checks
    (asserts! (> withdrawal-amount-value u0) ERROR-INVALID-AMOUNT-PROVIDED)
    (asserts! (<= withdrawal-amount-value MAXIMUM-AMOUNT-VALUE) ERROR-INVALID-AMOUNT-PROVIDED)
    (asserts! (is-valid-asset-contract-address target-asset-contract-address-principal) ERROR-INVALID-ASSET-CONTRACT-ADDRESS)
    
    (try! (decrease-account-balance-amount tx-sender target-asset-contract-address-principal withdrawal-amount-value))
    ;; Note: In production, this would execute actual token transfer to user's wallet
    (ok true)
  )
)

;; ADMINISTRATIVE FUNCTIONS - Platform Management
;; Update platform trading fee (admin only operation)
(define-public (update-platform-trading-fee-basis-points (new-fee-basis-points-value uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER-ADDRESS) ERROR-OWNER-ONLY-OPERATION)
    (asserts! (<= new-fee-basis-points-value MAXIMUM-FEE-BASIS-POINTS-ALLOWED) ERROR-INVALID-AMOUNT-PROVIDED)
    (var-set platform-trading-fee-basis-points new-fee-basis-points-value)
    (ok true)
  )
)

;; READ-ONLY QUERY FUNCTIONS - Data Retrieval
;; Retrieve complete option contract details by identifier
(define-read-only (get-option-contract-details-by-identifier (query-option-identifier-value uint))
  (map-get? option-contracts-registry { option-contract-identifier: query-option-identifier-value })
)

;; Query user's asset balance for specific asset contract
(define-read-only (get-user-asset-balance-by-contract (query-user-address-principal principal) (query-asset-contract-address-principal principal))
  (get-account-asset-balance-amount query-user-address-principal query-asset-contract-address-principal)
)

;; Retrieve user's complete owned options portfolio
(define-read-only (get-user-options-portfolio-details (query-user-address-principal principal))
  (map-get? account-owned-options-portfolio { account-address-principal: query-user-address-principal })
)

;; Get current option identifier counter value
(define-read-only (get-current-option-identifier-counter-value)
  (var-get next-option-contract-identifier)
)

;; Query current platform trading fee in basis points
(define-read-only (get-current-platform-trading-fee-rate)
  (var-get platform-trading-fee-basis-points)
)

;; Check if specific option contract has expired
(define-read-only (check-option-contract-expiration-status (query-option-identifier-value uint))
  (match (map-get? option-contracts-registry { option-contract-identifier: query-option-identifier-value })
    option-data-record (check-if-option-contract-expired (get expiration-block-height-number option-data-record))
    false
  )
)

;; Verify if option contract is eligible for exercise
(define-read-only (verify-option-contract-exercise-eligibility (query-option-identifier-value uint))
  (match (map-get? option-contracts-registry { option-contract-identifier: query-option-identifier-value })
    option-data-record 
      (and 
        (not (get option-has-been-exercised-flag option-data-record))
        (not (check-if-option-contract-expired (get expiration-block-height-number option-data-record)))
      )
    false
  )
)