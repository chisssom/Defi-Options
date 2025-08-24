;; Decentralized Options Trading Platform Smart Contract
;; This contract enables users to create, trade, and exercise financial options

;; CONSTANTS AND ERROR DEFINITIONS
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-OPTION-NOT-FOUND (err u101))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-OPTION-EXPIRED (err u104))
(define-constant ERR-OPTION-NOT-EXPIRED (err u105))
(define-constant ERR-INSUFFICIENT-BALANCE (err u106))
(define-constant ERR-OPTION-ALREADY-EXERCISED (err u107))
(define-constant ERR-INVALID-STRIKE-PRICE (err u108))
(define-constant ERR-INVALID-EXPIRY-DATE (err u109))
(define-constant ERR-OPTION-NOT-EXERCISABLE (err u110))
(define-constant ERR-USER-OPTIONS-LIST-FULL (err u111))
(define-constant ERR-INVALID-ASSET-CONTRACT (err u112))
(define-constant ERR-INVALID-OPTION-TYPE (err u113))

;; Option Type Constants
(define-constant CALL-OPTION-TYPE u1)
(define-constant PUT-OPTION-TYPE u2)

;; Maximum values for validation
(define-constant MAX-OPTION-ID u999999999)
(define-constant MAX-AMOUNT u340282366920938463463374607431768211455) ;; max uint
(define-constant MIN-STRIKE-PRICE u1)
(define-constant MAX-FEE-BASIS-POINTS u1000) ;; 10%

;; DATA VARIABLES
(define-data-var next-option-identifier uint u0)
(define-data-var trading-platform-fee-basis-points uint u100) ;; 1% fee (100 basis points)

;; DATA MAPS
;; Core options data structure
(define-map option-contracts
  { option-contract-id: uint }
  {
    option-creator-address: principal,
    current-option-holder: principal,
    underlying-asset-contract: principal,
    financial-option-type: uint,
    exercise-strike-price: uint,
    option-premium-cost: uint,
    expiration-block-height: uint,
    underlying-asset-amount: uint,
    has-been-exercised: bool,
    creation-block-height: uint
  }
)

;; User asset balances tracking
(define-map user-asset-balances
  { account-holder: principal, asset-contract-address: principal }
  { current-balance-amount: uint }
)

;; User-owned options tracking
(define-map account-owned-options
  { account-address: principal }
  { owned-option-identifiers: (list 1000 uint) }
)

;; PRIVATE HELPER FUNCTIONS
;; Retrieve user's balance for a specific asset
(define-private (get-account-asset-balance (account-address principal) (asset-contract principal))
  (default-to u0 (get current-balance-amount (map-get? user-asset-balances { account-holder: account-address, asset-contract-address: asset-contract })))
)

;; Set user's balance for a specific asset
(define-private (update-account-asset-balance (account-address principal) (asset-contract principal) (new-balance-amount uint))
  (map-set user-asset-balances { account-holder: account-address, asset-contract-address: asset-contract } { current-balance-amount: new-balance-amount })
)

;; Add amount to user's existing balance
(define-private (increase-account-balance (account-address principal) (asset-contract principal) (amount-to-add uint))
  (let ((existing-balance (get-account-asset-balance account-address asset-contract)))
    (update-account-asset-balance account-address asset-contract (+ existing-balance amount-to-add))
  )
)

;; Subtract amount from user's balance with validation
(define-private (decrease-account-balance (account-address principal) (asset-contract principal) (amount-to-subtract uint))
  (let ((existing-balance (get-account-asset-balance account-address asset-contract)))
    (if (>= existing-balance amount-to-subtract)
      (begin
        (update-account-asset-balance account-address asset-contract (- existing-balance amount-to-subtract))
        (ok true)
      )
      ERR-INSUFFICIENT-BALANCE
    )
  )
)

;; Calculate platform trading fee
(define-private (compute-platform-trading-fee (transaction-amount uint))
  (/ (* transaction-amount (var-get trading-platform-fee-basis-points)) u10000)
)

;; Check if option has expired based on current block height
(define-private (check-if-option-expired (option-expiry-block uint))
  (> stacks-block-height option-expiry-block)
)

;; Add option ID to user's owned options list
(define-private (add-option-to-user-portfolio (account-address principal) (new-option-id uint))
  (let ((existing-options (default-to (list) (get owned-option-identifiers (map-get? account-owned-options { account-address: account-address })))))
    (match (as-max-len? (append existing-options new-option-id) u1000)
      updated-options-list (begin
        (map-set account-owned-options 
          { account-address: account-address }
          { owned-option-identifiers: updated-options-list }
        )
        (ok true)
      )
      ERR-USER-OPTIONS-LIST-FULL
    )
  )
)

;; Validate that asset contract is not the zero address
(define-private (is-valid-asset-contract (asset-contract principal))
  (not (is-eq asset-contract 'SP000000000000000000002Q6VF78))
)

;; PUBLIC FUNCTIONS - OPTION CREATION AND TRADING
;; Create a new options contract
(define-public (create-new-option-contract 
  (underlying-asset-contract principal)
  (desired-option-type uint)
  (desired-strike-price uint)
  (required-premium-amount uint)
  (expiration-block-height uint)
  (underlying-asset-quantity uint)
)
  (let 
    (
      (new-option-contract-id (+ (var-get next-option-identifier) u1))
      (required-collateral-amount (if (is-eq desired-option-type CALL-OPTION-TYPE) 
                                    underlying-asset-quantity 
                                    (* desired-strike-price underlying-asset-quantity)))
    )
    ;; Comprehensive input validation
    (asserts! (> underlying-asset-quantity u0) ERR-INVALID-AMOUNT)
    (asserts! (<= underlying-asset-quantity MAX-AMOUNT) ERR-INVALID-AMOUNT)
    (asserts! (>= desired-strike-price MIN-STRIKE-PRICE) ERR-INVALID-STRIKE-PRICE)
    (asserts! (<= desired-strike-price MAX-AMOUNT) ERR-INVALID-STRIKE-PRICE)
    (asserts! (> required-premium-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (<= required-premium-amount MAX-AMOUNT) ERR-INVALID-AMOUNT)
    (asserts! (> expiration-block-height stacks-block-height) ERR-INVALID-EXPIRY-DATE)
    (asserts! (or (is-eq desired-option-type CALL-OPTION-TYPE) (is-eq desired-option-type PUT-OPTION-TYPE)) ERR-INVALID-OPTION-TYPE)
    (asserts! (is-valid-asset-contract underlying-asset-contract) ERR-INVALID-ASSET-CONTRACT)
    
    ;; Verify creator has sufficient collateral
    (asserts! (>= (get-account-asset-balance tx-sender underlying-asset-contract) required-collateral-amount) ERR-INSUFFICIENT-BALANCE)
    
    ;; Lock required collateral
    (try! (decrease-account-balance tx-sender underlying-asset-contract required-collateral-amount))
    
    ;; Create new option contract record
    (map-set option-contracts
      { option-contract-id: new-option-contract-id }
      {
        option-creator-address: tx-sender,
        current-option-holder: tx-sender,
        underlying-asset-contract: underlying-asset-contract,
        financial-option-type: desired-option-type,
        exercise-strike-price: desired-strike-price,
        option-premium-cost: required-premium-amount,
        expiration-block-height: expiration-block-height,
        underlying-asset-amount: underlying-asset-quantity,
        has-been-exercised: false,
        creation-block-height: stacks-block-height
      }
    )
    
    ;; Update option identifier counter
    (var-set next-option-identifier new-option-contract-id)
    
    ;; Add option to creator's portfolio
    (try! (add-option-to-user-portfolio tx-sender new-option-contract-id))
    
    (ok new-option-contract-id)
  )
)

;; Purchase an existing option contract
(define-public (purchase-option-contract (target-option-id uint))
  (let 
    (
      (option-contract-data (unwrap! (map-get? option-contracts { option-contract-id: target-option-id }) ERR-OPTION-NOT-FOUND))
      (premium-payment-amount (get option-premium-cost option-contract-data))
      (option-creator-address (get option-creator-address option-contract-data))
      (platform-fee-amount (compute-platform-trading-fee premium-payment-amount))
      (creator-net-payment (- premium-payment-amount platform-fee-amount))
    )
    ;; Input validation
    (asserts! (> target-option-id u0) ERR-OPTION-NOT-FOUND)
    (asserts! (<= target-option-id MAX-OPTION-ID) ERR-OPTION-NOT-FOUND)
    
    ;; Business logic validation
    (asserts! (not (check-if-option-expired (get expiration-block-height option-contract-data))) ERR-OPTION-EXPIRED)
    (asserts! (is-eq (get current-option-holder option-contract-data) option-creator-address) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (not (is-eq tx-sender option-creator-address)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (>= (get-account-asset-balance tx-sender (get underlying-asset-contract option-contract-data)) premium-payment-amount) ERR-INSUFFICIENT-BALANCE)
    
    ;; Process premium payment (buyer to creator minus platform fee)
    (try! (decrease-account-balance tx-sender (get underlying-asset-contract option-contract-data) premium-payment-amount))
    (increase-account-balance option-creator-address (get underlying-asset-contract option-contract-data) creator-net-payment)
    (increase-account-balance CONTRACT-OWNER (get underlying-asset-contract option-contract-data) platform-fee-amount)
    
    ;; Transfer option ownership to buyer
    (map-set option-contracts
      { option-contract-id: target-option-id }
      (merge option-contract-data { current-option-holder: tx-sender })
    )
    
    ;; Add option to buyer's portfolio
    (try! (add-option-to-user-portfolio tx-sender target-option-id))
    
    (ok true)
  )
)

;; PUBLIC FUNCTIONS - OPTION EXERCISE AND SETTLEMENT
;; Exercise an owned option contract
(define-public (exercise-owned-option (target-option-id uint))
  (let 
    (
      (option-contract-data (unwrap! (map-get? option-contracts { option-contract-id: target-option-id }) ERR-OPTION-NOT-FOUND))
      (contract-strike-price (get exercise-strike-price option-contract-data))
      (underlying-quantity (get underlying-asset-amount option-contract-data))
      (contract-option-type (get financial-option-type option-contract-data))
      (underlying-asset-address (get underlying-asset-contract option-contract-data))
      (original-creator-address (get option-creator-address option-contract-data))
    )
    ;; Input validation
    (asserts! (> target-option-id u0) ERR-OPTION-NOT-FOUND)
    (asserts! (<= target-option-id MAX-OPTION-ID) ERR-OPTION-NOT-FOUND)
    
    ;; Exercise validation
    (asserts! (is-eq tx-sender (get current-option-holder option-contract-data)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (not (get has-been-exercised option-contract-data)) ERR-OPTION-ALREADY-EXERCISED)
    (asserts! (not (check-if-option-expired (get expiration-block-height option-contract-data))) ERR-OPTION-EXPIRED)
    
    ;; Execute option based on type
    (if (is-eq contract-option-type CALL-OPTION-TYPE)
      ;; Call option exercise: holder pays strike price, receives underlying assets
      (begin
        (asserts! (>= (get-account-asset-balance tx-sender underlying-asset-address) (* contract-strike-price underlying-quantity)) ERR-INSUFFICIENT-BALANCE)
        (try! (decrease-account-balance tx-sender underlying-asset-address (* contract-strike-price underlying-quantity)))
        (increase-account-balance original-creator-address underlying-asset-address (* contract-strike-price underlying-quantity))
        (increase-account-balance tx-sender underlying-asset-address underlying-quantity)
      )
      ;; Put option exercise: holder provides underlying assets, receives strike price payment
      (begin
        (asserts! (>= (get-account-asset-balance tx-sender underlying-asset-address) underlying-quantity) ERR-INSUFFICIENT-BALANCE)
        (try! (decrease-account-balance tx-sender underlying-asset-address underlying-quantity))
        (increase-account-balance original-creator-address underlying-asset-address underlying-quantity)
        (increase-account-balance tx-sender underlying-asset-address (* contract-strike-price underlying-quantity))
      )
    )
    
    ;; Mark option contract as exercised
    (map-set option-contracts
      { option-contract-id: target-option-id }
      (merge option-contract-data { has-been-exercised: true })
    )
    
    (ok true)
  )
)

;; Reclaim collateral from expired unexercised options
(define-public (reclaim-expired-option-collateral (expired-option-id uint))
  (let 
    (
      (option-contract-data (unwrap! (map-get? option-contracts { option-contract-id: expired-option-id }) ERR-OPTION-NOT-FOUND))
      (underlying-quantity (get underlying-asset-amount option-contract-data))
      (contract-strike-price (get exercise-strike-price option-contract-data))
      (contract-option-type (get financial-option-type option-contract-data))
      (underlying-asset-address (get underlying-asset-contract option-contract-data))
      (locked-collateral-amount (if (is-eq contract-option-type CALL-OPTION-TYPE) 
                                   underlying-quantity 
                                   (* contract-strike-price underlying-quantity)))
    )
    ;; Input validation
    (asserts! (> expired-option-id u0) ERR-OPTION-NOT-FOUND)
    (asserts! (<= expired-option-id MAX-OPTION-ID) ERR-OPTION-NOT-FOUND)
    
    ;; Validation for collateral reclaim
    (asserts! (is-eq tx-sender (get option-creator-address option-contract-data)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (not (get has-been-exercised option-contract-data)) ERR-OPTION-ALREADY-EXERCISED)
    (asserts! (check-if-option-expired (get expiration-block-height option-contract-data)) ERR-OPTION-NOT-EXPIRED)
    
    ;; Return locked collateral to original creator
    (increase-account-balance tx-sender underlying-asset-address locked-collateral-amount)
    
    ;; Mark option as exercised to prevent double claiming
    (map-set option-contracts
      { option-contract-id: expired-option-id }
      (merge option-contract-data { has-been-exercised: true })
    )
    
    (ok true)
  )
)

;; PUBLIC FUNCTIONS - ASSET MANAGEMENT
;; Deposit assets into the platform
(define-public (deposit-assets-to-platform (target-asset-contract principal) (deposit-amount uint))
  (begin
    ;; Input validation
    (asserts! (> deposit-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (<= deposit-amount MAX-AMOUNT) ERR-INVALID-AMOUNT)
    (asserts! (is-valid-asset-contract target-asset-contract) ERR-INVALID-ASSET-CONTRACT)
    
    ;; Note: In production, this would integrate with actual token transfer
    ;; For this implementation, we directly credit the user's balance
    (increase-account-balance tx-sender target-asset-contract deposit-amount)
    (ok true)
  )
)

;; Withdraw assets from the platform
(define-public (withdraw-assets-from-platform (target-asset-contract principal) (withdrawal-amount uint))
  (begin
    ;; Input validation
    (asserts! (> withdrawal-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (<= withdrawal-amount MAX-AMOUNT) ERR-INVALID-AMOUNT)
    (asserts! (is-valid-asset-contract target-asset-contract) ERR-INVALID-ASSET-CONTRACT)
    
    (try! (decrease-account-balance tx-sender target-asset-contract withdrawal-amount))
    ;; Note: In production, this would execute actual token transfer to user
    (ok true)
  )
)

;; ADMINISTRATIVE FUNCTIONS
;; Update platform trading fee (admin only)
(define-public (update-platform-trading-fee (new-fee-basis-points uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (<= new-fee-basis-points MAX-FEE-BASIS-POINTS) ERR-INVALID-AMOUNT)
    (var-set trading-platform-fee-basis-points new-fee-basis-points)
    (ok true)
  )
)

;; READ-ONLY QUERY FUNCTIONS
;; Retrieve complete option contract details
(define-read-only (get-option-contract-details (query-option-id uint))
  (map-get? option-contracts { option-contract-id: query-option-id })
)

;; Query user's asset balance
(define-read-only (get-user-asset-balance (query-user-address principal) (query-asset-contract principal))
  (get-account-asset-balance query-user-address query-asset-contract)
)

;; Retrieve user's owned options portfolio
(define-read-only (get-user-options-portfolio (query-user-address principal))
  (map-get? account-owned-options { account-address: query-user-address })
)

;; Get current option identifier counter
(define-read-only (get-current-option-identifier-counter)
  (var-get next-option-identifier)
)

;; Query current platform trading fee
(define-read-only (get-current-platform-trading-fee)
  (var-get trading-platform-fee-basis-points)
)

;; Check if specific option has expired
(define-read-only (check-option-expiration-status (query-option-id uint))
  (match (map-get? option-contracts { option-contract-id: query-option-id })
    option-data (check-if-option-expired (get expiration-block-height option-data))
    false
  )
)

;; Verify if option is eligible for exercise
(define-read-only (verify-option-exercise-eligibility (query-option-id uint))
  (match (map-get? option-contracts { option-contract-id: query-option-id })
    option-data 
      (and 
        (not (get has-been-exercised option-data))
        (not (check-if-option-expired (get expiration-block-height option-data)))
      )
    false
  )
)