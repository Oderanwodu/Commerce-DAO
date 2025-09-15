;; Decentralized Commerce Marketplace (DCM) Smart Contract
;; A community-governed marketplace where stakeholders collectively manage
;; product listings, order fulfillment, treasury funds, and platform governance
;; through decentralized autonomous organization (DAO) mechanisms

;; ERROR CONSTANTS
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-RESOURCE-NOT-FOUND (err u101))
(define-constant ERR-RESOURCE-ALREADY-EXISTS (err u102))
(define-constant ERR-INSUFFICIENT-TREASURY-FUNDS (err u103))
(define-constant ERR-INVALID-AMOUNT-PROVIDED (err u104))
(define-constant ERR-INVALID-PROPOSAL-DATA (err u105))
(define-constant ERR-VOTING-PERIOD-EXPIRED (err u106))
(define-constant ERR-VOTING-STILL-ACTIVE (err u107))
(define-constant ERR-MEMBER-ALREADY-VOTED (err u108))
(define-constant ERR-INSUFFICIENT-MEMBER-STAKE (err u109))
(define-constant ERR-PRODUCT-NOT-AVAILABLE (err u110))
(define-constant ERR-INVALID-ORDER-STATUS (err u111))
(define-constant ERR-MINIMUM-STAKE-REQUIRED (err u112))
(define-constant ERR-INVALID-PROPOSAL-CATEGORY (err u113))
(define-constant ERR-INVALID-RECIPIENT (err u114))

;; CONFIGURATION CONSTANTS
(define-constant contract-deployer tx-sender)
(define-constant marketplace-commission-rate u100) ;; 1% commission (1/100)
(define-constant default-minimum-membership-stake u1000000) ;; 1 STX minimum stake
(define-constant default-governance-voting-duration u144) ;; ~1 day in blocks
(define-constant maximum-product-name-length u50)
(define-constant maximum-description-length u200)
(define-constant maximum-proposal-title-length u50)
(define-constant maximum-treasury-request u10000000000) ;; 10,000 STX maximum request

;; Valid proposal categories
(define-constant VALID-CATEGORY-TREASURY "treasury-allocation")
(define-constant VALID-CATEGORY-PARAMETER "parameter-update")
(define-constant VALID-CATEGORY-MEMBER "member-action")

;; STATE VARIABLES
(define-data-var current-product-identifier uint u1)
(define-data-var current-order-identifier uint u1)
(define-data-var current-proposal-identifier uint u1)
(define-data-var marketplace-treasury-balance uint u0)
(define-data-var required-membership-stake uint default-minimum-membership-stake)
(define-data-var governance-proposal-duration uint default-governance-voting-duration)

;; DATA STRUCTURES
;; Member registry with stake tracking
(define-map marketplace-members principal uint)

;; Product catalog with comprehensive details
(define-map product-catalog uint {
    product-owner: principal,
    product-name: (string-ascii 50),
    product-description: (string-ascii 200),
    unit-price: uint,
    available-quantity: uint,
    is-active-listing: bool,
    creation-block-height: uint
})

;; Order management system
(define-map marketplace-orders uint {
    purchasing-member: principal,
    referenced-product-id: uint,
    ordered-quantity: uint,
    total-order-value: uint,
    current-order-status: (string-ascii 20), ;; "pending", "fulfilled", "cancelled"
    order-creation-block: uint
})

;; Governance proposal system
(define-map governance-proposals uint {
    proposal-creator: principal,
    proposal-title: (string-ascii 50),
    proposal-description: (string-ascii 200),
    proposal-category: (string-ascii 20), ;; "treasury-allocation", "parameter-update", "member-action"
    target-recipient: (optional principal),
    requested-amount: uint,
    supporting-votes: uint,
    opposing-votes: uint,
    voting-deadline-block: uint,
    is-proposal-executed: bool
})

;; Vote tracking to prevent double voting
(define-map member-voting-records {proposal-id: uint, voting-member: principal} bool)

;; VALIDATION HELPER FUNCTIONS
(define-private (is-valid-proposal-category (category (string-ascii 20)))
    (or (is-eq category VALID-CATEGORY-TREASURY)
        (or (is-eq category VALID-CATEGORY-PARAMETER)
            (is-eq category VALID-CATEGORY-MEMBER)))
)

(define-private (validate-treasury-request (category (string-ascii 20)) (amount uint) (recipient (optional principal)))
    (if (is-eq category VALID-CATEGORY-TREASURY)
        (and 
            (> amount u0)
            (<= amount maximum-treasury-request)
            (is-some recipient)
        )
        true ;; Non-treasury proposals don't need these validations
    )
)

;; MEMBERSHIP MANAGEMENT FUNCTIONS
(define-public (register-marketplace-membership (stake-contribution uint))
    (let (
        (existing-member-stake (default-to u0 (map-get? marketplace-members tx-sender)))
        (total-new-stake (+ existing-member-stake stake-contribution))
    )
        (asserts! (>= stake-contribution (var-get required-membership-stake)) ERR-MINIMUM-STAKE-REQUIRED)
        (asserts! (> stake-contribution u0) ERR-INVALID-AMOUNT-PROVIDED)
        
        (try! (stx-transfer? stake-contribution tx-sender (as-contract tx-sender)))
        (var-set marketplace-treasury-balance (+ (var-get marketplace-treasury-balance) stake-contribution))
        (map-set marketplace-members tx-sender total-new-stake)
        (ok total-new-stake)
    )
)

(define-public (withdraw-membership-stake)
    (let (
        (member-current-stake (unwrap! (map-get? marketplace-members tx-sender) ERR-RESOURCE-NOT-FOUND))
    )
        (asserts! (> member-current-stake u0) ERR-INSUFFICIENT-MEMBER-STAKE)
        
        (try! (as-contract (stx-transfer? member-current-stake tx-sender tx-sender)))
        (var-set marketplace-treasury-balance (- (var-get marketplace-treasury-balance) member-current-stake))
        (map-delete marketplace-members tx-sender)
        (ok member-current-stake)
    )
)

;; PRODUCT MANAGEMENT FUNCTIONS
(define-public (create-product-listing 
    (product-name (string-ascii 50)) 
    (product-description (string-ascii 200)) 
    (unit-price uint) 
    (available-quantity uint))
    (let (
        (new-product-id (var-get current-product-identifier))
        (member-stake-amount (default-to u0 (map-get? marketplace-members tx-sender)))
    )
        (asserts! (>= member-stake-amount (var-get required-membership-stake)) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (> unit-price u0) ERR-INVALID-AMOUNT-PROVIDED)
        (asserts! (> available-quantity u0) ERR-INVALID-AMOUNT-PROVIDED)
        (asserts! (> (len product-name) u0) ERR-INVALID-PROPOSAL-DATA)
        (asserts! (<= (len product-name) maximum-product-name-length) ERR-INVALID-PROPOSAL-DATA)
        (asserts! (<= (len product-description) maximum-description-length) ERR-INVALID-PROPOSAL-DATA)
        
        (map-set product-catalog new-product-id {
            product-owner: tx-sender,
            product-name: product-name,
            product-description: product-description,
            unit-price: unit-price,
            available-quantity: available-quantity,
            is-active-listing: true,
            creation-block-height: stacks-block-height
        })
        
        (var-set current-product-identifier (+ new-product-id u1))
        (ok new-product-id)
    )
)

(define-public (modify-existing-product 
    (product-id uint) 
    (updated-product-name (string-ascii 50)) 
    (updated-description (string-ascii 200)) 
    (new-unit-price uint) 
    (new-available-quantity uint))
    (let (
        (existing-product-data (unwrap! (map-get? product-catalog product-id) ERR-RESOURCE-NOT-FOUND))
    )
        (asserts! (is-eq (get product-owner existing-product-data) tx-sender) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (> new-unit-price u0) ERR-INVALID-AMOUNT-PROVIDED)
        (asserts! (> (len updated-product-name) u0) ERR-INVALID-PROPOSAL-DATA)
        (asserts! (<= (len updated-product-name) maximum-product-name-length) ERR-INVALID-PROPOSAL-DATA)
        (asserts! (<= (len updated-description) maximum-description-length) ERR-INVALID-PROPOSAL-DATA)
        
        (map-set product-catalog product-id (merge existing-product-data {
            product-name: updated-product-name,
            product-description: updated-description,
            unit-price: new-unit-price,
            available-quantity: new-available-quantity
        }))
        (ok true)
    )
)

(define-public (toggle-product-availability (product-id uint) (active-status bool))
    (let (
        (existing-product-data (unwrap! (map-get? product-catalog product-id) ERR-RESOURCE-NOT-FOUND))
    )
        (asserts! (is-eq (get product-owner existing-product-data) tx-sender) ERR-UNAUTHORIZED-ACCESS)
        
        (map-set product-catalog product-id (merge existing-product-data { 
            is-active-listing: active-status 
        }))
        (ok active-status)
    )
)

;; ORDER PROCESSING FUNCTIONS
(define-public (submit-purchase-order (target-product-id uint) (desired-quantity uint))
    (let (
        (target-product-data (unwrap! (map-get? product-catalog target-product-id) ERR-RESOURCE-NOT-FOUND))
        (calculated-total-price (* (get unit-price target-product-data) desired-quantity))
        (new-order-id (var-get current-order-identifier))
    )
        (asserts! (get is-active-listing target-product-data) ERR-PRODUCT-NOT-AVAILABLE)
        (asserts! (>= (get available-quantity target-product-data) desired-quantity) ERR-PRODUCT-NOT-AVAILABLE)
        (asserts! (> desired-quantity u0) ERR-INVALID-AMOUNT-PROVIDED)
        
        ;; Escrow payment to contract
        (try! (stx-transfer? calculated-total-price tx-sender (as-contract tx-sender)))
        
        ;; Register new order
        (map-set marketplace-orders new-order-id {
            purchasing-member: tx-sender,
            referenced-product-id: target-product-id,
            ordered-quantity: desired-quantity,
            total-order-value: calculated-total-price,
            current-order-status: "pending",
            order-creation-block: stacks-block-height
        })
        
        ;; Update product inventory
        (map-set product-catalog target-product-id (merge target-product-data {
            available-quantity: (- (get available-quantity target-product-data) desired-quantity)
        }))
        
        (var-set current-order-identifier (+ new-order-id u1))
        (ok new-order-id)
    )
)

(define-public (complete-order-fulfillment (order-id uint))
    (let (
        (target-order-data (unwrap! (map-get? marketplace-orders order-id) ERR-RESOURCE-NOT-FOUND))
        (related-product-data (unwrap! (map-get? product-catalog (get referenced-product-id target-order-data)) ERR-RESOURCE-NOT-FOUND))
    )
        (asserts! (is-eq (get product-owner related-product-data) tx-sender) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (is-eq (get current-order-status target-order-data) "pending") ERR-INVALID-ORDER-STATUS)
        
        ;; Calculate commission and seller payment
        (let (
            (marketplace-commission (/ (get total-order-value target-order-data) marketplace-commission-rate))
            (seller-payment-amount (- (get total-order-value target-order-data) marketplace-commission))
        )
            ;; Transfer payment to seller
            (try! (as-contract (stx-transfer? seller-payment-amount tx-sender (get product-owner related-product-data))))
            
            ;; Add commission to treasury
            (var-set marketplace-treasury-balance (+ (var-get marketplace-treasury-balance) marketplace-commission))
        )
        
        ;; Update order status
        (map-set marketplace-orders order-id (merge target-order-data { 
            current-order-status: "fulfilled" 
        }))
        (ok true)
    )
)

(define-public (cancel-pending-order (order-id uint))
    (let (
        (target-order-data (unwrap! (map-get? marketplace-orders order-id) ERR-RESOURCE-NOT-FOUND))
        (related-product-data (unwrap! (map-get? product-catalog (get referenced-product-id target-order-data)) ERR-RESOURCE-NOT-FOUND))
    )
        (asserts! (is-eq (get purchasing-member target-order-data) tx-sender) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (is-eq (get current-order-status target-order-data) "pending") ERR-INVALID-ORDER-STATUS)
        
        ;; Refund customer payment
        (try! (as-contract (stx-transfer? (get total-order-value target-order-data) tx-sender (get purchasing-member target-order-data))))
        
        ;; Restore product inventory
        (map-set product-catalog (get referenced-product-id target-order-data) (merge related-product-data {
            available-quantity: (+ (get available-quantity related-product-data) (get ordered-quantity target-order-data))
        }))
        
        ;; Update order status
        (map-set marketplace-orders order-id (merge target-order-data { 
            current-order-status: "cancelled" 
        }))
        (ok true)
    )
)

;; GOVERNANCE & PROPOSAL FUNCTIONS
(define-public (submit-governance-proposal 
    (proposal-title (string-ascii 50)) 
    (proposal-description (string-ascii 200)) 
    (proposal-category (string-ascii 20)) 
    (target-recipient (optional principal)) 
    (requested-amount uint))
    (let (
        (new-proposal-id (var-get current-proposal-identifier))
        (member-stake-amount (default-to u0 (map-get? marketplace-members tx-sender)))
    )
        ;; Validate member access
        (asserts! (>= member-stake-amount (var-get required-membership-stake)) ERR-UNAUTHORIZED-ACCESS)
        
        ;; Validate basic proposal data
        (asserts! (> (len proposal-title) u0) ERR-INVALID-PROPOSAL-DATA)
        (asserts! (<= (len proposal-title) maximum-proposal-title-length) ERR-INVALID-PROPOSAL-DATA)
        (asserts! (<= (len proposal-description) maximum-description-length) ERR-INVALID-PROPOSAL-DATA)
        
        ;; Validate proposal category
        (asserts! (is-valid-proposal-category proposal-category) ERR-INVALID-PROPOSAL-CATEGORY)
        
        ;; Validate treasury-specific requirements
        (asserts! (validate-treasury-request proposal-category requested-amount target-recipient) ERR-INVALID-PROPOSAL-DATA)
        
        ;; For treasury allocations, ensure recipient is valid
        (if (is-eq proposal-category VALID-CATEGORY-TREASURY)
            (asserts! (is-some target-recipient) ERR-INVALID-RECIPIENT)
            true
        )
        
        (map-set governance-proposals new-proposal-id {
            proposal-creator: tx-sender,
            proposal-title: proposal-title,
            proposal-description: proposal-description,
            proposal-category: proposal-category,
            target-recipient: target-recipient,
            requested-amount: requested-amount,
            supporting-votes: u0,
            opposing-votes: u0,
            voting-deadline-block: (+ stacks-block-height (var-get governance-proposal-duration)),
            is-proposal-executed: false
        })
        
        (var-set current-proposal-identifier (+ new-proposal-id u1))
        (ok new-proposal-id)
    )
)

(define-public (cast-governance-vote (proposal-id uint) (vote-in-favor bool))
    (let (
        (target-proposal-data (unwrap! (map-get? governance-proposals proposal-id) ERR-RESOURCE-NOT-FOUND))
        (voter-stake-weight (unwrap! (map-get? marketplace-members tx-sender) ERR-UNAUTHORIZED-ACCESS))
        (vote-record-key {proposal-id: proposal-id, voting-member: tx-sender})
    )
        (asserts! (<= stacks-block-height (get voting-deadline-block target-proposal-data)) ERR-VOTING-PERIOD-EXPIRED)
        (asserts! (is-none (map-get? member-voting-records vote-record-key)) ERR-MEMBER-ALREADY-VOTED)
        
        ;; Record vote to prevent double voting
        (map-set member-voting-records vote-record-key true)
        
        ;; Update vote tallies with stake-weighted voting
        (if vote-in-favor
            (map-set governance-proposals proposal-id (merge target-proposal-data {
                supporting-votes: (+ (get supporting-votes target-proposal-data) voter-stake-weight)
            }))
            (map-set governance-proposals proposal-id (merge target-proposal-data {
                opposing-votes: (+ (get opposing-votes target-proposal-data) voter-stake-weight)
            }))
        )
        (ok vote-in-favor)
    )
)

(define-public (execute-approved-proposal (proposal-id uint))
    (let (
        (target-proposal-data (unwrap! (map-get? governance-proposals proposal-id) ERR-RESOURCE-NOT-FOUND))
    )
        (asserts! (> stacks-block-height (get voting-deadline-block target-proposal-data)) ERR-VOTING-STILL-ACTIVE)
        (asserts! (not (get is-proposal-executed target-proposal-data)) ERR-RESOURCE-ALREADY-EXISTS)
        (asserts! (> (get supporting-votes target-proposal-data) (get opposing-votes target-proposal-data)) ERR-UNAUTHORIZED-ACCESS)
        
        ;; Execute proposal based on category
        (if (is-eq (get proposal-category target-proposal-data) VALID-CATEGORY-TREASURY)
            (begin
                (asserts! (<= (get requested-amount target-proposal-data) (var-get marketplace-treasury-balance)) ERR-INSUFFICIENT-TREASURY-FUNDS)
                (let ((recipient-address (unwrap! (get target-recipient target-proposal-data) ERR-INVALID-PROPOSAL-DATA)))
                    (try! (as-contract (stx-transfer? (get requested-amount target-proposal-data) tx-sender recipient-address)))
                    (var-set marketplace-treasury-balance (- (var-get marketplace-treasury-balance) (get requested-amount target-proposal-data)))
                )
            )
            ;; Handle other proposal categories as needed
            true
        )
        
        ;; Mark proposal as executed
        (map-set governance-proposals proposal-id (merge target-proposal-data { 
            is-proposal-executed: true 
        }))
        (ok true)
    )
)

;; READ-ONLY QUERY FUNCTIONS
(define-read-only (get-member-stake-info (member-address principal))
    (map-get? marketplace-members member-address)
)

(define-read-only (get-product-details (product-id uint))
    (map-get? product-catalog product-id)
)

(define-read-only (get-order-information (order-id uint))
    (map-get? marketplace-orders order-id)
)

(define-read-only (get-proposal-details (proposal-id uint))
    (map-get? governance-proposals proposal-id)
)

(define-read-only (get-treasury-balance)
    (var-get marketplace-treasury-balance)
)

(define-read-only (get-platform-statistics)
    {
        total-products-created: (- (var-get current-product-identifier) u1),
        total-orders-processed: (- (var-get current-order-identifier) u1),
        total-proposals-submitted: (- (var-get current-proposal-identifier) u1),
        current-treasury-balance: (var-get marketplace-treasury-balance),
        minimum-membership-stake: (var-get required-membership-stake)
    }
)

(define-read-only (check-member-voting-status (proposal-id uint) (member-address principal))
    (is-some (map-get? member-voting-records {proposal-id: proposal-id, voting-member: member-address}))
)

(define-read-only (get-governance-parameters)
    {
        proposal-voting-duration: (var-get governance-proposal-duration),
        marketplace-commission-rate: marketplace-commission-rate,
        required-stake-amount: (var-get required-membership-stake)
    }
)

(define-read-only (get-valid-proposal-categories)
    {
        treasury-allocation: VALID-CATEGORY-TREASURY,
        parameter-update: VALID-CATEGORY-PARAMETER,
        member-action: VALID-CATEGORY-MEMBER
    }
)

;; CONTRACT INITIALIZATION
(begin
    (var-set marketplace-treasury-balance u0)
    (print "Decentralized Commerce Marketplace initialized successfully")
)