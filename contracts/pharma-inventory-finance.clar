;; Pharma Inventory Finance Contract
;; Provide inventory financing to pharmacies against drug stock collateral, track real-time inventory levels,
;; automate repayment schedules, and manage liquidation of expired stock.

;; Constants
(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_INVALID_AMOUNT (err u400))
(define-constant ERR_INSUFFICIENT_COLLATERAL (err u402))
(define-constant ERR_LOAN_ACTIVE (err u403))
(define-constant ERR_LOAN_EXPIRED (err u405))
(define-constant ERR_INSUFFICIENT_BALANCE (err u406))
(define-constant ERR_INVENTORY_EXPIRED (err u407))
(define-constant ERR_INVALID_PHARMACY (err u408))

(define-constant CONTRACT_OWNER tx-sender)
(define-constant MAX_LOAN_RATIO u80) ;; 80% of inventory value
(define-constant INTEREST_RATE u5) ;; 5% annual interest
(define-constant LIQUIDATION_THRESHOLD u90) ;; 90% of loan value

;; Data Variables
(define-data-var next-pharmacy-id uint u1)
(define-data-var next-loan-id uint u1)
(define-data-var next-inventory-id uint u1)
(define-data-var total-loans-issued uint u0)
(define-data-var total-repaid uint u0)

;; Data Maps
(define-map pharmacies uint {
    owner: principal,
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    location: (string-ascii 200),
    active: bool,
    total-inventory-value: uint,
    credit-score: uint,
    registration-block: uint
})

(define-map pharmacy-owners principal uint)

(define-map loans uint {
    pharmacy-id: uint,
    borrower: principal,
    principal-amount: uint,
    interest-amount: uint,
    total-amount: uint,
    collateral-inventory-ids: (list 20 uint),
    issue-block: uint,
    due-block: uint,
    repaid: bool,
    liquidated: bool,
    active: bool
})

(define-map inventory-items uint {
    pharmacy-id: uint,
    drug-name: (string-ascii 100),
    quantity: uint,
    unit-price: uint,
    total-value: uint,
    expiry-block: uint,
    batch-number: (string-ascii 50),
    supplier: (string-ascii 100),
    registered-block: uint,
    pledged-as-collateral: bool,
    loan-id: (optional uint)
})

(define-map loan-payments uint {
    loan-id: uint,
    payment-amount: uint,
    payment-block: uint,
    remaining-balance: uint
})

;; Private Functions
(define-private (calculate-interest (principal uint) (blocks uint))
    (/ (* principal INTEREST_RATE blocks) u52560) ;; Assuming ~52560 blocks per year
)

(define-private (calculate-collateral-value (inventory-ids (list 20 uint)))
    (fold calculate-single-inventory-value inventory-ids u0)
)

(define-private (calculate-single-inventory-value (inventory-id uint) (acc uint))
    (match (map-get? inventory-items inventory-id)
        inventory-item (+ acc (get total-value inventory-item))
        acc
    )
)

(define-private (is-inventory-expired (inventory-id uint))
    (match (map-get? inventory-items inventory-id)
        inventory-item (>= stacks-block-height (get expiry-block inventory-item))
        true
    )
)

(define-private (update-pharmacy-inventory-value (pharmacy-id uint) (value-change int))
    (match (map-get? pharmacies pharmacy-id)
        pharmacy
        (let ((current-value (get total-inventory-value pharmacy))
              (new-value (if (> value-change 0)
                            (+ current-value (to-uint value-change))
                            (if (>= current-value (to-uint (- value-change)))
                                (- current-value (to-uint (- value-change)))
                                u0))))
            (map-set pharmacies pharmacy-id
                (merge pharmacy { total-inventory-value: new-value })))
        false
    )
)

;; Public Functions - Pharmacy Management
(define-public (register-pharmacy (name (string-ascii 100))
                                  (license-number (string-ascii 50))
                                  (location (string-ascii 200)))
    (let ((pharmacy-id (var-get next-pharmacy-id)))
        (map-set pharmacies pharmacy-id {
            owner: tx-sender,
            name: name,
            license-number: license-number,
            location: location,
            active: true,
            total-inventory-value: u0,
            credit-score: u750, ;; Default credit score
            registration-block: stacks-block-height
        })
        (map-set pharmacy-owners tx-sender pharmacy-id)
        (var-set next-pharmacy-id (+ pharmacy-id u1))
        (ok pharmacy-id)
    )
)

(define-public (update-pharmacy-status (pharmacy-id uint) (active bool))
    (match (map-get? pharmacies pharmacy-id)
        pharmacy
        (if (is-eq tx-sender (get owner pharmacy))
            (begin
                (map-set pharmacies pharmacy-id (merge pharmacy { active: active }))
                (ok true))
            ERR_UNAUTHORIZED)
        ERR_NOT_FOUND
    )
)

;; Inventory Management
(define-public (register-inventory (pharmacy-id uint)
                                  (drug-name (string-ascii 100))
                                  (quantity uint)
                                  (unit-price uint)
                                  (expiry-blocks uint)
                                  (batch-number (string-ascii 50))
                                  (supplier (string-ascii 100)))
    (let ((inventory-id (var-get next-inventory-id))
          (total-value (* quantity unit-price))
          (expiry-block (+ stacks-block-height expiry-blocks)))
        (match (map-get? pharmacies pharmacy-id)
            pharmacy
            (if (is-eq tx-sender (get owner pharmacy))
                (begin
                    (map-set inventory-items inventory-id {
                        pharmacy-id: pharmacy-id,
                        drug-name: drug-name,
                        quantity: quantity,
                        unit-price: unit-price,
                        total-value: total-value,
                        expiry-block: expiry-block,
                        batch-number: batch-number,
                        supplier: supplier,
                        registered-block: stacks-block-height,
                        pledged-as-collateral: false,
                        loan-id: none
                    })
                    (update-pharmacy-inventory-value pharmacy-id (to-int total-value))
                    (var-set next-inventory-id (+ inventory-id u1))
                    (ok inventory-id))
                ERR_UNAUTHORIZED)
            ERR_NOT_FOUND
        )
    )
)

(define-public (update-inventory-quantity (inventory-id uint) (new-quantity uint))
    (match (map-get? inventory-items inventory-id)
        inventory-item
        (match (map-get? pharmacies (get pharmacy-id inventory-item))
            pharmacy
            (if (is-eq tx-sender (get owner pharmacy))
                (let ((old-value (get total-value inventory-item))
                      (new-value (* new-quantity (get unit-price inventory-item)))
                      (value-difference (- (to-int new-value) (to-int old-value))))
                    (map-set inventory-items inventory-id
                        (merge inventory-item { 
                            quantity: new-quantity,
                            total-value: new-value 
                        }))
                    (update-pharmacy-inventory-value (get pharmacy-id inventory-item) value-difference)
                    (ok true))
                ERR_UNAUTHORIZED)
            ERR_NOT_FOUND)
        ERR_NOT_FOUND
    )
)

;; Loan Management
(define-public (apply-for-loan (pharmacy-id uint)
                              (requested-amount uint)
                              (collateral-inventory-ids (list 20 uint))
                              (loan-term-blocks uint))
    (match (map-get? pharmacies pharmacy-id)
        pharmacy
        (if (and (is-eq tx-sender (get owner pharmacy))
                 (get active pharmacy))
            (let ((collateral-value (calculate-collateral-value collateral-inventory-ids))
                  (max-loan-amount (/ (* collateral-value MAX_LOAN_RATIO) u100))
                  (interest-amount (calculate-interest requested-amount loan-term-blocks))
                  (total-amount (+ requested-amount interest-amount))
                  (loan-id (var-get next-loan-id)))
                (asserts! (> requested-amount u0) ERR_INVALID_AMOUNT)
                (asserts! (<= requested-amount max-loan-amount) ERR_INSUFFICIENT_COLLATERAL)
                (asserts! (> collateral-value u0) ERR_INSUFFICIENT_COLLATERAL)
                (map-set loans loan-id {
                    pharmacy-id: pharmacy-id,
                    borrower: tx-sender,
                    principal-amount: requested-amount,
                    interest-amount: interest-amount,
                    total-amount: total-amount,
                    collateral-inventory-ids: collateral-inventory-ids,
                    issue-block: stacks-block-height,
                    due-block: (+ stacks-block-height loan-term-blocks),
                    repaid: false,
                    liquidated: false,
                    active: true
                })
                (var-set next-loan-id (+ loan-id u1))
                (var-set total-loans-issued (+ (var-get total-loans-issued) requested-amount))
                ;; Mark collateral inventory as pledged (simplified for clarity)
                (var-set next-loan-id loan-id)
                (ok loan-id))
            ERR_UNAUTHORIZED)
        ERR_NOT_FOUND
    )
)

(define-public (repay-loan (loan-id uint) (payment-amount uint))
    (match (map-get? loans loan-id)
        loan
        (if (and (is-eq tx-sender (get borrower loan))
                 (get active loan)
                 (not (get repaid loan)))
            (let ((remaining-balance (- (get total-amount loan) payment-amount)))
                (asserts! (> payment-amount u0) ERR_INVALID_AMOUNT)
                (asserts! (<= payment-amount (get total-amount loan)) ERR_INVALID_AMOUNT)
                (if (is-eq remaining-balance u0)
                    ;; Full repayment
                    (begin
                        (map-set loans loan-id (merge loan { repaid: true, active: false }))
                        (var-set total-repaid (+ (var-get total-repaid) payment-amount))
                        ;; Release collateral (simplified for clarity)
                        true
                        (ok { repaid: true, remaining: u0 }))
                    ;; Partial payment
                    (begin
                        (map-set loans loan-id (merge loan { total-amount: remaining-balance }))
                        (var-set total-repaid (+ (var-get total-repaid) payment-amount))
                        (ok { repaid: false, remaining: remaining-balance }))))
            ERR_UNAUTHORIZED)
        ERR_NOT_FOUND
    )
)

(define-public (liquidate-loan (loan-id uint))
    (match (map-get? loans loan-id)
        loan
        (if (and (get active loan)
                 (not (get repaid loan))
                 (>= stacks-block-height (get due-block loan)))
            (begin
                (map-set loans loan-id (merge loan { liquidated: true, active: false }))
                ;; Mark inventory as liquidated (ownership transfer logic would go here)
                true
                (ok true))
            ERR_LOAN_ACTIVE)
        ERR_NOT_FOUND
    )
)

;; Read-only functions
(define-read-only (get-pharmacy-info (pharmacy-id uint))
    (map-get? pharmacies pharmacy-id)
)

(define-read-only (get-pharmacy-by-owner (owner principal))
    (map-get? pharmacy-owners owner)
)

(define-read-only (get-loan-info (loan-id uint))
    (map-get? loans loan-id)
)

(define-read-only (get-inventory-info (inventory-id uint))
    (map-get? inventory-items inventory-id)
)

(define-read-only (get-contract-stats)
    {
        total-loans-issued: (var-get total-loans-issued),
        total-repaid: (var-get total-repaid),
        next-pharmacy-id: (var-get next-pharmacy-id),
        next-loan-id: (var-get next-loan-id),
        next-inventory-id: (var-get next-inventory-id)
    }
)

(define-read-only (calculate-loan-eligibility (pharmacy-id uint) (inventory-ids (list 20 uint)))
    (let ((collateral-value (calculate-collateral-value inventory-ids))
          (max-loan (/ (* collateral-value MAX_LOAN_RATIO) u100)))
        { collateral-value: collateral-value, max-loan-amount: max-loan }
    )
)

