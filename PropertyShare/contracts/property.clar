;; Real Estate Investment Shares - Property rental income distribution

;; Constants
(define-constant property-manager tx-sender)
(define-constant err-manager-only (err u400))
(define-constant err-insufficient-shares (err u401))
(define-constant err-invalid-investor (err u402))
(define-constant err-no-rental-income (err u403))
(define-constant err-share-transfer-failed (err u404))
(define-constant err-rental-update-failed (err u405))
(define-constant err-share-balance-failed (err u406))
(define-constant err-invalid-share-amount (err u407))
(define-constant err-investor-already-exists (err u408))
(define-constant err-cannot-burn-shares (err u409))
(define-constant err-invalid-property-details (err u410))

;; Data Variables
(define-data-var property-name (string-ascii 32) "PropertyShare")
(define-data-var share-symbol (string-ascii 10) "PROPSH")
(define-data-var share-decimals uint u6)
(define-data-var outstanding-shares uint u0)
(define-data-var rental-income-per-share uint u0)
(define-data-var property-address (string-ascii 100) "")
(define-data-var property-value uint u0)

;; Maps
(define-map investor-shares principal uint)
(define-map rental-income-distributed principal uint)

;; Private Functions
(define-private (is-property-manager)
    (is-eq tx-sender property-manager))

(define-private (validate-investor (investor principal))
    (if (and (is-eq tx-sender investor) (is-some (map-get? investor-shares investor)))
        (ok true)
        err-invalid-investor))

;; Share Management
(define-private (accumulate-shares (investor principal) (shares uint))
    (let ((total-shares (+ (default-to u0 (map-get? investor-shares investor)) shares)))
        (if (map-set investor-shares investor total-shares)
            (ok true)
            err-share-balance-failed)))

(define-private (liquidate-shares (investor principal) (shares uint))
    (let ((current-shares (default-to u0 (map-get? investor-shares investor))))
        (asserts! (>= current-shares shares) err-insufficient-shares)
        (if (map-set investor-shares investor (- current-shares shares))
            (ok true)
            err-share-balance-failed)))

;; Rental Income Functions
(define-private (calculate-unclaimed-rental-income (investor principal))
    (let ((shares (default-to u0 (map-get? investor-shares investor)))
          (distributed (default-to u0 (map-get? rental-income-distributed investor))))
        (- (* shares (var-get rental-income-per-share)) distributed)))

(define-private (update-rental-distribution-record (investor principal))
    (let ((new-distribution (* (default-to u0 (map-get? investor-shares investor)) 
                              (var-get rental-income-per-share))))
        (if (map-set rental-income-distributed investor new-distribution)
            (ok true)
            err-rental-update-failed)))

;; Public Functions
(define-public (trade-shares (shares uint) 
                            (selling-investor principal) 
                            (buying-investor principal) 
                            (transaction-memo (optional (buff 34))))
    (begin
        (asserts! (> shares u0) err-invalid-share-amount)
        (asserts! (is-some (map-get? investor-shares selling-investor)) err-invalid-investor)
        (asserts! (is-some (map-get? investor-shares buying-investor)) err-invalid-investor)
        (try! (validate-investor selling-investor))
        (try! (update-rental-distribution-record selling-investor))
        (try! (update-rental-distribution-record buying-investor))
        (try! (liquidate-shares selling-investor shares))
        (try! (accumulate-shares buying-investor shares))
        (ok true)))

(define-public (allocate-shares (shares uint) (investor principal))
    (begin
        (asserts! (is-property-manager) err-manager-only)
        (asserts! (> shares u0) err-invalid-share-amount)
        (asserts! (is-some (map-get? investor-shares investor)) err-invalid-investor)
        (try! (update-rental-distribution-record investor))
        (var-set outstanding-shares (+ (var-get outstanding-shares) shares))
        (try! (accumulate-shares investor shares))
        (ok true)))

(define-public (distribute-rental-income)
    (let ((income-pool (stx-get-balance tx-sender)))
        (begin
            (asserts! (is-property-manager) err-manager-only)
            (asserts! (> (var-get outstanding-shares) u0) err-share-transfer-failed)
            (var-set rental-income-per-share 
                (+ (var-get rental-income-per-share)
                   (/ (* income-pool u1000000) (var-get outstanding-shares))))
            (try! (stx-transfer? income-pool tx-sender (as-contract tx-sender)))
            (ok true))))

(define-public (withdraw-rental-income)
    (let ((income-amount (calculate-unclaimed-rental-income tx-sender)))
        (begin
            (asserts! (> income-amount u0) err-no-rental-income)
            (try! (update-rental-distribution-record tx-sender))
            (try! (as-contract (stx-transfer? income-amount tx-sender tx-sender)))
            (ok true))))

;; NEW FUNCTION 1: Register new investor
(define-public (register-investor (investor principal))
    (begin
        (asserts! (is-property-manager) err-manager-only)
        (asserts! (is-none (map-get? investor-shares investor)) err-investor-already-exists)
        (map-set investor-shares investor u0)
        (map-set rental-income-distributed investor u0)
        (ok true)))

;; NEW FUNCTION 2: Burn shares (reduce total supply)
(define-public (burn-shares (shares uint) (investor principal))
    (begin
        (asserts! (is-property-manager) err-manager-only)
        (asserts! (> shares u0) err-invalid-share-amount)
        (asserts! (is-some (map-get? investor-shares investor)) err-invalid-investor)
        (asserts! (>= (var-get outstanding-shares) shares) err-cannot-burn-shares)
        (try! (update-rental-distribution-record investor))
        (try! (liquidate-shares investor shares))
        (var-set outstanding-shares (- (var-get outstanding-shares) shares))
        (ok true)))

;; NEW FUNCTION 3: Update property details
(define-public (update-property-details (new-name (string-ascii 32)) 
                                       (new-address (string-ascii 100)) 
                                       (new-value uint))
    (begin
        (asserts! (is-property-manager) err-manager-only)
        (asserts! (> (len new-name) u0) err-invalid-property-details)
        (asserts! (> (len new-address) u0) err-invalid-property-details)
        (asserts! (> new-value u0) err-invalid-property-details)
        (var-set property-name new-name)
        (var-set property-address new-address)
        (var-set property-value new-value)
        (ok true)))

;; Read-only Functions
(define-read-only (get-property-name)
    (ok (var-get property-name)))

(define-read-only (get-share-symbol)
    (ok (var-get share-symbol)))

(define-read-only (get-share-decimals)
    (ok (var-get share-decimals)))

(define-read-only (get-investor-shares (investor principal))
    (ok (default-to u0 (map-get? investor-shares investor))))

(define-read-only (get-outstanding-shares)
    (ok (var-get outstanding-shares)))

(define-read-only (get-unclaimed-rental-income (investor principal))
    (ok (calculate-unclaimed-rental-income investor)))

;; NEW READ-ONLY FUNCTIONS for property details
(define-read-only (get-property-address)
    (ok (var-get property-address)))

(define-read-only (get-property-value)
    (ok (var-get property-value)))
