;; IP Registry Smart Contract
;; Manages intellectual property assets and ownership on the blockchain

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-INVALID-PARAMETERS (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-INSUFFICIENT-FUNDS (err u402))

;; Registration fee
(define-constant REGISTRATION-FEE u2000000) ;; 2 STX

;; IP Categories
(define-constant CATEGORY-PATENT u1)
(define-constant CATEGORY-TRADEMARK u2)
(define-constant CATEGORY-COPYRIGHT u3)
(define-constant CATEGORY-TRADE-SECRET u4)

;; Data Variables
(define-data-var next-ip-id uint u1)
(define-data-var total-ips uint u0)
(define-data-var total-fees-collected uint u0)

;; Data Maps
(define-map ip-assets uint {
    title: (string-ascii 256),
    description: (string-ascii 1024),
    category: uint,
    owner: principal,
    creator: principal,
    creation-date: uint,
    registration-date: uint,
    expiry-date: (optional uint),
    document-hash: (buff 32),
    metadata-uri: (optional (string-ascii 512)),
    is-active: bool,
    licensing-enabled: bool,
    transfer-count: uint
})

(define-map ip-ownership uint principal)
(define-map owner-assets principal (list 50 uint))
(define-map category-assets uint (list 100 uint))

(define-map ip-transfers uint {
    from: principal,
    to: principal,
    transfer-date: uint,
    transfer-price: uint,
    transfer-reason: (string-ascii 256)
})

(define-map ip-valuations uint {
    appraised-value: uint,
    appraiser: principal,
    appraisal-date: uint,
    valuation-method: (string-ascii 128),
    confidence-score: uint
})

;; Search and discovery
(define-map title-search (string-ascii 256) (list 20 uint))
(define-map creator-search principal (list 50 uint))

;; Private Functions
(define-private (is-contract-owner)
    (is-eq tx-sender CONTRACT-OWNER))

(define-private (is-ip-owner (ip-id uint))
    (is-eq (some tx-sender) (map-get? ip-ownership ip-id)))

(define-private (is-valid-category (category uint))
    (and (>= category u1) (<= category u4)))

(define-private (update-owner-assets (owner principal) (ip-id uint))
    (let ((current-assets (default-to (list) (map-get? owner-assets owner))))
        (begin
            (map-set owner-assets owner 
                (unwrap! (as-max-len? (append current-assets ip-id) u50) (err u500)))
            (ok true))))

(define-private (update-category-assets (category uint) (ip-id uint))
    (let ((current-assets (default-to (list) (map-get? category-assets category))))
        (begin
            (map-set category-assets category 
                (unwrap! (as-max-len? (append current-assets ip-id) u100) (err u500)))
            (ok true))))

;; Read-only Functions
(define-read-only (get-ip-asset (ip-id uint))
    (map-get? ip-assets ip-id))

(define-read-only (get-ip-owner (ip-id uint))
    (map-get? ip-ownership ip-id))

(define-read-only (get-owner-assets (owner principal))
    (default-to (list) (map-get? owner-assets owner)))

(define-read-only (get-category-assets (category uint))
    (default-to (list) (map-get? category-assets category)))

(define-read-only (get-contract-stats)
    {
        total-ips: (var-get total-ips),
        next-ip-id: (var-get next-ip-id),
        total-fees: (var-get total-fees-collected)
    })

(define-read-only (get-ip-transfer-history (ip-id uint))
    (map-get? ip-transfers ip-id))

(define-read-only (get-ip-valuation (ip-id uint))
    (map-get? ip-valuations ip-id))

(define-read-only (search-by-title (title (string-ascii 256)))
    (default-to (list) (map-get? title-search title)))

(define-read-only (search-by-creator (creator principal))
    (default-to (list) (map-get? creator-search creator)))

;; Public Functions
(define-public (register-ip
    (title (string-ascii 256))
    (description (string-ascii 1024))
    (category uint)
    (document-hash (buff 32))
    (metadata-uri (optional (string-ascii 512)))
    (expiry-date (optional uint))
    )
    (let (
        (ip-id (var-get next-ip-id))
    )
    (begin
        ;; Validate parameters
        (asserts! (> (len title) u0) ERR-INVALID-PARAMETERS)
        (asserts! (> (len description) u0) ERR-INVALID-PARAMETERS)
        (asserts! (is-valid-category category) ERR-INVALID-PARAMETERS)
        (asserts! (> (len document-hash) u0) ERR-INVALID-PARAMETERS)
        ;; Check payment
        (asserts! (>= (stx-get-balance tx-sender) REGISTRATION-FEE) ERR-INSUFFICIENT-FUNDS)
        ;; Transfer registration fee
        (try! (stx-transfer? REGISTRATION-FEE tx-sender (as-contract tx-sender)))
        ;; Create IP asset record
        (map-set ip-assets ip-id {
            title: title,
            description: description,
            category: category,
            owner: tx-sender,
            creator: tx-sender,
            creation-date: block-height,
            registration-date: block-height,
            expiry-date: expiry-date,
            document-hash: document-hash,
            metadata-uri: metadata-uri,
            is-active: true,
            licensing-enabled: true,
            transfer-count: u0
        })
        ;; Set ownership
        (map-set ip-ownership ip-id tx-sender)
        ;; Update indices
        (try! (update-owner-assets tx-sender ip-id))
        (try! (update-category-assets category ip-id))
        ;; Update search indices
        (let ((current-titles (default-to (list) (map-get? title-search title))))
            (map-set title-search title 
                (unwrap! (as-max-len? (append current-titles ip-id) u20) ERR-INVALID-PARAMETERS)))
        (let ((current-creator (default-to (list) (map-get? creator-search tx-sender))))
            (map-set creator-search tx-sender 
                (unwrap! (as-max-len? (append current-creator ip-id) u50) ERR-INVALID-PARAMETERS)))
        ;; Update counters
        (var-set next-ip-id (+ ip-id u1))
        (var-set total-ips (+ (var-get total-ips) u1))
        (var-set total-fees-collected (+ (var-get total-fees-collected) REGISTRATION-FEE))
        (ok ip-id))))

(define-public (transfer-ip (ip-id uint) (recipient principal) (transfer-price uint) (reason (string-ascii 256)))
    (match (map-get? ip-assets ip-id)
        ip-data
        (begin
            ;; Verify ownership
            (asserts! (is-ip-owner ip-id) ERR-NOT-AUTHORIZED)
            (asserts! (get is-active ip-data) ERR-INVALID-PARAMETERS)
            ;; Process payment if specified
            (if (> transfer-price u0)
                (try! (stx-transfer? transfer-price recipient tx-sender))
                true)
            ;; Update ownership
            (map-set ip-ownership ip-id recipient)
            ;; Update IP record
            (map-set ip-assets ip-id (merge ip-data {
                owner: recipient,
                transfer-count: (+ (get transfer-count ip-data) u1)
            }))
            ;; Record transfer history
            (map-set ip-transfers ip-id {
                from: tx-sender,
                to: recipient,
                transfer-date: block-height,
                transfer-price: transfer-price,
                transfer-reason: reason
            })
            ;; Update owner assets
            (try! (update-owner-assets recipient ip-id))
            (ok true))
        ERR-NOT-FOUND))

(define-public (set-licensing-status (ip-id uint) (enabled bool))
    (match (map-get? ip-assets ip-id)
        ip-data
        (begin
            (asserts! (is-ip-owner ip-id) ERR-NOT-AUTHORIZED)
            (map-set ip-assets ip-id (merge ip-data {
                licensing-enabled: enabled
            }))
            (ok true))
        ERR-NOT-FOUND))

(define-public (update-metadata (ip-id uint) (new-metadata-uri (string-ascii 512)))
    (match (map-get? ip-assets ip-id)
        ip-data
        (begin
            (asserts! (is-ip-owner ip-id) ERR-NOT-AUTHORIZED)
            (map-set ip-assets ip-id (merge ip-data {
                metadata-uri: (some new-metadata-uri)
            }))
            (ok true))
        ERR-NOT-FOUND))

(define-public (deactivate-ip (ip-id uint))
    (match (map-get? ip-assets ip-id)
        ip-data
        (begin
            (asserts! (is-ip-owner ip-id) ERR-NOT-AUTHORIZED)
            (map-set ip-assets ip-id (merge ip-data {
                is-active: false,
                licensing-enabled: false
            }))
            (ok true))
        ERR-NOT-FOUND))

(define-public (set-ip-valuation 
    (ip-id uint) 
    (appraised-value uint) 
    (valuation-method (string-ascii 128))
    (confidence-score uint)
    )
    (begin
        (asserts! (is-some (map-get? ip-assets ip-id)) ERR-NOT-FOUND)
        (asserts! (<= confidence-score u100) ERR-INVALID-PARAMETERS)
        (map-set ip-valuations ip-id {
            appraised-value: appraised-value,
            appraiser: tx-sender,
            appraisal-date: block-height,
            valuation-method: valuation-method,
            confidence-score: confidence-score
        })
        (ok true)))

;; Administrative Functions
(define-public (withdraw-fees (amount uint))
    (begin
        (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
        (asserts! (<= amount (stx-get-balance (as-contract tx-sender))) ERR-INSUFFICIENT-FUNDS)
        (try! (as-contract (stx-transfer? amount tx-sender CONTRACT-OWNER)))
        (ok true)))

(define-public (emergency-deactivate (ip-id uint) (reason (string-ascii 256)))
    (begin
        (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
        (match (map-get? ip-assets ip-id)
            ip-data
            (begin
                (map-set ip-assets ip-id (merge ip-data {
                    is-active: false,
                    licensing-enabled: false
                }))
                (ok true))
            ERR-NOT-FOUND)))


;; title: ip-registry
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

