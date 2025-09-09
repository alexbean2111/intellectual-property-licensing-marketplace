;; License Marketplace Smart Contract
;; Facilitates IP licensing transactions and royalty management

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-INVALID-PARAMETERS (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-INSUFFICIENT-FUNDS (err u402))
(define-constant ERR-LICENSE-EXPIRED (err u410))
(define-constant ERR-LICENSE-INACTIVE (err u411))

;; Platform fees
(define-constant PLATFORM-FEE-PERCENTAGE u5) ;; 5%
(define-constant MIN-LICENSE-FEE u100000) ;; 0.1 STX minimum

;; License types
(define-constant LICENSE-EXCLUSIVE u1)
(define-constant LICENSE-NON-EXCLUSIVE u2)
(define-constant LICENSE-SUBLICENSE u3)

;; Data Variables
(define-data-var next-license-id uint u1)
(define-data-var total-licenses uint u0)
(define-data-var total-revenue uint u0)
(define-data-var platform-earnings uint u0)

;; Data Maps
(define-map licenses uint {
    ip-id: uint,
    licensor: principal,
    licensee: principal,
    license-type: uint,
    license-fee: uint,
    royalty-percentage: uint,
    duration: uint,
    start-block: uint,
    end-block: uint,
    is-active: bool,
    territory: (string-ascii 128),
    usage-rights: (string-ascii 512),
    sublicense-allowed: bool,
    total-royalties-paid: uint
})

(define-map license-offers uint {
    ip-id: uint,
    offeror: principal,
    license-type: uint,
    offered-fee: uint,
    royalty-percentage: uint,
    duration: uint,
    territory: (string-ascii 128),
    usage-rights: (string-ascii 512),
    offer-expiry: uint,
    is-active: bool
})

(define-map royalty-payments uint {
    license-id: uint,
    payer: principal,
    amount: uint,
    payment-block: uint,
    revenue-period: (string-ascii 64),
    description: (string-ascii 256)
})

(define-map license-usage uint {
    license-id: uint,
    usage-count: uint,
    revenue-generated: uint,
    last-usage-block: uint,
    usage-reports: (list 10 (string-ascii 256))
})

;; Marketplace indices
(define-map ip-licenses uint (list 20 uint))
(define-map user-licenses principal (list 50 uint))
(define-map active-offers uint (list 10 uint))

;; Private Functions
(define-private (is-contract-owner)
    (is-eq tx-sender CONTRACT-OWNER))

(define-private (is-valid-license-type (license-type uint))
    (and (>= license-type u1) (<= license-type u3)))

(define-private (calculate-platform-fee (amount uint))
    (/ (* amount PLATFORM-FEE-PERCENTAGE) u100))

(define-private (is-license-valid (license-id uint))
    (match (map-get? licenses license-id)
        license-data
        (and (get is-active license-data)
             (<= block-height (get end-block license-data)))
        false))

(define-private (update-ip-licenses (ip-id uint) (license-id uint))
    (let ((current-licenses (default-to (list) (map-get? ip-licenses ip-id))))
        (begin
            (map-set ip-licenses ip-id 
                (unwrap! (as-max-len? (append current-licenses license-id) u20) (err u500)))
            (ok true))))

(define-private (update-user-licenses (user principal) (license-id uint))
    (let ((current-licenses (default-to (list) (map-get? user-licenses user))))
        (begin
            (map-set user-licenses user 
                (unwrap! (as-max-len? (append current-licenses license-id) u50) (err u500)))
            (ok true))))

;; Read-only Functions
(define-read-only (get-license (license-id uint))
    (map-get? licenses license-id))

(define-read-only (get-license-offer (offer-id uint))
    (map-get? license-offers offer-id))

(define-read-only (get-ip-licenses (ip-id uint))
    (default-to (list) (map-get? ip-licenses ip-id)))

(define-read-only (get-user-licenses (user principal))
    (default-to (list) (map-get? user-licenses user)))

(define-read-only (get-marketplace-stats)
    {
        total-licenses: (var-get total-licenses),
        total-revenue: (var-get total-revenue),
        platform-earnings: (var-get platform-earnings),
        next-license-id: (var-get next-license-id)
    })

(define-read-only (get-royalty-payment (payment-id uint))
    (map-get? royalty-payments payment-id))

(define-read-only (get-license-usage (license-id uint))
    (map-get? license-usage license-id))

(define-read-only (calculate-licensing-cost (base-fee uint))
    {
        base-fee: base-fee,
        platform-fee: (calculate-platform-fee base-fee),
        total-cost: (+ base-fee (calculate-platform-fee base-fee))
    })

;; Public Functions
(define-public (create-license-offer
    (ip-id uint)
    (license-type uint)
    (offered-fee uint)
    (royalty-percentage uint)
    (duration uint)
    (territory (string-ascii 128))
    (usage-rights (string-ascii 512))
    (offer-expiry uint)
    )
    (let (
        (offer-id (var-get next-license-id))
    )
    (begin
        ;; Validate parameters
        (asserts! (> ip-id u0) ERR-INVALID-PARAMETERS)
        (asserts! (is-valid-license-type license-type) ERR-INVALID-PARAMETERS)
        (asserts! (>= offered-fee MIN-LICENSE-FEE) ERR-INVALID-PARAMETERS)
        (asserts! (<= royalty-percentage u100) ERR-INVALID-PARAMETERS)
        (asserts! (> duration u0) ERR-INVALID-PARAMETERS)
        (asserts! (> offer-expiry block-height) ERR-INVALID-PARAMETERS)
        ;; Create offer
        (map-set license-offers offer-id {
            ip-id: ip-id,
            offeror: tx-sender,
            license-type: license-type,
            offered-fee: offered-fee,
            royalty-percentage: royalty-percentage,
            duration: duration,
            territory: territory,
            usage-rights: usage-rights,
            offer-expiry: offer-expiry,
            is-active: true
        })
        ;; Update indices
        (let ((current-offers (default-to (list) (map-get? active-offers ip-id))))
            (map-set active-offers ip-id 
                (unwrap! (as-max-len? (append current-offers offer-id) u10) ERR-INVALID-PARAMETERS)))
        (var-set next-license-id (+ offer-id u1))
        (ok offer-id))))

(define-public (accept-license-offer (offer-id uint))
    (match (map-get? license-offers offer-id)
        offer-data
        (let (
            (license-id (var-get next-license-id))
            (total-cost (+ (get offered-fee offer-data) 
                          (calculate-platform-fee (get offered-fee offer-data))))
            (start-block block-height)
            (end-block (+ block-height (get duration offer-data)))
        )
        (begin
            ;; Validate offer
            (asserts! (get is-active offer-data) ERR-NOT-FOUND)
            (asserts! (<= block-height (get offer-expiry offer-data)) ERR-LICENSE-EXPIRED)
            ;; Check payment
            (asserts! (>= (stx-get-balance tx-sender) total-cost) ERR-INSUFFICIENT-FUNDS)
            ;; Process payments
            (try! (stx-transfer? (get offered-fee offer-data) tx-sender (get offeror offer-data)))
            (try! (stx-transfer? (calculate-platform-fee (get offered-fee offer-data)) 
                                tx-sender (as-contract tx-sender)))
            ;; Create license
            (map-set licenses license-id {
                ip-id: (get ip-id offer-data),
                licensor: (get offeror offer-data),
                licensee: tx-sender,
                license-type: (get license-type offer-data),
                license-fee: (get offered-fee offer-data),
                royalty-percentage: (get royalty-percentage offer-data),
                duration: (get duration offer-data),
                start-block: start-block,
                end-block: end-block,
                is-active: true,
                territory: (get territory offer-data),
                usage-rights: (get usage-rights offer-data),
                sublicense-allowed: false,
                total-royalties-paid: u0
            })
            ;; Deactivate offer
            (map-set license-offers offer-id (merge offer-data { is-active: false }))
            ;; Update indices and stats
            (try! (update-ip-licenses (get ip-id offer-data) license-id))
            (try! (update-user-licenses tx-sender license-id))
            (try! (update-user-licenses (get offeror offer-data) license-id))
            (var-set next-license-id (+ license-id u1))
            (var-set total-licenses (+ (var-get total-licenses) u1))
            (var-set total-revenue (+ (var-get total-revenue) (get offered-fee offer-data)))
            (var-set platform-earnings (+ (var-get platform-earnings) 
                                        (calculate-platform-fee (get offered-fee offer-data))))
            (ok license-id)))
        ERR-NOT-FOUND))

(define-public (pay-royalty (license-id uint) (amount uint) (revenue-period (string-ascii 64)))
    (match (map-get? licenses license-id)
        license-data
        (let (
            (payment-id (+ license-id (* block-height u1000))) ;; Simple payment ID generation
            (platform-fee (calculate-platform-fee amount))
            (licensor-amount (- amount platform-fee))
        )
        (begin
            ;; Validate license and payment
            (asserts! (is-license-valid license-id) ERR-LICENSE-INACTIVE)
            (asserts! (is-eq tx-sender (get licensee license-data)) ERR-NOT-AUTHORIZED)
            (asserts! (> amount u0) ERR-INVALID-PARAMETERS)
            (asserts! (>= (stx-get-balance tx-sender) amount) ERR-INSUFFICIENT-FUNDS)
            ;; Process payments
            (try! (stx-transfer? licensor-amount tx-sender (get licensor license-data)))
            (try! (stx-transfer? platform-fee tx-sender (as-contract tx-sender)))
            ;; Record payment
            (map-set royalty-payments payment-id {
                license-id: license-id,
                payer: tx-sender,
                amount: amount,
                payment-block: block-height,
                revenue-period: revenue-period,
                description: "Royalty payment"
            })
            ;; Update license stats
            (map-set licenses license-id (merge license-data {
                total-royalties-paid: (+ (get total-royalties-paid license-data) amount)
            }))
            ;; Update contract stats
            (var-set total-revenue (+ (var-get total-revenue) licensor-amount))
            (var-set platform-earnings (+ (var-get platform-earnings) platform-fee))
            (ok payment-id)))
        ERR-NOT-FOUND))

(define-public (report-license-usage 
    (license-id uint) 
    (usage-count uint) 
    (revenue-generated uint)
    (usage-description (string-ascii 256))
    )
    (match (map-get? licenses license-id)
        license-data
        (begin
            (asserts! (is-license-valid license-id) ERR-LICENSE-INACTIVE)
            (asserts! (is-eq tx-sender (get licensee license-data)) ERR-NOT-AUTHORIZED)
            ;; Update usage tracking
            (match (map-get? license-usage license-id)
                current-usage
                (map-set license-usage license-id (merge current-usage {
                    usage-count: (+ (get usage-count current-usage) usage-count),
                    revenue-generated: (+ (get revenue-generated current-usage) revenue-generated),
                    last-usage-block: block-height,
                    usage-reports: (unwrap! (as-max-len? 
                        (append (get usage-reports current-usage) usage-description) u10) 
                        ERR-INVALID-PARAMETERS)
                }))
                ;; Create new usage record
                (map-set license-usage license-id {
                    license-id: license-id,
                    usage-count: usage-count,
                    revenue-generated: revenue-generated,
                    last-usage-block: block-height,
                    usage-reports: (list usage-description)
                }))
            (ok true))
        ERR-NOT-FOUND))

(define-public (terminate-license (license-id uint))
    (match (map-get? licenses license-id)
        license-data
        (begin
            ;; Only licensor or contract owner can terminate
            (asserts! (or (is-eq tx-sender (get licensor license-data))
                         (is-contract-owner)) ERR-NOT-AUTHORIZED)
            (map-set licenses license-id (merge license-data {
                is-active: false,
                end-block: block-height
            }))
            (ok true))
        ERR-NOT-FOUND))

(define-public (cancel-license-offer (offer-id uint))
    (match (map-get? license-offers offer-id)
        offer-data
        (begin
            (asserts! (is-eq tx-sender (get offeror offer-data)) ERR-NOT-AUTHORIZED)
            (map-set license-offers offer-id (merge offer-data {
                is-active: false
            }))
            (ok true))
        ERR-NOT-FOUND))

;; Administrative Functions
(define-public (withdraw-platform-earnings (amount uint))
    (begin
        (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
        (asserts! (<= amount (stx-get-balance (as-contract tx-sender))) ERR-INSUFFICIENT-FUNDS)
        (try! (as-contract (stx-transfer? amount tx-sender CONTRACT-OWNER)))
        (ok true)))

(define-public (update-platform-fee (new-fee-percentage uint))
    (begin
        (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
        (asserts! (<= new-fee-percentage u20) ERR-INVALID-PARAMETERS) ;; Max 20%
        ;; Would require contract upgrade in practice
        (ok true)))


;; title: license-marketplace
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

