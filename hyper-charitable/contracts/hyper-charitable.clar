;; HyperCharitable - Decentralized Social Impact Platform
;; A smart contract for transparent charitable giving with impact tracking

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-milestone-not-ready (err u105))
(define-constant err-insufficient-stake (err u106))

;; Data Variables
(define-data-var platform-fee-percentage uint u250) ;; 2.5% (basis points)
(define-data-var min-validator-stake uint u1000000) ;; 1 STX minimum stake
(define-data-var campaign-nonce uint u0)
(define-data-var impact-token-nonce uint u0)

;; Data Maps

;; Campaign structure
(define-map campaigns
    { campaign-id: uint }
    {
        creator: principal,
        title: (string-ascii 100),
        target-amount: uint,
        raised-amount: uint,
        impact-category: (string-ascii 20),
        status: (string-ascii 10),
        created-at: uint,
        impact-score: uint,
        milestone-count: uint,
        milestones-completed: uint
    }
)

;; Milestones for campaigns
(define-map campaign-milestones
    { campaign-id: uint, milestone-id: uint }
    {
        description: (string-ascii 200),
        amount: uint,
        completed: bool,
        verified-by: (optional principal),
        verification-time: (optional uint)
    }
)

;; Donations tracking
(define-map donations
    { donor: principal, campaign-id: uint }
    {
        amount: uint,
        timestamp: uint,
        impact-tokens-earned: uint
    }
)

;; Impact tokens (governance tokens)
(define-map impact-token-balances
    { holder: principal }
    { balance: uint }
)

;; Impact NFTs
(define-map impact-nfts
    { nft-id: uint }
    {
        campaign-id: uint,
        donor: principal,
        impact-score: uint,
        minted-at: uint,
        metadata-uri: (string-ascii 256)
    }
)

;; Validator stakes and reputation
(define-map validators
    { validator: principal }
    {
        stake-amount: uint,
        reputation-score: uint,
        validations-completed: uint,
        joined-at: uint
    }
)

;; Campaign validations
(define-map campaign-validations
    { campaign-id: uint, validator: principal }
    {
        validation-score: uint,
        validation-notes: (string-ascii 500),
        validated-at: uint
    }
)

;; Read-only functions

(define-read-only (get-campaign (campaign-id uint))
    (map-get? campaigns { campaign-id: campaign-id })
)

(define-read-only (get-milestone (campaign-id uint) (milestone-id uint))
    (map-get? campaign-milestones { campaign-id: campaign-id, milestone-id: milestone-id })
)

(define-read-only (get-donation (donor principal) (campaign-id uint))
    (map-get? donations { donor: donor, campaign-id: campaign-id })
)

(define-read-only (get-impact-token-balance (holder principal))
    (default-to { balance: u0 }
        (map-get? impact-token-balances { holder: holder })
    )
)

(define-read-only (get-impact-nft (nft-id uint))
    (map-get? impact-nfts { nft-id: nft-id })
)

(define-read-only (get-validator (validator principal))
    (map-get? validators { validator: validator })
)

(define-read-only (get-validation (campaign-id uint) (validator principal))
    (map-get? campaign-validations { campaign-id: campaign-id, validator: validator })
)

(define-read-only (get-platform-fee-percentage)
    (ok (var-get platform-fee-percentage))
)

(define-read-only (calculate-platform-fee (amount uint))
    (ok (/ (* amount (var-get platform-fee-percentage)) u10000))
)

;; Public functions

;; Create a new charitable campaign
(define-public (create-campaign 
    (title (string-ascii 100))
    (target-amount uint)
    (impact-category (string-ascii 20))
    (milestone-count uint))
    (let
        (
            (campaign-id (+ (var-get campaign-nonce) u1))
        )
        (asserts! (> target-amount u0) err-invalid-amount)
        (asserts! (> milestone-count u0) err-invalid-amount)
        
        (map-set campaigns
            { campaign-id: campaign-id }
            {
                creator: tx-sender,
                title: title,
                target-amount: target-amount,
                raised-amount: u0,
                impact-category: impact-category,
                status: "active",
                created-at: block-height,
                impact-score: u0,
                milestone-count: milestone-count,
                milestones-completed: u0
            }
        )
        
        (var-set campaign-nonce campaign-id)
        (ok campaign-id)
    )
)

;; Add milestone to campaign
(define-public (add-milestone
    (campaign-id uint)
    (milestone-id uint)
    (description (string-ascii 200))
    (amount uint))
    (let
        (
            (campaign (unwrap! (get-campaign campaign-id) err-not-found))
        )
        (asserts! (is-eq tx-sender (get creator campaign)) err-unauthorized)
        (asserts! (> amount u0) err-invalid-amount)
        
        (map-set campaign-milestones
            { campaign-id: campaign-id, milestone-id: milestone-id }
            {
                description: description,
                amount: amount,
                completed: false,
                verified-by: none,
                verification-time: none
            }
        )
        (ok true)
    )
)

;; Make a donation to a campaign
(define-public (donate (campaign-id uint) (amount uint))
    (let
        (
            (campaign (unwrap! (get-campaign campaign-id) err-not-found))
            (platform-fee (unwrap! (calculate-platform-fee amount) err-invalid-amount))
            (net-donation (- amount platform-fee))
            (current-donation (default-to 
                { amount: u0, timestamp: u0, impact-tokens-earned: u0 }
                (get-donation tx-sender campaign-id)))
            (impact-tokens (/ amount u100000)) ;; 1 token per 0.1 STX donated
        )
        (asserts! (> amount u0) err-invalid-amount)
        (asserts! (is-eq (get status campaign) "active") err-unauthorized)
        
        ;; Transfer STX to contract
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        
        ;; Update campaign raised amount
        (map-set campaigns
            { campaign-id: campaign-id }
            (merge campaign { 
                raised-amount: (+ (get raised-amount campaign) net-donation)
            })
        )
        
        ;; Record donation
        (map-set donations
            { donor: tx-sender, campaign-id: campaign-id }
            {
                amount: (+ (get amount current-donation) amount),
                timestamp: block-height,
                impact-tokens-earned: (+ (get impact-tokens-earned current-donation) impact-tokens)
            }
        )
        
        ;; Award impact tokens
        (mint-impact-tokens tx-sender impact-tokens)
        
        (ok true)
    )
)

;; Mint impact tokens (internal governance tokens)
(define-private (mint-impact-tokens (recipient principal) (amount uint))
    (begin
        (let
            (
                (current-balance (get balance (get-impact-token-balance recipient)))
            )
            (map-set impact-token-balances
                { holder: recipient }
                { balance: (+ current-balance amount) }
            )
        )
        true
    )
)

;; Become a validator by staking tokens
(define-public (register-validator (stake-amount uint))
    (begin
        (asserts! (>= stake-amount (var-get min-validator-stake)) err-insufficient-stake)
        (asserts! (is-none (get-validator tx-sender)) err-already-exists)
        
        ;; Transfer stake
        (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
        
        (map-set validators
            { validator: tx-sender }
            {
                stake-amount: stake-amount,
                reputation-score: u100,
                validations-completed: u0,
                joined-at: block-height
            }
        )
        (ok true)
    )
)

;; Validate campaign milestone
(define-public (validate-milestone
    (campaign-id uint)
    (milestone-id uint)
    (validation-score uint))
    (let
        (
            (campaign (unwrap! (get-campaign campaign-id) err-not-found))
            (milestone (unwrap! (get-milestone campaign-id milestone-id) err-not-found))
            (validator-info (unwrap! (get-validator tx-sender) err-unauthorized))
        )
        (asserts! (<= validation-score u100) err-invalid-amount)
        (asserts! (not (get completed milestone)) err-milestone-not-ready)
        
        ;; Update milestone as completed
        (map-set campaign-milestones
            { campaign-id: campaign-id, milestone-id: milestone-id }
            (merge milestone {
                completed: true,
                verified-by: (some tx-sender),
                verification-time: (some block-height)
            })
        )
        
        ;; Record validation
        (map-set campaign-validations
            { campaign-id: campaign-id, validator: tx-sender }
            {
                validation-score: validation-score,
                validation-notes: "Milestone validated",
                validated-at: block-height
            }
        )
        
        ;; Update campaign
        (map-set campaigns
            { campaign-id: campaign-id }
            (merge campaign {
                milestones-completed: (+ (get milestones-completed campaign) u1),
                impact-score: validation-score
            })
        )
        
        ;; Update validator stats
        (map-set validators
            { validator: tx-sender }
            (merge validator-info {
                validations-completed: (+ (get validations-completed validator-info) u1),
                reputation-score: (+ (get reputation-score validator-info) u10)
            })
        )
        
        (ok true)
    )
)

;; Mint Impact NFT for significant contributions
(define-public (mint-impact-nft
    (campaign-id uint)
    (metadata-uri (string-ascii 256)))
    (let
        (
            (campaign (unwrap! (get-campaign campaign-id) err-not-found))
            (donation (unwrap! (get-donation tx-sender campaign-id) err-not-found))
            (nft-id (+ (var-get impact-token-nonce) u1))
        )
        (asserts! (> (get amount donation) u0) err-unauthorized)
        
        (map-set impact-nfts
            { nft-id: nft-id }
            {
                campaign-id: campaign-id,
                donor: tx-sender,
                impact-score: (get impact-score campaign),
                minted-at: block-height,
                metadata-uri: metadata-uri
            }
        )
        
        (var-set impact-token-nonce nft-id)
        (ok nft-id)
    )
)

;; Release milestone funds to campaign creator
(define-public (release-milestone-funds
    (campaign-id uint)
    (milestone-id uint))
    (let
        (
            (campaign (unwrap! (get-campaign campaign-id) err-not-found))
            (milestone (unwrap! (get-milestone campaign-id milestone-id) err-not-found))
        )
        (asserts! (get completed milestone) err-milestone-not-ready)
        
        ;; Transfer milestone amount to campaign creator
        (try! (as-contract (stx-transfer? 
            (get amount milestone)
            tx-sender
            (get creator campaign)
        )))
        
        (ok true)
    )
)

;; Admin function to update platform fee
(define-public (set-platform-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-fee u1000) err-invalid-amount) ;; Max 10%
        (var-set platform-fee-percentage new-fee)
        (ok true)
    )
)

;; Admin function to update minimum validator stake
(define-public (set-min-validator-stake (new-stake uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set min-validator-stake new-stake)
        (ok true)
    )
)