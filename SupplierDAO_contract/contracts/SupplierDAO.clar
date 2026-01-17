;; title: SupplierDAO
;; version: 1.0.0
;; summary: Vendor voting contract for supplier and contractor selection
;; description: Multi-criteria evaluation oracles and reputation-weighted decision mechanisms
;;              for transparent and fair supplier/contractor selection in a DAO setting.

;; ==================== CONSTANTS ====================

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ALREADY-REGISTERED (err u101))
(define-constant ERR-NOT-REGISTERED (err u102))
(define-constant ERR-INVALID-PROPOSAL (err u103))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u104))
(define-constant ERR-VOTING-CLOSED (err u105))
(define-constant ERR-ALREADY-VOTED (err u106))
(define-constant ERR-INVALID-SCORE (err u107))
(define-constant ERR-NOT-ORACLE (err u108))
(define-constant ERR-SUPPLIER-NOT-FOUND (err u109))
(define-constant ERR-PROPOSAL-NOT-FINALIZED (err u110))
(define-constant ERR-INVALID-CRITERIA (err u111))
(define-constant ERR-ZERO-WEIGHT (err u112))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Voting parameters
(define-constant VOTING-PERIOD u1440) ;; ~10 days in blocks (assuming 10 min blocks)
(define-constant MIN-REPUTATION u10)
(define-constant MAX-SCORE u100)
(define-constant REPUTATION-MULTIPLIER u100) ;; For precision in weighted calculations

;; Criteria weights (out of 100)
(define-constant WEIGHT-PRICE u30)
(define-constant WEIGHT-QUALITY u25)
(define-constant WEIGHT-DELIVERY u20)
(define-constant WEIGHT-EXPERIENCE u15)
(define-constant WEIGHT-COMPLIANCE u10)

;; ==================== DATA VARIABLES ====================

;; Counter for proposals
(define-data-var proposal-counter uint u0)

;; Counter for registered suppliers
(define-data-var supplier-counter uint u0)

;; Total registered voters
(define-data-var total-voters uint u0)

;; ==================== DATA MAPS ====================

;; Voter registry with reputation scores
(define-map voters
    principal
    {
        reputation: uint,
        registered-at: uint,
        votes-cast: uint,
        is-oracle: bool
    }
)

;; Supplier/Contractor registry
(define-map suppliers
    uint  ;; supplier-id
    {
        owner: principal,
        name: (string-ascii 64),
        category: (string-ascii 32),
        registered-at: uint,
        total-contracts: uint,
        reputation-score: uint,
        is-active: bool
    }
)

;; Supplier lookup by principal
(define-map supplier-by-principal
    principal
    uint
)

;; Proposals for supplier selection
(define-map proposals
    uint  ;; proposal-id
    {
        creator: principal,
        title: (string-ascii 128),
        description: (string-ascii 256),
        category: (string-ascii 32),
        budget: uint,
        start-block: uint,
        end-block: uint,
        is-finalized: bool,
        winning-supplier: (optional uint),
        total-weighted-votes: uint
    }
)

;; Supplier submissions to proposals
(define-map proposal-submissions
    { proposal-id: uint, supplier-id: uint }
    {
        submitted-at: uint,
        bid-amount: uint,
        proposal-details: (string-ascii 256)
    }
)

;; Oracle evaluations for supplier submissions
(define-map oracle-evaluations
    { proposal-id: uint, supplier-id: uint, oracle: principal }
    {
        price-score: uint,
        quality-score: uint,
        delivery-score: uint,
        experience-score: uint,
        compliance-score: uint,
        evaluated-at: uint
    }
)

;; Voter votes on proposals (selecting a supplier)
(define-map votes
    { proposal-id: uint, voter: principal }
    {
        supplier-id: uint,
        weighted-vote: uint,
        voted-at: uint
    }
)

;; Aggregated scores for suppliers in proposals
(define-map supplier-proposal-scores
    { proposal-id: uint, supplier-id: uint }
    {
        total-weighted-votes: uint,
        vote-count: uint,
        avg-oracle-score: uint,
        oracle-count: uint
    }
)

;; ==================== PRIVATE FUNCTIONS ====================

;; Check if caller is contract owner
(define-private (is-contract-owner)
    (is-eq tx-sender CONTRACT-OWNER)
)

;; Check if principal is registered voter
(define-private (is-registered-voter (voter principal))
    (is-some (map-get? voters voter))
)

;; Check if principal is an oracle
(define-private (is-oracle (addr principal))
    (match (map-get? voters addr)
        voter-data (get is-oracle voter-data)
        false
    )
)

;; Calculate weighted vote based on reputation
(define-private (calculate-weighted-vote (voter-reputation uint))
    (/ (* voter-reputation REPUTATION-MULTIPLIER) u100)
)

;; Calculate composite oracle score from individual criteria
(define-private (calculate-oracle-composite-score
    (price uint)
    (quality uint)
    (delivery uint)
    (experience uint)
    (compliance uint))
    (/ (+ (* price WEIGHT-PRICE)
          (* quality WEIGHT-QUALITY)
          (* delivery WEIGHT-DELIVERY)
          (* experience WEIGHT-EXPERIENCE)
          (* compliance WEIGHT-COMPLIANCE))
       u100)
)

;; Validate score is within bounds
(define-private (is-valid-score (score uint))
    (and (>= score u0) (<= score MAX-SCORE))
)

;; ==================== PUBLIC FUNCTIONS ====================

;; Register as a voter in the DAO
(define-public (register-voter)
    (let
        (
            (caller tx-sender)
        )
        (asserts! (is-none (map-get? voters caller)) ERR-ALREADY-REGISTERED)
        (map-set voters caller {
            reputation: MIN-REPUTATION,
            registered-at: stacks-block-height,
            votes-cast: u0,
            is-oracle: false
        })
        (var-set total-voters (+ (var-get total-voters) u1))
        (ok true)
    )
)

;; Register as a supplier/contractor
(define-public (register-supplier (name (string-ascii 64)) (category (string-ascii 32)))
    (let
        (
            (caller tx-sender)
            (new-id (+ (var-get supplier-counter) u1))
        )
        (asserts! (is-none (map-get? supplier-by-principal caller)) ERR-ALREADY-REGISTERED)
        (map-set suppliers new-id {
            owner: caller,
            name: name,
            category: category,
            registered-at: stacks-block-height,
            total-contracts: u0,
            reputation-score: u50,  ;; Start with neutral reputation
            is-active: true
        })
        (map-set supplier-by-principal caller new-id)
        (var-set supplier-counter new-id)
        (ok new-id)
    )
)

;; Grant oracle status to a voter (owner only)
(define-public (grant-oracle-status (voter principal))
    (let
        (
            (voter-data (unwrap! (map-get? voters voter) ERR-NOT-REGISTERED))
        )
        (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
        (map-set voters voter (merge voter-data { is-oracle: true }))
        (ok true)
    )
)

;; Revoke oracle status (owner only)
(define-public (revoke-oracle-status (voter principal))
    (let
        (
            (voter-data (unwrap! (map-get? voters voter) ERR-NOT-REGISTERED))
        )
        (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
        (map-set voters voter (merge voter-data { is-oracle: false }))
        (ok true)
    )
)

;; Create a new proposal for supplier selection
(define-public (create-proposal
    (title (string-ascii 128))
    (description (string-ascii 256))
    (category (string-ascii 32))
    (budget uint))
    (let
        (
            (caller tx-sender)
            (new-id (+ (var-get proposal-counter) u1))
            (start stacks-block-height)
            (end (+ stacks-block-height VOTING-PERIOD))
        )
        (asserts! (is-registered-voter caller) ERR-NOT-REGISTERED)
        (asserts! (> budget u0) ERR-INVALID-PROPOSAL)
        (map-set proposals new-id {
            creator: caller,
            title: title,
            description: description,
            category: category,
            budget: budget,
            start-block: start,
            end-block: end,
            is-finalized: false,
            winning-supplier: none,
            total-weighted-votes: u0
        })
        (var-set proposal-counter new-id)
        (ok new-id)
    )
)

;; Submit a bid to a proposal (suppliers only)
(define-public (submit-bid
    (proposal-id uint)
    (bid-amount uint)
    (details (string-ascii 256)))
    (let
        (
            (caller tx-sender)
            (supplier-id (unwrap! (map-get? supplier-by-principal caller) ERR-SUPPLIER-NOT-FOUND))
            (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
            (supplier (unwrap! (map-get? suppliers supplier-id) ERR-SUPPLIER-NOT-FOUND))
        )
        (asserts! (get is-active supplier) ERR-NOT-AUTHORIZED)
        (asserts! (not (get is-finalized proposal)) ERR-VOTING-CLOSED)
        (asserts! (<= stacks-block-height (get end-block proposal)) ERR-VOTING-CLOSED)
        (map-set proposal-submissions
            { proposal-id: proposal-id, supplier-id: supplier-id }
            {
                submitted-at: stacks-block-height,
                bid-amount: bid-amount,
                proposal-details: details
            }
        )
        ;; Initialize scores for this supplier in proposal
        (map-set supplier-proposal-scores
            { proposal-id: proposal-id, supplier-id: supplier-id }
            {
                total-weighted-votes: u0,
                vote-count: u0,
                avg-oracle-score: u0,
                oracle-count: u0
            }
        )
        (ok true)
    )
)

;; Oracle evaluation of a supplier submission
(define-public (evaluate-supplier
    (proposal-id uint)
    (supplier-id uint)
    (price-score uint)
    (quality-score uint)
    (delivery-score uint)
    (experience-score uint)
    (compliance-score uint))
    (let
        (
            (caller tx-sender)
            (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
            (submission (unwrap! (map-get? proposal-submissions { proposal-id: proposal-id, supplier-id: supplier-id }) ERR-SUPPLIER-NOT-FOUND))
            (current-scores (unwrap! (map-get? supplier-proposal-scores { proposal-id: proposal-id, supplier-id: supplier-id }) ERR-SUPPLIER-NOT-FOUND))
            (composite-score (calculate-oracle-composite-score price-score quality-score delivery-score experience-score compliance-score))
        )
        (asserts! (is-oracle caller) ERR-NOT-ORACLE)
        (asserts! (not (get is-finalized proposal)) ERR-VOTING-CLOSED)
        (asserts! (is-valid-score price-score) ERR-INVALID-SCORE)
        (asserts! (is-valid-score quality-score) ERR-INVALID-SCORE)
        (asserts! (is-valid-score delivery-score) ERR-INVALID-SCORE)
        (asserts! (is-valid-score experience-score) ERR-INVALID-SCORE)
        (asserts! (is-valid-score compliance-score) ERR-INVALID-SCORE)

        ;; Store individual evaluation
        (map-set oracle-evaluations
            { proposal-id: proposal-id, supplier-id: supplier-id, oracle: caller }
            {
                price-score: price-score,
                quality-score: quality-score,
                delivery-score: delivery-score,
                experience-score: experience-score,
                compliance-score: compliance-score,
                evaluated-at: stacks-block-height
            }
        )

        ;; Update aggregate oracle score
        (let
            (
                (new-oracle-count (+ (get oracle-count current-scores) u1))
                (current-total (* (get avg-oracle-score current-scores) (get oracle-count current-scores)))
                (new-avg (/ (+ current-total composite-score) new-oracle-count))
            )
            (map-set supplier-proposal-scores
                { proposal-id: proposal-id, supplier-id: supplier-id }
                (merge current-scores {
                    avg-oracle-score: new-avg,
                    oracle-count: new-oracle-count
                })
            )
        )
        (ok composite-score)
    )
)

;; Cast a reputation-weighted vote for a supplier
(define-public (vote-for-supplier (proposal-id uint) (supplier-id uint))
    (let
        (
            (caller tx-sender)
            (voter-data (unwrap! (map-get? voters caller) ERR-NOT-REGISTERED))
            (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
            (submission (unwrap! (map-get? proposal-submissions { proposal-id: proposal-id, supplier-id: supplier-id }) ERR-SUPPLIER-NOT-FOUND))
            (current-scores (unwrap! (map-get? supplier-proposal-scores { proposal-id: proposal-id, supplier-id: supplier-id }) ERR-SUPPLIER-NOT-FOUND))
            (weighted-vote (calculate-weighted-vote (get reputation voter-data)))
        )
        (asserts! (not (get is-finalized proposal)) ERR-VOTING-CLOSED)
        (asserts! (<= stacks-block-height (get end-block proposal)) ERR-VOTING-CLOSED)
        (asserts! (is-none (map-get? votes { proposal-id: proposal-id, voter: caller })) ERR-ALREADY-VOTED)

        ;; Record vote
        (map-set votes
            { proposal-id: proposal-id, voter: caller }
            {
                supplier-id: supplier-id,
                weighted-vote: weighted-vote,
                voted-at: stacks-block-height
            }
        )

        ;; Update supplier scores
        (map-set supplier-proposal-scores
            { proposal-id: proposal-id, supplier-id: supplier-id }
            (merge current-scores {
                total-weighted-votes: (+ (get total-weighted-votes current-scores) weighted-vote),
                vote-count: (+ (get vote-count current-scores) u1)
            })
        )

        ;; Update proposal total votes
        (map-set proposals proposal-id
            (merge proposal {
                total-weighted-votes: (+ (get total-weighted-votes proposal) weighted-vote)
            })
        )

        ;; Update voter stats
        (map-set voters caller
            (merge voter-data {
                votes-cast: (+ (get votes-cast voter-data) u1)
            })
        )

        (ok weighted-vote)
    )
)

;; Finalize a proposal and declare winner (owner or creator only)
(define-public (finalize-proposal (proposal-id uint) (winning-supplier-id uint))
    (let
        (
            (caller tx-sender)
            (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
            (supplier (unwrap! (map-get? suppliers winning-supplier-id) ERR-SUPPLIER-NOT-FOUND))
            (scores (unwrap! (map-get? supplier-proposal-scores { proposal-id: proposal-id, supplier-id: winning-supplier-id }) ERR-SUPPLIER-NOT-FOUND))
        )
        (asserts! (or (is-contract-owner) (is-eq caller (get creator proposal))) ERR-NOT-AUTHORIZED)
        (asserts! (not (get is-finalized proposal)) ERR-VOTING-CLOSED)
        (asserts! (>= stacks-block-height (get end-block proposal)) ERR-VOTING-CLOSED)

        ;; Update proposal with winner
        (map-set proposals proposal-id
            (merge proposal {
                is-finalized: true,
                winning-supplier: (some winning-supplier-id)
            })
        )

        ;; Update supplier's contract count
        (map-set suppliers winning-supplier-id
            (merge supplier {
                total-contracts: (+ (get total-contracts supplier) u1)
            })
        )

        (ok winning-supplier-id)
    )
)

;; Update voter reputation (owner only)
(define-public (update-voter-reputation (voter principal) (new-reputation uint))
    (let
        (
            (voter-data (unwrap! (map-get? voters voter) ERR-NOT-REGISTERED))
        )
        (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
        (asserts! (<= new-reputation MAX-SCORE) ERR-INVALID-SCORE)
        (map-set voters voter (merge voter-data { reputation: new-reputation }))
        (ok true)
    )
)

;; Update supplier reputation (owner only)
(define-public (update-supplier-reputation (supplier-id uint) (new-reputation uint))
    (let
        (
            (supplier (unwrap! (map-get? suppliers supplier-id) ERR-SUPPLIER-NOT-FOUND))
        )
        (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
        (asserts! (<= new-reputation MAX-SCORE) ERR-INVALID-SCORE)
        (map-set suppliers supplier-id (merge supplier { reputation-score: new-reputation }))
        (ok true)
    )
)

;; Deactivate a supplier (owner only)
(define-public (deactivate-supplier (supplier-id uint))
    (let
        (
            (supplier (unwrap! (map-get? suppliers supplier-id) ERR-SUPPLIER-NOT-FOUND))
        )
        (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
        (map-set suppliers supplier-id (merge supplier { is-active: false }))
        (ok true)
    )
)

;; Reactivate a supplier (owner only)
(define-public (reactivate-supplier (supplier-id uint))
    (let
        (
            (supplier (unwrap! (map-get? suppliers supplier-id) ERR-SUPPLIER-NOT-FOUND))
        )
        (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
        (map-set suppliers supplier-id (merge supplier { is-active: true }))
        (ok true)
    )
)

;; ==================== READ-ONLY FUNCTIONS ====================

;; Get voter information
(define-read-only (get-voter (voter principal))
    (map-get? voters voter)
)

;; Get supplier information
(define-read-only (get-supplier (supplier-id uint))
    (map-get? suppliers supplier-id)
)

;; Get supplier ID by principal
(define-read-only (get-supplier-id (owner principal))
    (map-get? supplier-by-principal owner)
)

;; Get proposal information
(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals proposal-id)
)

;; Get supplier submission to a proposal
(define-read-only (get-submission (proposal-id uint) (supplier-id uint))
    (map-get? proposal-submissions { proposal-id: proposal-id, supplier-id: supplier-id })
)

;; Get oracle evaluation
(define-read-only (get-oracle-evaluation (proposal-id uint) (supplier-id uint) (oracle principal))
    (map-get? oracle-evaluations { proposal-id: proposal-id, supplier-id: supplier-id, oracle: oracle })
)

;; Get vote information
(define-read-only (get-vote (proposal-id uint) (voter principal))
    (map-get? votes { proposal-id: proposal-id, voter: voter })
)

;; Get supplier scores for a proposal
(define-read-only (get-supplier-scores (proposal-id uint) (supplier-id uint))
    (map-get? supplier-proposal-scores { proposal-id: proposal-id, supplier-id: supplier-id })
)

;; Get total number of proposals
(define-read-only (get-proposal-count)
    (var-get proposal-counter)
)

;; Get total number of suppliers
(define-read-only (get-supplier-count)
    (var-get supplier-counter)
)

;; Get total number of voters
(define-read-only (get-voter-count)
    (var-get total-voters)
)

;; Check if voting is open for a proposal
(define-read-only (is-voting-open (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal (and
            (not (get is-finalized proposal))
            (<= stacks-block-height (get end-block proposal))
        )
        false
    )
)

;; Calculate combined score (oracle + votes) for a supplier in a proposal
(define-read-only (get-combined-score (proposal-id uint) (supplier-id uint))
    (match (map-get? supplier-proposal-scores { proposal-id: proposal-id, supplier-id: supplier-id })
        scores (let
            (
                (oracle-component (* (get avg-oracle-score scores) u60))  ;; 60% weight to oracle
                (vote-component (if (> (get vote-count scores) u0)
                    (* (/ (* (get total-weighted-votes scores) u100) (get vote-count scores)) u40)  ;; 40% weight to votes
                    u0
                ))
            )
            (ok (/ (+ oracle-component vote-component) u100))
        )
        (err ERR-SUPPLIER-NOT-FOUND)
    )
)

;; Get criteria weights
(define-read-only (get-criteria-weights)
    {
        price: WEIGHT-PRICE,
        quality: WEIGHT-QUALITY,
        delivery: WEIGHT-DELIVERY,
        experience: WEIGHT-EXPERIENCE,
        compliance: WEIGHT-COMPLIANCE
    }
)

;; Check if address is an oracle
(define-read-only (is-oracle-address (addr principal))
    (is-oracle addr)
)

;; Get contract owner
(define-read-only (get-contract-owner)
    CONTRACT-OWNER
)
