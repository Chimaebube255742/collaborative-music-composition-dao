
;; creative-governance-protocol
;; Manages governance voting and creative decisions for music compositions

;; Constants
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-INVALID-PROPOSAL (err u201))
(define-constant ERR-INVALID-VOTE (err u202))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u203))
(define-constant ERR-PROPOSAL-EXPIRED (err u204))
(define-constant ERR-INSUFFICIENT-TOKENS (err u205))

;; Data variables
(define-data-var next-proposal-id uint u1)
(define-data-var voting-period uint u144) ;; ~1 day in blocks
(define-data-var min-proposal-tokens uint u100)

;; Data maps
(define-map proposals
    uint
    {
        composition-id: uint,
        proposer: principal,
        title: (string-ascii 100),
        description: (string-ascii 500),
        proposal-type: (string-ascii 50),
        created-at: uint,
        expires-at: uint,
        status: (string-ascii 20),
        yes-votes: uint,
        no-votes: uint
    }
)

(define-map votes
    { proposal-id: uint, voter: principal }
    { vote: bool, weight: uint }
)

(define-map governance-tokens
    principal
    uint
)

;; Read-only functions
(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals proposal-id)
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
    (map-get? votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-token-balance (account principal))
    (default-to u0 (map-get? governance-tokens account))
)

;; Public functions
(define-public (create-proposal
        (composition-id uint)
        (title (string-ascii 100))
        (description (string-ascii 500))
        (proposal-type (string-ascii 50)))
    (let
        (
            (proposal-id (var-get next-proposal-id))
            (expires-at (+ u0 (var-get voting-period)))
            (proposer-tokens (get-token-balance tx-sender))
        )
        ;; Check if proposer has minimum required tokens
        (asserts! (>= proposer-tokens (var-get min-proposal-tokens)) ERR-INSUFFICIENT-TOKENS)
        
        ;; Create proposal
        (map-set proposals proposal-id
            {
                composition-id: composition-id,
                proposer: tx-sender,
                title: title,
                description: description,
                proposal-type: proposal-type,
                created-at: u0,
                expires-at: expires-at,
                status: "active",
                yes-votes: u0,
                no-votes: u0
            }
        )
        
        (var-set next-proposal-id (+ proposal-id u1))
        (ok proposal-id)
    )
)

(define-public (vote-on-proposal (proposal-id uint) (vote bool))
    (let
        (
            (proposal (unwrap! (get-proposal proposal-id) ERR-PROPOSAL-NOT-FOUND))
            (voter-tokens (get-token-balance tx-sender))
        )
        ;; Validate vote
        (asserts! (is-eq (get status proposal) "active") ERR-INVALID-VOTE)
        (asserts! (< u0 (get expires-at proposal)) ERR-PROPOSAL-EXPIRED)
        (asserts! (> voter-tokens u0) ERR-INSUFFICIENT-TOKENS)
        
        ;; Record vote
        (map-set votes
            { proposal-id: proposal-id, voter: tx-sender }
            { vote: vote, weight: voter-tokens }
        )
        
        ;; Update proposal vote counts
        (map-set proposals proposal-id
            (merge proposal
                {
                    yes-votes: (if vote
                        (+ (get yes-votes proposal) voter-tokens)
                        (get yes-votes proposal)
                    ),
                    no-votes: (if vote
                        (get no-votes proposal)
                        (+ (get no-votes proposal) voter-tokens)
                    )
                }
            )
        )
        
        (ok true)
    )
)

(define-public (finalize-proposal (proposal-id uint))
    (let
        (
            (proposal (unwrap! (get-proposal proposal-id) ERR-PROPOSAL-NOT-FOUND))
        )
        ;; Check if proposal can be finalized
        (asserts! (is-eq (get status proposal) "active") ERR-INVALID-PROPOSAL)
        (asserts! (>= u0 (get expires-at proposal)) ERR-PROPOSAL-EXPIRED)
        
        ;; Update proposal status based on votes
        (map-set proposals proposal-id
            (merge proposal
                {
                    status: (if (> (get yes-votes proposal) (get no-votes proposal))
                        "approved"
                        "rejected"
                    )
                }
            )
        )
        
        (ok true)
    )
)

(define-public (mint-governance-tokens (recipient principal) (amount uint))
    (let
        (
            (current-balance (get-token-balance recipient))
        )
        (map-set governance-tokens
            recipient
            (+ current-balance amount)
        )
        (ok true)
    )
)

;; Private functions
(define-private (can-vote (voter principal) (proposal-id uint))
    (and
        (> (get-token-balance voter) u0)
        (match (get-proposal proposal-id)
            proposal (and
                (is-eq (get status proposal) "active")
                (< u0 (get expires-at proposal))
            )
            false
        )
    )
)

