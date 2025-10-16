
;; contribution-tracking-ledger
;; Tracks contributions to musical compositions and manages ownership percentages

;; Constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-CONTRIBUTION (err u101))
(define-constant ERR-INVALID-VOTE (err u102))
(define-constant ERR-COMPOSITION-NOT-FOUND (err u103))
(define-constant ERR-CONTRIBUTION-NOT-FOUND (err u104))

;; Data variables
(define-data-var governance-token-price uint u100)
(define-data-var min-contribution-value uint u10)
(define-data-var next-composition-id uint u1)
(define-data-var next-contribution-id uint u1)

;; Data maps
(define-map compositions 
    uint 
    {
        title: (string-ascii 100),
        creator: principal,
        created-at: uint,
        status: (string-ascii 20),
        total-contributions: uint
    }
)

;; Aggregated totals per composition
(define-map composition-totals
    uint
    { total-value: uint }
)

;; Per-contributor aggregate values per composition
(define-map contributor-values
    { composition-id: uint, contributor: principal }
    { value: uint, ownership-percentage: uint }
)

(define-map contributions
    uint 
    {
        composition-id: uint,
        contributor: principal,
        contribution-type: (string-ascii 50),
        description: (string-ascii 500),
        timestamp: uint,
        value: uint,
        votes: uint
    }
)

(define-map composition-contributors
    { composition-id: uint, contributor: principal }
    { ownership-percentage: uint }
)

;; Read-only functions
(define-read-only (get-composition (composition-id uint))
    (map-get? compositions composition-id)
)

(define-read-only (get-contribution (contribution-id uint))
    (map-get? contributions contribution-id)
)

(define-read-only (get-contributor-ownership (composition-id uint) (contributor principal))
    (map-get? composition-contributors { composition-id: composition-id, contributor: contributor })
)

;; Public functions
(define-public (create-composition (title (string-ascii 100)))
    (let 
        (
            (composition-id (var-get next-composition-id))
        )
        (map-set compositions composition-id
            {
                title: title,
                creator: tx-sender,
                created-at: u0,
                status: "active",
                total-contributions: u0
            }
        )
        ;; initialize totals
        (map-set composition-totals composition-id { total-value: u0 })
        (var-set next-composition-id (+ composition-id u1))
        (ok composition-id)
    )
)

(define-public (add-contribution 
        (composition-id uint)
        (contribution-type (string-ascii 50))
        (description (string-ascii 500)))
    (let
        (
            (contribution-id (var-get next-contribution-id))
            (composition (unwrap! (get-composition composition-id) ERR-COMPOSITION-NOT-FOUND))
            (base-value (var-get min-contribution-value))
            (totals (default-to { total-value: u0 } (map-get? composition-totals composition-id)))
        )
        ;; Check if composition exists and is active
        (asserts! (is-eq (get status composition) "active") ERR-INVALID-CONTRIBUTION)
        
        ;; Add contribution
        (map-set contributions contribution-id
            {
                composition-id: composition-id,
                contributor: tx-sender,
                contribution-type: contribution-type,
                description: description,
                timestamp: u0,
                value: base-value,
                votes: u0
            }
        )
        
        ;; Update composition total contributions count
        (map-set compositions composition-id
            (merge composition { total-contributions: (+ (get total-contributions composition) u1) })
        )
        ;; Update totals and contributor value
        (map-set composition-totals composition-id { total-value: (+ (get total-value totals) base-value) })
        (let
            (
                (current (default-to { value: u0, ownership-percentage: u0 }
                    (map-get? contributor-values { composition-id: composition-id, contributor: tx-sender })))
                (new-value (+ (get value current) base-value))
                (new-total (+ (get total-value totals) base-value))
            )
            (map-set contributor-values { composition-id: composition-id, contributor: tx-sender }
                { value: new-value, ownership-percentage: (if (> new-total u0) (/ (* new-value u100) new-total) u0) }
            )
        )
        
        (var-set next-contribution-id (+ contribution-id u1))
        (ok contribution-id)
    )
)

(define-public (vote-on-contribution (contribution-id uint) (vote-value uint))
    (let
        (
            (contribution (unwrap! (get-contribution contribution-id) ERR-CONTRIBUTION-NOT-FOUND))
            (composition-id (get composition-id contribution))
            (composition (unwrap! (get-composition composition-id) ERR-COMPOSITION-NOT-FOUND))
            (totals (default-to { total-value: u0 } (map-get? composition-totals composition-id)))
            (contrib-principal (get contributor contribution))
        )
        ;; Validate vote
        (asserts! (and (>= vote-value u0) (<= vote-value u1000)) ERR-INVALID-VOTE)
        ;; Update contribution value (additive)
        (let (
                (new-value (+ (get value contribution) vote-value))
                (new-total (+ (get total-value totals) vote-value))
            )
            (map-set contributions contribution-id (merge contribution { value: new-value, votes: (+ (get votes contribution) u1) }))
            (map-set composition-totals composition-id { total-value: new-total })
            (let (
                    (current (default-to { value: u0, ownership-percentage: u0 }
                        (map-get? contributor-values { composition-id: composition-id, contributor: contrib-principal })))
                    (agg-new (+ (get value current) vote-value))
                )
                (map-set contributor-values { composition-id: composition-id, contributor: contrib-principal }
                    { value: agg-new, ownership-percentage: (if (> new-total u0) (/ (* agg-new u100) new-total) u0) }
                )
                (map-set composition-contributors { composition-id: composition-id, contributor: contrib-principal }
                    { ownership-percentage: (if (> new-total u0) (/ (* agg-new u100) new-total) u0) }
                )
            )
        )
        (ok true)
    )
)

;; Private helper functions (no iteration over maps; use aggregates)
(define-private (get-total (composition-id uint))
    (get total-value (default-to { total-value: u0 } (map-get? composition-totals composition-id)))
)

(define-private (get-contributor-agg (composition-id uint) (contributor principal))
    (default-to { value: u0, ownership-percentage: u0 }
        (map-get? contributor-values { composition-id: composition-id, contributor: contributor }))
)

