;; title: ReputationCore
;; version: 1.0.0
;; summary: Cross-protocol reputation oracle for Stacks blockchain
;; description: Aggregates on-chain trustworthiness scores across all Stacks interactions
;;              with weighted scoring and historical performance tracking

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_SCORE (err u101))
(define-constant ERR_INVALID_WEIGHT (err u102))
(define-constant ERR_PROTOCOL_NOT_FOUND (err u103))
(define-constant ERR_NO_REPUTATION (err u104))
(define-constant ERR_INVALID_PARAMETERS (err u105))

;; Score bounds
(define-constant MIN_SCORE u0)
(define-constant MAX_SCORE u1000)
(define-constant MAX_WEIGHT u100)

;; Data Variables
(define-data-var protocol-count uint u0)

;; Data Maps

;; Track registered protocols with their weights
(define-map protocols
    { protocol-id: uint }
    {
        name: (string-ascii 50),
        weight: uint,
        active: bool,
        registered-at: uint
    }
)

;; Track reputation scores for users across protocols
(define-map user-protocol-scores
    { user: principal, protocol-id: uint }
    {
        score: uint,
        interaction-count: uint,
        last-updated: uint
    }
)

;; Track aggregated reputation for users
(define-map user-reputation
    { user: principal }
    {
        total-score: uint,
        weighted-score: uint,
        total-interactions: uint,
        protocols-count: uint,
        first-interaction: uint,
        last-updated: uint
    }
)

;; Track historical snapshots (simplified version - stores last 5 snapshots per user)
(define-map reputation-history
    { user: principal, snapshot-index: uint }
    {
        weighted-score: uint,
        timestamp: uint
    }
)

;; Track current snapshot index for each user
(define-map user-snapshot-index
    { user: principal }
    { current-index: uint }
)

;; Track authorized oracle operators
(define-map authorized-operators
    { operator: principal }
    { authorized: bool }
)

;; Private Functions

;; Calculate weighted average score for a user
(define-private (calculate-weighted-score (user principal))
    (let
        (
            (reputation (default-to
                { total-score: u0, weighted-score: u0, total-interactions: u0, protocols-count: u0, first-interaction: u0, last-updated: u0 }
                (map-get? user-reputation { user: user })
            ))
        )
        (if (> (get protocols-count reputation) u0)
            (ok (get weighted-score reputation))
            (ok u0)
        )
    )
)

;; Update historical snapshot for a user
(define-private (update-history (user principal) (weighted-score uint))
    (let
        (
            (current-idx (default-to { current-index: u0 } (map-get? user-snapshot-index { user: user })))
            (next-index (mod (+ (get current-index current-idx) u1) u5))
        )
        (begin
            (map-set reputation-history
                { user: user, snapshot-index: next-index }
                { weighted-score: weighted-score, timestamp: stacks-block-height }
            )
            (map-set user-snapshot-index
                { user: user }
                { current-index: next-index }
            )
            true
        )
    )
)

;; Read-Only Functions

;; Get protocol information
(define-read-only (get-protocol (protocol-id uint))
    (ok (map-get? protocols { protocol-id: protocol-id }))
)

;; Get user's score for a specific protocol
(define-read-only (get-user-protocol-score (user principal) (protocol-id uint))
    (ok (map-get? user-protocol-scores { user: user, protocol-id: protocol-id }))
)

;; Get user's aggregated reputation
(define-read-only (get-user-reputation (user principal))
    (ok (map-get? user-reputation { user: user }))
)

;; Get user's weighted reputation score
(define-read-only (get-weighted-score (user principal))
    (calculate-weighted-score user)
)

;; Get historical snapshot for a user
(define-read-only (get-reputation-history (user principal) (snapshot-index uint))
    (if (< snapshot-index u5)
        (ok (map-get? reputation-history { user: user, snapshot-index: snapshot-index }))
        ERR_INVALID_PARAMETERS
    )
)

;; Get total number of protocols
(define-read-only (get-protocol-count)
    (ok (var-get protocol-count))
)

;; Check if an operator is authorized
(define-read-only (is-authorized-operator (operator principal))
    (default-to false (get authorized (map-get? authorized-operators { operator: operator })))
)

;; Public Functions

;; Register a new protocol (only contract owner)
(define-public (register-protocol (name (string-ascii 50)) (weight uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (and (> weight u0) (<= weight MAX_WEIGHT)) ERR_INVALID_WEIGHT)
        (let
            (
                (new-protocol-id (+ (var-get protocol-count) u1))
            )
            (map-set protocols
                { protocol-id: new-protocol-id }
                {
                    name: name,
                    weight: weight,
                    active: true,
                    registered-at: stacks-block-height
                }
            )
            (var-set protocol-count new-protocol-id)
            (ok new-protocol-id)
        )
    )
)

;; Update protocol weight (only contract owner)
(define-public (update-protocol-weight (protocol-id uint) (new-weight uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (and (> new-weight u0) (<= new-weight MAX_WEIGHT)) ERR_INVALID_WEIGHT)
        (match (map-get? protocols { protocol-id: protocol-id })
            protocol
            (begin
                (map-set protocols
                    { protocol-id: protocol-id }
                    (merge protocol { weight: new-weight })
                )
                (ok true)
            )
            ERR_PROTOCOL_NOT_FOUND
        )
    )
)

;; Toggle protocol active status (only contract owner)
(define-public (toggle-protocol-status (protocol-id uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (match (map-get? protocols { protocol-id: protocol-id })
            protocol
            (begin
                (map-set protocols
                    { protocol-id: protocol-id }
                    (merge protocol { active: (not (get active protocol)) })
                )
                (ok true)
            )
            ERR_PROTOCOL_NOT_FOUND
        )
    )
)

;; Authorize an oracle operator (only contract owner)
(define-public (authorize-operator (operator principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (ok (map-set authorized-operators { operator: operator } { authorized: true }))
    )
)

;; Revoke operator authorization (only contract owner)
(define-public (revoke-operator (operator principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (ok (map-set authorized-operators { operator: operator } { authorized: false }))
    )
)

;; Submit a reputation score for a user on a specific protocol
;; Only authorized operators or contract owner can submit scores
(define-public (submit-score (user principal) (protocol-id uint) (score uint))
    (begin
        (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-authorized-operator tx-sender)) ERR_UNAUTHORIZED)
        (asserts! (and (>= score MIN_SCORE) (<= score MAX_SCORE)) ERR_INVALID_SCORE)

        (match (map-get? protocols { protocol-id: protocol-id })
            protocol
            (begin
                (asserts! (get active protocol) ERR_PROTOCOL_NOT_FOUND)

                ;; Update user-protocol score
                (let
                    (
                        (existing-score (map-get? user-protocol-scores { user: user, protocol-id: protocol-id }))
                        (interaction-count (match existing-score
                            prev (+ (get interaction-count prev) u1)
                            u1
                        ))
                    )
                    (map-set user-protocol-scores
                        { user: user, protocol-id: protocol-id }
                        {
                            score: score,
                            interaction-count: interaction-count,
                            last-updated: stacks-block-height
                        }
                    )

                    ;; Update aggregated reputation
                    (try! (update-user-reputation user protocol-id score (get weight protocol)))
                    (ok true)
                )
            )
            ERR_PROTOCOL_NOT_FOUND
        )
    )
)

;; Update aggregated user reputation after score submission
(define-private (update-user-reputation (user principal) (protocol-id uint) (score uint) (weight uint))
    (let
        (
            (existing-rep (map-get? user-reputation { user: user }))
            (weighted-contribution (* score weight))
        )
        (begin
            (match existing-rep
                rep
                (let
                    (
                        (new-total-score (+ (get total-score rep) score))
                        (new-weighted-score (+ (get weighted-score rep) weighted-contribution))
                        (new-total-interactions (+ (get total-interactions rep) u1))
                    )
                    (begin
                        (map-set user-reputation
                            { user: user }
                            {
                                total-score: new-total-score,
                                weighted-score: new-weighted-score,
                                total-interactions: new-total-interactions,
                                protocols-count: (get protocols-count rep),
                                first-interaction: (get first-interaction rep),
                                last-updated: stacks-block-height
                            }
                        )
                        (update-history user new-weighted-score)
                    )
                )
                ;; First reputation entry for this user
                (begin
                    (map-set user-reputation
                        { user: user }
                        {
                            total-score: score,
                            weighted-score: weighted-contribution,
                            total-interactions: u1,
                            protocols-count: u1,
                            first-interaction: stacks-block-height,
                            last-updated: stacks-block-height
                        }
                    )
                    (update-history user weighted-contribution)
                )
            )
            (ok true)
        )
    )
)

;; Batch submit scores for multiple users (gas optimization)
(define-public (batch-submit-scores
    (users (list 10 principal))
    (protocol-id uint)
    (scores (list 10 uint)))
    (begin
        (asserts! (is-eq (len users) (len scores)) ERR_INVALID_PARAMETERS)
        (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-authorized-operator tx-sender)) ERR_UNAUTHORIZED)
        (ok (map submit-score-helper users (list protocol-id protocol-id protocol-id protocol-id protocol-id protocol-id protocol-id protocol-id protocol-id protocol-id) scores))
    )
)

(define-private (submit-score-helper (user principal) (protocol-id uint) (score uint))
    (match (submit-score user protocol-id score)
        success true
        error false
    )
)
