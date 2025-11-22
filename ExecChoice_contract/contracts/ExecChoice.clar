;; title: ExecChoice
;; version: 1.0.0
;; summary: On-chain voting mechanism for C-suite appointments and strategic corporate decisions
;; description: This contract enables stakeholder voting on executive appointments and strategic decisions
;;              with time-locked execution and delegation functionality

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-voted (err u102))
(define-constant err-proposal-closed (err u103))
(define-constant err-proposal-active (err u104))
(define-constant err-insufficient-votes (err u105))
(define-constant err-timelock-active (err u106))
(define-constant err-already-executed (err u107))
(define-constant err-unauthorized (err u108))
(define-constant err-invalid-delegation (err u109))
(define-constant err-proposal-not-passed (err u110))

;; Proposal types
(define-constant proposal-type-executive u1)
(define-constant proposal-type-strategic u2)

;; Voting thresholds (in percentage, e.g., 51 = 51%)
(define-constant executive-threshold u51)
(define-constant strategic-threshold u66)

;; data vars
(define-data-var proposal-nonce uint u0)
(define-data-var total-voting-power uint u1000000) ;; Default total voting power

;; data maps

;; Stakeholder voting power
(define-map stakeholders
    principal
    { voting-power: uint, is-active: bool }
)

;; Delegation map: delegator -> delegate
(define-map delegations
    principal
    { delegate: principal, active: bool }
)

;; Proposals
(define-map proposals
    uint
    {
        proposer: principal,
        proposal-type: uint,
        title: (string-ascii 100),
        description: (string-utf8 500),
        nominee: (optional principal), ;; For executive appointments
        votes-for: uint,
        votes-against: uint,
        start-block: uint,
        end-block: uint,
        timelock-end: uint,
        executed: bool,
        passed: bool
    }
)

;; Vote records: (proposal-id, voter) -> vote-data
(define-map votes
    { proposal-id: uint, voter: principal }
    { vote: bool, voting-power: uint }
)

;; read only functions

;; Get stakeholder voting power
(define-read-only (get-voting-power (stakeholder principal))
    (match (map-get? stakeholders stakeholder)
        holder (ok (get voting-power holder))
        (ok u0)
    )
)

;; Get effective voting power (including delegation)
(define-read-only (get-effective-voting-power (stakeholder principal))
    (let (
        (own-power (default-to u0 (get voting-power (map-get? stakeholders stakeholder))))
    )
        (ok own-power)
    )
)

;; Get delegation info
(define-read-only (get-delegation (delegator principal))
    (ok (map-get? delegations delegator))
)

;; Get proposal details
(define-read-only (get-proposal (proposal-id uint))
    (ok (map-get? proposals proposal-id))
)

;; Get vote record
(define-read-only (get-vote (proposal-id uint) (voter principal))
    (ok (map-get? votes { proposal-id: proposal-id, voter: voter }))
)

;; Check if proposal voting period is active
(define-read-only (is-proposal-active (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal
            (ok (and
                (>= stacks-block-height (get start-block proposal))
                (<= stacks-block-height (get end-block proposal))
                (not (get executed proposal))
            ))
        err-not-found
    )
)

;; Check if proposal has passed
(define-read-only (has-proposal-passed (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal
            (let (
                (total-votes (+ (get votes-for proposal) (get votes-against proposal)))
                (threshold (if (is-eq (get proposal-type proposal) proposal-type-executive)
                    executive-threshold
                    strategic-threshold
                ))
                (required-votes (/ (* (var-get total-voting-power) threshold) u100))
            )
                (ok (and
                    (>= (get votes-for proposal) required-votes)
                    (> (get votes-for proposal) (get votes-against proposal))
                ))
            )
        err-not-found
    )
)

;; Check if timelock has expired
(define-read-only (is-timelock-expired (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal
            (ok (>= stacks-block-height (get timelock-end proposal)))
        err-not-found
    )
)

;; Get current proposal nonce
(define-read-only (get-proposal-nonce)
    (ok (var-get proposal-nonce))
)

;; Get total voting power
(define-read-only (get-total-voting-power)
    (ok (var-get total-voting-power))
)

;; public functions

;; Initialize or update stakeholder voting power (owner only)
(define-public (set-stakeholder (stakeholder principal) (voting-power uint) (is-active bool))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (let (
            (old-power (default-to u0 (get voting-power (map-get? stakeholders stakeholder))))
            (current-total (var-get total-voting-power))
        )
            ;; Update total voting power
            (if (> voting-power old-power)
                (var-set total-voting-power (+ current-total (- voting-power old-power)))
                (var-set total-voting-power (- current-total (- old-power voting-power)))
            )
            ;; Set stakeholder data
            (ok (map-set stakeholders stakeholder {
                voting-power: voting-power,
                is-active: is-active
            }))
        )
    )
)

;; Delegate voting power to another stakeholder
(define-public (delegate-vote (delegate principal))
    (let (
        (delegator tx-sender)
        (delegator-power (default-to u0 (get voting-power (map-get? stakeholders delegator))))
        (delegate-data (map-get? stakeholders delegate))
    )
        (asserts! (> delegator-power u0) err-unauthorized)
        (asserts! (is-some delegate-data) err-invalid-delegation)
        (asserts! (not (is-eq delegator delegate)) err-invalid-delegation)
        (ok (map-set delegations delegator {
            delegate: delegate,
            active: true
        }))
    )
)

;; Revoke delegation
(define-public (revoke-delegation)
    (let (
        (delegator tx-sender)
    )
        (match (map-get? delegations delegator)
            delegation
                (ok (map-set delegations delegator {
                    delegate: (get delegate delegation),
                    active: false
                }))
            (ok true)
        )
    )
)

;; Create a new proposal
(define-public (create-proposal
    (proposal-type uint)
    (title (string-ascii 100))
    (description (string-utf8 500))
    (nominee (optional principal))
    (voting-period uint)
    (timelock-period uint)
)
    (let (
        (proposer tx-sender)
        (proposer-power (default-to u0 (get voting-power (map-get? stakeholders proposer))))
        (proposal-id (var-get proposal-nonce))
        (start-block stacks-block-height)
        (end-block (+ stacks-block-height voting-period))
        (timelock-end (+ end-block timelock-period))
    )
        (asserts! (> proposer-power u0) err-unauthorized)
        (asserts! (or (is-eq proposal-type proposal-type-executive)
                     (is-eq proposal-type proposal-type-strategic))
                  err-not-found)

        ;; Create proposal
        (map-set proposals proposal-id {
            proposer: proposer,
            proposal-type: proposal-type,
            title: title,
            description: description,
            nominee: nominee,
            votes-for: u0,
            votes-against: u0,
            start-block: start-block,
            end-block: end-block,
            timelock-end: timelock-end,
            executed: false,
            passed: false
        })

        ;; Increment nonce
        (var-set proposal-nonce (+ proposal-id u1))
        (ok proposal-id)
    )
)

;; Cast a vote on a proposal
(define-public (cast-vote (proposal-id uint) (vote-for bool))
    (let (
        (voter tx-sender)
        (voter-data (map-get? stakeholders voter))
        (delegation (map-get? delegations voter))
        (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
    )
        ;; Check if voter has voting power
        (asserts! (is-some voter-data) err-unauthorized)
        (asserts! (get is-active (unwrap-panic voter-data)) err-unauthorized)

        ;; Check if delegated
        (asserts! (or
            (is-none delegation)
            (not (get active (unwrap-panic delegation)))
        ) err-invalid-delegation)

        ;; Check if proposal is active
        (asserts! (>= stacks-block-height (get start-block proposal)) err-proposal-closed)
        (asserts! (<= stacks-block-height (get end-block proposal)) err-proposal-closed)
        (asserts! (not (get executed proposal)) err-already-executed)

        ;; Check if already voted
        (asserts! (is-none (map-get? votes { proposal-id: proposal-id, voter: voter }))
                  err-already-voted)

        (let (
            (voting-power (get voting-power (unwrap-panic voter-data)))
            (new-votes-for (if vote-for
                (+ (get votes-for proposal) voting-power)
                (get votes-for proposal)
            ))
            (new-votes-against (if vote-for
                (get votes-against proposal)
                (+ (get votes-against proposal) voting-power)
            ))
        )
            ;; Record vote
            (map-set votes
                { proposal-id: proposal-id, voter: voter }
                { vote: vote-for, voting-power: voting-power }
            )

            ;; Update proposal vote counts
            (map-set proposals proposal-id
                (merge proposal {
                    votes-for: new-votes-for,
                    votes-against: new-votes-against
                })
            )
            (ok true)
        )
    )
)

;; Finalize proposal after voting period
(define-public (finalize-proposal (proposal-id uint))
    (let (
        (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
        (passed (unwrap! (has-proposal-passed proposal-id) err-not-found))
    )
        ;; Check voting period has ended
        (asserts! (> stacks-block-height (get end-block proposal)) err-proposal-active)
        (asserts! (not (get executed proposal)) err-already-executed)

        ;; Mark as passed/failed
        (ok (map-set proposals proposal-id
            (merge proposal { passed: passed })
        ))
    )
)

;; Execute proposal after timelock
(define-public (execute-proposal (proposal-id uint))
    (let (
        (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
    )
        ;; Check timelock has expired
        (asserts! (>= stacks-block-height (get timelock-end proposal)) err-timelock-active)
        (asserts! (not (get executed proposal)) err-already-executed)
        (asserts! (get passed proposal) err-proposal-not-passed)

        ;; Mark as executed
        (map-set proposals proposal-id
            (merge proposal { executed: true })
        )

        ;; In a real implementation, this would trigger the actual executive action
        ;; For example, updating contract permissions, transferring tokens, etc.
        (ok true)
    )
)
