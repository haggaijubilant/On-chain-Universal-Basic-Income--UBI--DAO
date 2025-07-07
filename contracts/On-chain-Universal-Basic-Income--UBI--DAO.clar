(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-AMOUNT (err u101))
(define-constant ERR-NOT-ELIGIBLE (err u102))
(define-constant ERR-ALREADY-CLAIMED (err u103))
(define-constant ERR-INSUFFICIENT-FUNDS (err u104))
(define-constant ERR-INVALID-PERIOD (err u105))

(define-data-var minimum-contribution uint u1000000)
(define-data-var distribution-period uint u144)
(define-data-var total-contributions uint u0)
(define-data-var last-distribution-height uint u0)
(define-data-var admin principal tx-sender)

(define-map Contributors
    principal
    uint
)
(define-map Recipients
    {
        recipient: principal,
        period: uint,
    }
    {
        claimed: bool,
        amount: uint,
    }
)
(define-map EligibleRecipients
    principal
    bool
)

(define-public (initialize-admin (new-admin principal))
    (begin
        (asserts! (is-eq tx-sender (var-get admin)) ERR-NOT-AUTHORIZED)
        (ok (var-set admin new-admin))
    )
)

(define-public (set-minimum-contribution (amount uint))
    (begin
        (asserts! (is-eq tx-sender (var-get admin)) ERR-NOT-AUTHORIZED)
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)
        (ok (var-set minimum-contribution amount))
    )
)

(define-public (contribute (amount uint))
    (let ((current-contribution (default-to u0 (map-get? Contributors tx-sender))))
        (asserts! (>= amount (var-get minimum-contribution)) ERR-INVALID-AMOUNT)
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        (map-set Contributors tx-sender (+ amount current-contribution))
        (var-set total-contributions (+ (var-get total-contributions) amount))
        (ok amount)
    )
)

(define-public (register-recipient (recipient principal))
    (begin
        (asserts! (is-eq tx-sender (var-get admin)) ERR-NOT-AUTHORIZED)
        (ok (map-set EligibleRecipients recipient true))
    )
)

(define-public (remove-recipient (recipient principal))
    (begin
        (asserts! (is-eq tx-sender (var-get admin)) ERR-NOT-AUTHORIZED)
        (ok (map-delete EligibleRecipients recipient))
    )
)

(define-read-only (get-current-period)
    (let ((current-height burn-block-height))
        (/ current-height (var-get distribution-period))
    )
)

(define-public (claim-ubi)
    (let (
            (current-period (get-current-period))
            (recipient-eligible (default-to false (map-get? EligibleRecipients tx-sender)))
            (claim-status (map-get? Recipients {
                recipient: tx-sender,
                period: current-period,
            }))
            (distribution-amount (/ (var-get total-contributions) u100))
        )
        (asserts! recipient-eligible ERR-NOT-ELIGIBLE)
        (asserts! (is-none claim-status) ERR-ALREADY-CLAIMED)
        (asserts!
            (>= (stx-get-balance (as-contract tx-sender)) distribution-amount)
            ERR-INSUFFICIENT-FUNDS
        )
        (try! (as-contract (stx-transfer? distribution-amount (as-contract tx-sender) tx-sender)))
        (map-set Recipients {
            recipient: tx-sender,
            period: current-period,
        } {
            claimed: true,
            amount: distribution-amount,
        })
        (ok distribution-amount)
    )
)

(define-read-only (get-contribution (contributor principal))
    (ok (default-to u0 (map-get? Contributors contributor)))
)

(define-read-only (get-total-contributions)
    (ok (var-get total-contributions))
)

(define-read-only (is-eligible (recipient principal))
    (ok (default-to false (map-get? EligibleRecipients recipient)))
)

(define-read-only (has-claimed-for-period
        (recipient principal)
        (period uint)
    )
    (ok (is-some (map-get? Recipients {
        recipient: recipient,
        period: period,
    })))
)

(define-public (update-distribution-period (new-period uint))
    (begin
        (asserts! (is-eq tx-sender (var-get admin)) ERR-NOT-AUTHORIZED)
        (asserts! (> new-period u0) ERR-INVALID-PERIOD)
        (ok (var-set distribution-period new-period))
    )
)

(define-public (emergency-withdraw (amount uint))
    (begin
        (asserts! (is-eq tx-sender (var-get admin)) ERR-NOT-AUTHORIZED)
        (asserts! (<= amount (stx-get-balance (as-contract tx-sender)))
            ERR-INSUFFICIENT-FUNDS
        )
        (try! (as-contract (stx-transfer? amount tx-sender (var-get admin))))
        (ok amount)
    )
)
(define-constant ERR-PROPOSAL-NOT-FOUND (err u200))
(define-constant ERR-VOTING-ENDED (err u201))
(define-constant ERR-ALREADY-VOTED (err u202))
(define-constant ERR-PROPOSAL-NOT-PASSED (err u203))
(define-constant ERR-PROPOSAL-ALREADY-EXECUTED (err u204))

(define-data-var proposal-counter uint u0)
(define-data-var voting-period uint u1008)
(define-data-var quorum-threshold uint u51)

(define-map Proposals
    uint
    {
        proposer: principal,
        proposal-type: (string-ascii 20),
        target: principal,
        amount: uint,
        description: (string-ascii 500),
        votes-for: uint,
        votes-against: uint,
        end-height: uint,
        executed: bool,
    }
)

(define-map ProposalVotes
    {
        proposal-id: uint,
        voter: principal,
    }
    {
        vote-weight: uint,
        vote-for: bool,
    }
)

(define-public (create-proposal
        (proposal-type (string-ascii 20))
        (target principal)
        (amount uint)
        (description (string-ascii 500))
    )
    (let (
            (proposal-id (+ (var-get proposal-counter) u1))
            (contributor-balance (default-to u0 (map-get? Contributors tx-sender)))
        )
        (asserts! (> contributor-balance u0) ERR-NOT-AUTHORIZED)
        (map-set Proposals proposal-id {
            proposer: tx-sender,
            proposal-type: proposal-type,
            target: target,
            amount: amount,
            description: description,
            votes-for: u0,
            votes-against: u0,
            end-height: (+ burn-block-height (var-get voting-period)),
            executed: false,
        })
        (var-set proposal-counter proposal-id)
        (ok proposal-id)
    )
)

(define-public (vote-on-proposal
        (proposal-id uint)
        (vote-for bool)
    )
    (let (
            (proposal (unwrap! (map-get? Proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
            (voter-weight (default-to u0 (map-get? Contributors tx-sender)))
            (existing-vote (map-get? ProposalVotes {
                proposal-id: proposal-id,
                voter: tx-sender,
            }))
        )
        (asserts! (> voter-weight u0) ERR-NOT-AUTHORIZED)
        (asserts! (< burn-block-height (get end-height proposal))
            ERR-VOTING-ENDED
        )
        (asserts! (is-none existing-vote) ERR-ALREADY-VOTED)
        (map-set ProposalVotes {
            proposal-id: proposal-id,
            voter: tx-sender,
        } {
            vote-weight: voter-weight,
            vote-for: vote-for,
        })
        (map-set Proposals proposal-id
            (merge proposal {
                votes-for: (if vote-for
                    (+ (get votes-for proposal) voter-weight)
                    (get votes-for proposal)
                ),
                votes-against: (if vote-for
                    (get votes-against proposal)
                    (+ (get votes-against proposal) voter-weight)
                ),
            })
        )
        (ok true)
    )
)

(define-public (execute-proposal (proposal-id uint))
    (let (
            (proposal (unwrap! (map-get? Proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
            (total-votes (+ (get votes-for proposal) (get votes-against proposal)))
            (total-contrib (var-get total-contributions))
            (quorum-met (>= (* total-votes u100) (* total-contrib (var-get quorum-threshold))))
            (proposal-passed (> (get votes-for proposal) (get votes-against proposal)))
        )
        (asserts! (>= burn-block-height (get end-height proposal))
            ERR-VOTING-ENDED
        )
        (asserts! (not (get executed proposal)) ERR-PROPOSAL-ALREADY-EXECUTED)
        (asserts! quorum-met ERR-INSUFFICIENT-FUNDS)
        (asserts! proposal-passed ERR-PROPOSAL-NOT-PASSED)
        (map-set Proposals proposal-id (merge proposal { executed: true }))
        (if (is-eq (get proposal-type proposal) "add-recipient")
            (begin
                (try! (register-recipient (get target proposal)))
                (ok true)
            )
            (if (is-eq (get proposal-type proposal) "remove-recipient")
                (begin
                    (try! (remove-recipient (get target proposal)))
                    (ok true)
                )
                (ok true)
            )
        )
    )
)

(define-read-only (get-proposal (proposal-id uint))
    (ok (map-get? Proposals proposal-id))
)

(define-read-only (get-vote
        (proposal-id uint)
        (voter principal)
    )
    (ok (map-get? ProposalVotes {
        proposal-id: proposal-id,
        voter: voter,
    }))
)
(define-constant ERR-NO-STAKE (err u300))
(define-constant ERR-INSUFFICIENT-STAKE (err u301))
(define-constant ERR-COOLDOWN-ACTIVE (err u302))
(define-constant ERR-NO-REWARDS (err u303))

(define-data-var reward-rate uint u5)
(define-data-var total-staked uint u0)
(define-data-var reward-pool uint u0)
(define-data-var unstake-cooldown uint u144)

(define-map Stakes
    principal
    {
        amount: uint,
        stake-height: uint,
        last-claim-height: uint,
        unstake-requested: bool,
        unstake-height: uint,
    }
)

(define-map StakeRewards
    principal
    uint
)

(define-public (stake-tokens (amount uint))
    (let (
            (contributor-balance (default-to u0 (map-get? Contributors tx-sender)))
            (existing-stake (map-get? Stakes tx-sender))
        )
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)
        (asserts! (<= amount contributor-balance) ERR-INSUFFICIENT-FUNDS)
        (match existing-stake
            stake-data (map-set Stakes tx-sender {
                amount: (+ (get amount stake-data) amount),
                stake-height: (get stake-height stake-data),
                last-claim-height: burn-block-height,
                unstake-requested: false,
                unstake-height: u0,
            })
            (map-set Stakes tx-sender {
                amount: amount,
                stake-height: burn-block-height,
                last-claim-height: burn-block-height,
                unstake-requested: false,
                unstake-height: u0,
            })
        )
        (var-set total-staked (+ (var-get total-staked) amount))
        (ok amount)
    )
)

(define-public (request-unstake)
    (let ((stake-data (unwrap! (map-get? Stakes tx-sender) ERR-NO-STAKE)))
        (asserts! (> (get amount stake-data) u0) ERR-NO-STAKE)
        (asserts! (not (get unstake-requested stake-data)) ERR-COOLDOWN-ACTIVE)
        (map-set Stakes tx-sender
            (merge stake-data {
                unstake-requested: true,
                unstake-height: burn-block-height,
            })
        )
        (ok true)
    )
)

(define-public (complete-unstake)
    (let (
            (stake-data (unwrap! (map-get? Stakes tx-sender) ERR-NO-STAKE))
            (stake-amount (get amount stake-data))
        )
        (asserts! (get unstake-requested stake-data) ERR-COOLDOWN-ACTIVE)
        (asserts!
            (>= burn-block-height
                (+ (get unstake-height stake-data) (var-get unstake-cooldown))
            )
            ERR-COOLDOWN-ACTIVE
        )
        (map-delete Stakes tx-sender)
        (var-set total-staked (- (var-get total-staked) stake-amount))
        (ok stake-amount)
    )
)

(define-public (claim-staking-rewards)
    (let (
            (stake-data (unwrap! (map-get? Stakes tx-sender) ERR-NO-STAKE))
            (blocks-staked (- burn-block-height (get last-claim-height stake-data)))
            (reward-amount (/ (* (get amount stake-data) blocks-staked (var-get reward-rate))
                u10000
            ))
        )
        (asserts! (> reward-amount u0) ERR-NO-REWARDS)
        (asserts! (<= reward-amount (var-get reward-pool)) ERR-INSUFFICIENT-FUNDS)
        (map-set Stakes tx-sender
            (merge stake-data { last-claim-height: burn-block-height })
        )
        (let ((current-rewards (default-to u0 (map-get? StakeRewards tx-sender))))
            (map-set StakeRewards tx-sender (+ current-rewards reward-amount))
            (var-set reward-pool (- (var-get reward-pool) reward-amount))
            (ok reward-amount)
        )
    )
)

(define-public (fund-reward-pool (amount uint))
    (begin
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        (var-set reward-pool (+ (var-get reward-pool) amount))
        (ok amount)
    )
)

(define-public (withdraw-rewards)
    (let ((reward-balance (default-to u0 (map-get? StakeRewards tx-sender))))
        (asserts! (> reward-balance u0) ERR-NO-REWARDS)
        (map-delete StakeRewards tx-sender)
        (try! (as-contract (stx-transfer? reward-balance tx-sender tx-sender)))
        (ok reward-balance)
    )
)

(define-read-only (get-stake-info (staker principal))
    (ok (map-get? Stakes staker))
)

(define-read-only (get-pending-rewards (staker principal))
    (match (map-get? Stakes staker)
        stake-data (let (
                (blocks-staked (- burn-block-height (get last-claim-height stake-data)))
                (reward-amount (/
                    (* (get amount stake-data) blocks-staked
                        (var-get reward-rate)
                    )
                    u10000
                ))
            )
            (ok reward-amount)
        )
        (ok u0)
    )
)

(define-read-only (get-reward-balance (staker principal))
    (ok (default-to u0 (map-get? StakeRewards staker)))
)

(define-read-only (get-total-staked)
    (ok (var-get total-staked))
)
