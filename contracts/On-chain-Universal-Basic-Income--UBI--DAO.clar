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
        (unwrap-panic (update-contributor-profile tx-sender amount))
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
            (base-weight (default-to u0 (map-get? Contributors tx-sender)))
            (weighted-power (unwrap! (get-weighted-voting-power tx-sender) ERR-NOT-AUTHORIZED))
            (voter-weight (if (> weighted-power u0)
                weighted-power
                base-weight
            ))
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
        (unwrap-panic (increment-governance-participation tx-sender))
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

(define-constant ERR-PROJECT-NOT-FOUND (err u400))
(define-constant ERR-MILESTONE-NOT-FOUND (err u401))
(define-constant ERR-MILESTONE-ALREADY-SUBMITTED (err u402))
(define-constant ERR-MILESTONE-NOT-APPROVED (err u403))
(define-constant ERR-PROJECT-COMPLETED (err u404))
(define-constant ERR-INVALID-MILESTONE (err u405))

(define-data-var project-counter uint u0)
(define-data-var milestone-voting-period uint u144)

(define-map Projects
    uint
    {
        owner: principal,
        title: (string-ascii 100),
        description: (string-ascii 500),
        total-funding: uint,
        milestone-count: uint,
        approved-milestones: uint,
        completed: bool,
        created-height: uint,
    }
)

(define-map Milestones
    {
        project-id: uint,
        milestone-id: uint,
    }
    {
        description: (string-ascii 300),
        funding-amount: uint,
        submitted: bool,
        approved: bool,
        votes-for: uint,
        votes-against: uint,
        vote-end-height: uint,
        funded: bool,
    }
)

(define-map MilestoneVotes
    {
        project-id: uint,
        milestone-id: uint,
        voter: principal,
    }
    bool
)

(define-public (create-project
        (title (string-ascii 100))
        (description (string-ascii 500))
        (milestone-descriptions (list 10 (string-ascii 300)))
        (milestone-amounts (list 10 uint))
    )
    (let (
            (project-id (+ (var-get project-counter) u1))
            (total-amount (fold + milestone-amounts u0))
            (milestone-count (len milestone-descriptions))
        )
        (asserts! (is-eq milestone-count (len milestone-amounts))
            ERR-INVALID-MILESTONE
        )
        (asserts! (> milestone-count u0) ERR-INVALID-MILESTONE)
        (asserts! (> total-amount u0) ERR-INVALID-AMOUNT)
        (map-set Projects project-id {
            owner: tx-sender,
            title: title,
            description: description,
            total-funding: total-amount,
            milestone-count: milestone-count,
            approved-milestones: u0,
            completed: false,
            created-height: burn-block-height,
        })
        (fold create-milestone-entry
            (zip milestone-descriptions milestone-amounts) {
            project-id: project-id,
            current-milestone: u0,
        })
        (var-set project-counter project-id)
        (ok project-id)
    )
)

(define-private (create-milestone-entry
        (milestone-data {
            description: (string-ascii 300),
            amount: uint,
        })
        (acc {
            project-id: uint,
            current-milestone: uint,
        })
    )
    (let ((milestone-id (+ (get current-milestone acc) u1)))
        (map-set Milestones {
            project-id: (get project-id acc),
            milestone-id: milestone-id,
        } {
            description: (get description milestone-data),
            funding-amount: (get amount milestone-data),
            submitted: false,
            approved: false,
            votes-for: u0,
            votes-against: u0,
            vote-end-height: u0,
            funded: false,
        })
        {
            project-id: (get project-id acc),
            current-milestone: milestone-id,
        }
    )
)

(define-private (zip
        (list-a (list 10 (string-ascii 300)))
        (list-b (list 10 uint))
    )
    (map combine-lists list-a list-b)
)

(define-private (combine-lists
        (a (string-ascii 300))
        (b uint)
    )
    {
        description: a,
        amount: b,
    }
)

(define-public (submit-milestone
        (project-id uint)
        (milestone-id uint)
    )
    (let (
            (project (unwrap! (map-get? Projects project-id) ERR-PROJECT-NOT-FOUND))
            (milestone (unwrap!
                (map-get? Milestones {
                    project-id: project-id,
                    milestone-id: milestone-id,
                })
                ERR-MILESTONE-NOT-FOUND
            ))
        )
        (asserts! (is-eq tx-sender (get owner project)) ERR-NOT-AUTHORIZED)
        (asserts! (not (get completed project)) ERR-PROJECT-COMPLETED)
        (asserts! (not (get submitted milestone)) ERR-MILESTONE-ALREADY-SUBMITTED)
        (asserts! (is-eq milestone-id (+ (get approved-milestones project) u1))
            ERR-INVALID-MILESTONE
        )
        (map-set Milestones {
            project-id: project-id,
            milestone-id: milestone-id,
        }
            (merge milestone {
                submitted: true,
                vote-end-height: (+ burn-block-height (var-get milestone-voting-period)),
            })
        )
        (ok true)
    )
)

(define-public (vote-milestone
        (project-id uint)
        (milestone-id uint)
        (approve bool)
    )
    (let (
            (milestone (unwrap!
                (map-get? Milestones {
                    project-id: project-id,
                    milestone-id: milestone-id,
                })
                ERR-MILESTONE-NOT-FOUND
            ))
            (base-weight (default-to u0 (map-get? Contributors tx-sender)))
            (weighted-power (unwrap! (get-weighted-voting-power tx-sender) ERR-NOT-AUTHORIZED))
            (voter-weight (if (> weighted-power u0)
                weighted-power
                base-weight
            ))
            (existing-vote (map-get? MilestoneVotes {
                project-id: project-id,
                milestone-id: milestone-id,
                voter: tx-sender,
            }))
        )
        (asserts! (> voter-weight u0) ERR-NOT-AUTHORIZED)
        (asserts! (get submitted milestone) ERR-MILESTONE-NOT-FOUND)
        (asserts! (< burn-block-height (get vote-end-height milestone))
            ERR-VOTING-ENDED
        )
        (asserts! (is-none existing-vote) ERR-ALREADY-VOTED)
        (map-set MilestoneVotes {
            project-id: project-id,
            milestone-id: milestone-id,
            voter: tx-sender,
        }
            approve
        )
        (map-set Milestones {
            project-id: project-id,
            milestone-id: milestone-id,
        }
            (merge milestone {
                votes-for: (if approve
                    (+ (get votes-for milestone) voter-weight)
                    (get votes-for milestone)
                ),
                votes-against: (if approve
                    (get votes-against milestone)
                    (+ (get votes-against milestone) voter-weight)
                ),
            })
        )
        (unwrap-panic (increment-project-support tx-sender))
        (ok true)
    )
)

(define-public (finalize-milestone
        (project-id uint)
        (milestone-id uint)
    )
    (let (
            (project (unwrap! (map-get? Projects project-id) ERR-PROJECT-NOT-FOUND))
            (milestone (unwrap!
                (map-get? Milestones {
                    project-id: project-id,
                    milestone-id: milestone-id,
                })
                ERR-MILESTONE-NOT-FOUND
            ))
            (total-votes (+ (get votes-for milestone) (get votes-against milestone)))
            (total-contrib (var-get total-contributions))
            (quorum-met (>= (* total-votes u100) (* total-contrib u30)))
            (milestone-approved (> (get votes-for milestone) (get votes-against milestone)))
        )
        (asserts! (get submitted milestone) ERR-MILESTONE-NOT-FOUND)
        (asserts! (>= burn-block-height (get vote-end-height milestone))
            ERR-VOTING-ENDED
        )
        (asserts! quorum-met ERR-INSUFFICIENT-FUNDS)
        (if milestone-approved
            (begin
                (map-set Milestones {
                    project-id: project-id,
                    milestone-id: milestone-id,
                }
                    (merge milestone {
                        approved: true,
                        funded: true,
                    })
                )
                (try! (as-contract (stx-transfer? (get funding-amount milestone) tx-sender
                    (get owner project)
                )))
                (let ((updated-project (merge project {
                        approved-milestones: (+ (get approved-milestones project) u1),
                        completed: (is-eq (+ (get approved-milestones project) u1)
                            (get milestone-count project)
                        ),
                    })))
                    (map-set Projects project-id updated-project)
                    (ok true)
                )
            )
            (begin
                (map-set Milestones {
                    project-id: project-id,
                    milestone-id: milestone-id,
                }
                    (merge milestone { approved: false })
                )
                (ok false)
            )
        )
    )
)

(define-read-only (get-project (project-id uint))
    (ok (map-get? Projects project-id))
)

(define-read-only (get-milestone
        (project-id uint)
        (milestone-id uint)
    )
    (ok (map-get? Milestones {
        project-id: project-id,
        milestone-id: milestone-id,
    }))
)

(define-read-only (get-milestone-vote
        (project-id uint)
        (milestone-id uint)
        (voter principal)
    )
    (ok (map-get? MilestoneVotes {
        project-id: project-id,
        milestone-id: milestone-id,
        voter: voter,
    }))
)

(define-read-only (get-project-count)
    (ok (var-get project-counter))
)

(define-constant ERR-MULTIPLIER-NOT-FOUND (err u500))
(define-constant ERR-INVALID-CONTRIBUTION-WINDOW (err u501))
(define-constant ERR-IMPACT-CALCULATION-ERROR (err u502))

(define-data-var base-multiplier uint u100)
(define-data-var max-multiplier uint u300)
(define-data-var contribution-window uint u1008)
(define-data-var impact-decay-rate uint u5)

(define-map ContributorProfiles
    principal
    {
        total-contributions: uint,
        contribution-periods: uint,
        first-contribution-height: uint,
        last-contribution-height: uint,
        consistency-score: uint,
        impact-multiplier: uint,
        governance-participation: uint,
        project-support-count: uint,
    }
)

(define-map ContributionHistory
    {
        contributor: principal,
        period: uint,
    }
    {
        amount: uint,
        height: uint,
        multiplier-applied: uint,
    }
)

(define-map ImpactMetrics
    principal
    {
        weighted-voting-power: uint,
        effective-contributions: uint,
        community-reputation: uint,
        last-updated-height: uint,
    }
)

(define-public (update-contributor-profile
        (contributor principal)
        (contribution-amount uint)
    )
    (let (
            (current-period (get-current-period))
            (existing-profile (map-get? ContributorProfiles contributor))
            (contribution-history (map-get? ContributionHistory {
                contributor: contributor,
                period: current-period,
            }))
        )
        (begin
            (match existing-profile
                profile (let (
                        (periods-active (if (is-none contribution-history)
                            (+ (get contribution-periods profile) u1)
                            (get contribution-periods profile)
                        ))
                        (new-total (+ (get total-contributions profile) contribution-amount))
                        (consistency (calculate-consistency-score
                            (get first-contribution-height profile)
                            burn-block-height periods-active
                        ))
                        (new-multiplier (calculate-impact-multiplier consistency periods-active))
                    )
                    (map-set ContributorProfiles contributor {
                        total-contributions: new-total,
                        contribution-periods: periods-active,
                        first-contribution-height: (get first-contribution-height profile),
                        last-contribution-height: burn-block-height,
                        consistency-score: consistency,
                        impact-multiplier: new-multiplier,
                        governance-participation: (get governance-participation profile),
                        project-support-count: (get project-support-count profile),
                    })
                    (unwrap-panic (update-impact-metrics contributor new-total new-multiplier))
                )
                (let ((initial-multiplier (var-get base-multiplier)))
                    (map-set ContributorProfiles contributor {
                        total-contributions: contribution-amount,
                        contribution-periods: u1,
                        first-contribution-height: burn-block-height,
                        last-contribution-height: burn-block-height,
                        consistency-score: u100,
                        impact-multiplier: initial-multiplier,
                        governance-participation: u0,
                        project-support-count: u0,
                    })
                    (unwrap-panic (update-impact-metrics contributor contribution-amount
                        initial-multiplier
                    ))
                )
            )
            (unwrap-panic (record-contribution-history contributor current-period
                contribution-amount
            ))
            (ok true)
        )
    )
)

(define-private (calculate-consistency-score
        (first-height uint)
        (current-height uint)
        (active-periods uint)
    )
    (let (
            (total-possible-periods (/ (- current-height first-height) (var-get distribution-period)))
            (consistency-ratio (if (> total-possible-periods u0)
                (/ (* active-periods u100) total-possible-periods)
                u100
            ))
        )
        (if (> consistency-ratio u100)
            u100
            consistency-ratio
        )
    )
)

(define-private (calculate-impact-multiplier
        (consistency uint)
        (periods-active uint)
    )
    (let (
            (consistency-bonus (/ (* consistency u50) u100))
            (longevity-bonus (if (> periods-active u10)
                u50
                (/ (* periods-active u5) u1)
            ))
            (total-bonus (+ consistency-bonus longevity-bonus))
            (final-multiplier (+ (var-get base-multiplier) total-bonus))
        )
        (if (> final-multiplier (var-get max-multiplier))
            (var-get max-multiplier)
            final-multiplier
        )
    )
)

(define-private (update-impact-metrics
        (contributor principal)
        (total-contrib uint)
        (multiplier uint)
    )
    (let (
            (effective-contrib (/ (* total-contrib multiplier) u100))
            (weighted-power (/ (* total-contrib multiplier) u100))
        )
        (map-set ImpactMetrics contributor {
            weighted-voting-power: weighted-power,
            effective-contributions: effective-contrib,
            community-reputation: (calculate-reputation-score contributor),
            last-updated-height: burn-block-height,
        })
        (ok true)
    )
)

(define-private (calculate-reputation-score (contributor principal))
    (match (map-get? ContributorProfiles contributor)
        profile (let (
                (governance-weight (/ (* (get governance-participation profile) u30) u100))
                (project-weight (/ (* (get project-support-count profile) u20) u100))
                (consistency-weight (/ (* (get consistency-score profile) u50) u100))
            )
            (+ governance-weight (+ project-weight consistency-weight))
        )
        u0
    )
)

(define-private (record-contribution-history
        (contributor principal)
        (period uint)
        (amount uint)
    )
    (let ((current-multiplier (get-contributor-multiplier contributor)))
        (map-set ContributionHistory {
            contributor: contributor,
            period: period,
        } {
            amount: amount,
            height: burn-block-height,
            multiplier-applied: current-multiplier,
        })
        (ok true)
    )
)

(define-public (increment-governance-participation (participant principal))
    (match (map-get? ContributorProfiles participant)
        profile (begin
            (map-set ContributorProfiles participant
                (merge profile { governance-participation: (+ (get governance-participation profile) u1) })
            )
            (unwrap-panic (update-impact-metrics participant (get total-contributions profile)
                (get impact-multiplier profile)
            ))
            (ok true)
        )
        ERR-MULTIPLIER-NOT-FOUND
    )
)

(define-public (increment-project-support (supporter principal))
    (match (map-get? ContributorProfiles supporter)
        profile (begin
            (map-set ContributorProfiles supporter
                (merge profile { project-support-count: (+ (get project-support-count profile) u1) })
            )
            (unwrap-panic (update-impact-metrics supporter (get total-contributions profile)
                (get impact-multiplier profile)
            ))
            (ok true)
        )
        ERR-MULTIPLIER-NOT-FOUND
    )
)

(define-public (get-weighted-voting-power (voter principal))
    (match (map-get? ImpactMetrics voter)
        metrics (ok (get weighted-voting-power metrics))
        (ok u0)
    )
)

(define-public (get-effective-contribution-amount (contributor principal))
    (match (map-get? ImpactMetrics contributor)
        metrics (ok (get effective-contributions metrics))
        (ok u0)
    )
)

(define-read-only (get-contributor-multiplier (contributor principal))
    (match (map-get? ContributorProfiles contributor)
        profile (get impact-multiplier profile)
        (var-get base-multiplier)
    )
)

(define-read-only (get-contributor-profile (contributor principal))
    (ok (map-get? ContributorProfiles contributor))
)

(define-read-only (get-contribution-history
        (contributor principal)
        (period uint)
    )
    (ok (map-get? ContributionHistory {
        contributor: contributor,
        period: period,
    }))
)

(define-read-only (get-impact-metrics (contributor principal))
    (ok (map-get? ImpactMetrics contributor))
)

(define-read-only (get-community-reputation (contributor principal))
    (match (map-get? ImpactMetrics contributor)
        metrics (ok (get community-reputation metrics))
        (ok u0)
    )
)

(define-public (update-multiplier-settings
        (new-base uint)
        (new-max uint)
        (new-window uint)
        (new-decay uint)
    )
    (begin
        (asserts! (is-eq tx-sender (var-get admin)) ERR-NOT-AUTHORIZED)
        (asserts! (> new-base u0) ERR-INVALID-AMOUNT)
        (asserts! (> new-max new-base) ERR-INVALID-AMOUNT)
        (asserts! (> new-window u0) ERR-INVALID-CONTRIBUTION-WINDOW)
        (var-set base-multiplier new-base)
        (var-set max-multiplier new-max)
        (var-set contribution-window new-window)
        (var-set impact-decay-rate new-decay)
        (ok true)
    )
)

(define-constant ERR-INVALID-LOCK-PERIOD (err u600))
(define-constant ERR-VESTING-NOT-FOUND (err u601))
(define-constant ERR-VESTING-STILL-LOCKED (err u602))
(define-constant ERR-INSUFFICIENT-VESTED-BALANCE (err u603))
(define-constant ERR-EARLY-WITHDRAWAL-PENALTY (err u604))

(define-data-var short-lock-period uint u2160)
(define-data-var medium-lock-period uint u4320)
(define-data-var long-lock-period uint u8640)
(define-data-var short-lock-multiplier uint u125)
(define-data-var medium-lock-multiplier uint u175)
(define-data-var long-lock-multiplier uint u250)
(define-data-var early-withdrawal-penalty uint u20)
(define-data-var vesting-counter uint u0)

(define-map VestingSchedules
    uint
    {
        beneficiary: principal,
        total-amount: uint,
        vested-amount: uint,
        claimed-amount: uint,
        start-height: uint,
        cliff-height: uint,
        end-height: uint,
        lock-multiplier: uint,
        is-active: bool,
    }
)

(define-map UserVestingIds
    principal
    (list 10 uint)
)

(define-map VestingRewards
    principal
    uint
)

(define-public (create-vesting-schedule
        (amount uint)
        (lock-duration uint)
    )
    (let (
            (vesting-id (+ (var-get vesting-counter) u1))
            (current-contribution (default-to u0 (map-get? Contributors tx-sender)))
            (lock-multiplier (get-lock-multiplier lock-duration))
            (cliff-height (+ burn-block-height lock-duration))
            (end-height (+ cliff-height (/ lock-duration u4)))
        )
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)
        (asserts! (> lock-multiplier u0) ERR-INVALID-LOCK-PERIOD)
        (asserts! (<= amount current-contribution) ERR-INSUFFICIENT-FUNDS)
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        (map-set VestingSchedules vesting-id {
            beneficiary: tx-sender,
            total-amount: amount,
            vested-amount: u0,
            claimed-amount: u0,
            start-height: burn-block-height,
            cliff-height: cliff-height,
            end-height: end-height,
            lock-multiplier: lock-multiplier,
            is-active: true,
        })
        (let ((current-ids (default-to (list) (map-get? UserVestingIds tx-sender))))
            (map-set UserVestingIds tx-sender
                (unwrap-panic (as-max-len? (append current-ids vesting-id) u10))
            )
        )
        (var-set vesting-counter vesting-id)
        (ok vesting-id)
    )
)

(define-private (get-lock-multiplier (duration uint))
    (if (is-eq duration (var-get short-lock-period))
        (var-get short-lock-multiplier)
        (if (is-eq duration (var-get medium-lock-period))
            (var-get medium-lock-multiplier)
            (if (is-eq duration (var-get long-lock-period))
                (var-get long-lock-multiplier)
                u0
            )
        )
    )
)

(define-public (claim-vested-tokens (vesting-id uint))
    (let (
            (vesting-schedule (unwrap! (map-get? VestingSchedules vesting-id) ERR-VESTING-NOT-FOUND))
            (available-amount (get-vested-amount vesting-id))
            (bonus-amount (calculate-vesting-bonus vesting-schedule available-amount))
        )
        (asserts! (is-eq tx-sender (get beneficiary vesting-schedule))
            ERR-NOT-AUTHORIZED
        )
        (asserts! (get is-active vesting-schedule) ERR-VESTING-NOT-FOUND)
        (asserts! (>= burn-block-height (get cliff-height vesting-schedule))
            ERR-VESTING-STILL-LOCKED
        )
        (asserts! (> available-amount u0) ERR-INSUFFICIENT-VESTED-BALANCE)
        (map-set VestingSchedules vesting-id
            (merge vesting-schedule {
                claimed-amount: (+ (get claimed-amount vesting-schedule) available-amount),
                vested-amount: (+ (get vested-amount vesting-schedule) available-amount),
            })
        )
        (try! (as-contract (stx-transfer? available-amount tx-sender tx-sender)))
        (let ((current-rewards (default-to u0 (map-get? VestingRewards tx-sender))))
            (map-set VestingRewards tx-sender (+ current-rewards bonus-amount))
        )
        (ok available-amount)
    )
)

(define-public (emergency-withdraw-vesting (vesting-id uint))
    (let (
            (vesting-schedule (unwrap! (map-get? VestingSchedules vesting-id) ERR-VESTING-NOT-FOUND))
            (remaining-amount (- (get total-amount vesting-schedule)
                (get claimed-amount vesting-schedule)
            ))
            (penalty-amount (/ (* remaining-amount (var-get early-withdrawal-penalty)) u100))
            (withdrawal-amount (- remaining-amount penalty-amount))
        )
        (asserts! (is-eq tx-sender (get beneficiary vesting-schedule))
            ERR-NOT-AUTHORIZED
        )
        (asserts! (get is-active vesting-schedule) ERR-VESTING-NOT-FOUND)
        (asserts! (< burn-block-height (get cliff-height vesting-schedule))
            ERR-EARLY-WITHDRAWAL-PENALTY
        )
        (map-set VestingSchedules vesting-id
            (merge vesting-schedule {
                claimed-amount: (get total-amount vesting-schedule),
                is-active: false,
            })
        )
        (try! (as-contract (stx-transfer? withdrawal-amount tx-sender tx-sender)))
        (ok withdrawal-amount)
    )
)

(define-read-only (get-vested-amount (vesting-id uint))
    (match (map-get? VestingSchedules vesting-id)
        vesting-schedule (let (
                (current-time burn-block-height)
                (cliff-time (get cliff-height vesting-schedule))
                (end-time (get end-height vesting-schedule))
                (total-amount (get total-amount vesting-schedule))
                (claimed-amount (get claimed-amount vesting-schedule))
            )
            (if (< current-time cliff-time)
                u0
                (if (>= current-time end-time)
                    (- total-amount claimed-amount)
                    (let (
                            (vesting-duration (- end-time cliff-time))
                            (elapsed-time (- current-time cliff-time))
                            (vested-portion (/ (* total-amount elapsed-time) vesting-duration))
                        )
                        (if (> vested-portion claimed-amount)
                            (- vested-portion claimed-amount)
                            u0
                        )
                    )
                )
            )
        )
        u0
    )
)

(define-private (calculate-vesting-bonus
        (vesting-schedule {
            beneficiary: principal,
            total-amount: uint,
            vested-amount: uint,
            claimed-amount: uint,
            start-height: uint,
            cliff-height: uint,
            end-height: uint,
            lock-multiplier: uint,
            is-active: bool,
        })
        (amount uint)
    )
    (let (
            (multiplier (get lock-multiplier vesting-schedule))
            (base-bonus (/ (* amount (- multiplier u100)) u100))
        )
        base-bonus
    )
)

(define-public (get-vesting-voting-power (user principal))
    (let ((vesting-ids (default-to (list) (map-get? UserVestingIds user))))
        (ok (fold calculate-vesting-power vesting-ids u0))
    )
)

(define-private (calculate-vesting-power
        (vesting-id uint)
        (acc uint)
    )
    (match (map-get? VestingSchedules vesting-id)
        schedule (if (and
                (get is-active schedule)
                (>= burn-block-height (get cliff-height schedule))
            )
            (let (
                    (locked-amount (- (get total-amount schedule) (get claimed-amount schedule)))
                    (multiplier (get lock-multiplier schedule))
                    (bonus-power (/ (* locked-amount multiplier) u100))
                )
                (+ acc bonus-power)
            )
            acc
        )
        acc
    )
)

(define-public (withdraw-vesting-rewards)
    (let ((reward-balance (default-to u0 (map-get? VestingRewards tx-sender))))
        (asserts! (> reward-balance u0) ERR-NO-REWARDS)
        (map-delete VestingRewards tx-sender)
        (try! (as-contract (stx-transfer? reward-balance tx-sender tx-sender)))
        (ok reward-balance)
    )
)

(define-read-only (get-vesting-schedule (vesting-id uint))
    (ok (map-get? VestingSchedules vesting-id))
)

(define-read-only (get-user-vesting-ids (user principal))
    (ok (default-to (list) (map-get? UserVestingIds user)))
)

(define-read-only (get-vesting-rewards (user principal))
    (ok (default-to u0 (map-get? VestingRewards user)))
)

(define-read-only (get-total-locked-amount (user principal))
    (let ((vesting-ids (default-to (list) (map-get? UserVestingIds user))))
        (ok (fold calculate-locked-amount vesting-ids u0))
    )
)

(define-private (calculate-locked-amount
        (vesting-id uint)
        (acc uint)
    )
    (match (map-get? VestingSchedules vesting-id)
        schedule (if (get is-active schedule)
            (+ acc (- (get total-amount schedule) (get claimed-amount schedule)))
            acc
        )
        acc
    )
)

(define-public (update-vesting-settings
        (short-period uint)
        (medium-period uint)
        (long-period uint)
        (short-mult uint)
        (medium-mult uint)
        (long-mult uint)
        (penalty uint)
    )
    (begin
        (asserts! (is-eq tx-sender (var-get admin)) ERR-NOT-AUTHORIZED)
        (asserts! (> short-period u0) ERR-INVALID-LOCK-PERIOD)
        (asserts! (> medium-period short-period) ERR-INVALID-LOCK-PERIOD)
        (asserts! (> long-period medium-period) ERR-INVALID-LOCK-PERIOD)
        (asserts! (<= penalty u50) ERR-INVALID-AMOUNT)
        (var-set short-lock-period short-period)
        (var-set medium-lock-period medium-period)
        (var-set long-lock-period long-period)
        (var-set short-lock-multiplier short-mult)
        (var-set medium-lock-multiplier medium-mult)
        (var-set long-lock-multiplier long-mult)
        (var-set early-withdrawal-penalty penalty)
        (ok true)
    )
)

(define-constant ERR-CANNOT-DELEGATE-TO-SELF (err u700))
(define-constant ERR-DELEGATION-CHAIN-TOO-LONG (err u701))
(define-constant ERR-CIRCULAR-DELEGATION (err u702))
(define-constant ERR-NO-DELEGATION-FOUND (err u703))
(define-constant ERR-ALREADY-VOTED-DIRECTLY (err u704))

(define-data-var max-delegation-depth uint u5)
(define-data-var delegation-counter uint u0)

(define-map VotingDelegations
    principal
    {
        delegate: principal,
        delegated-at-height: uint,
        is-active: bool,
    }
)

(define-map DelegationPower
    principal
    {
        direct-delegators: uint,
        total-voting-power: uint,
        last-updated: uint,
    }
)

(define-map DelegatorsList
    {
        delegate: principal,
        index: uint,
    }
    principal
)

(define-map DelegatorsCount
    principal
    uint
)

(define-public (delegate-voting-power (delegate-to principal))
    (let ((current-delegation (map-get? VotingDelegations tx-sender)))
        (asserts! (not (is-eq tx-sender delegate-to)) ERR-CANNOT-DELEGATE-TO-SELF)
        (match current-delegation
            existing-delegation (begin
                (if (get is-active existing-delegation)
                    (unwrap-panic (remove-delegation-power (get delegate existing-delegation)
                        tx-sender
                    ))
                    true
                )
                (map-set VotingDelegations tx-sender {
                    delegate: delegate-to,
                    delegated-at-height: burn-block-height,
                    is-active: true,
                })
                (unwrap-panic (add-delegation-power delegate-to tx-sender))
            )
            (begin
                (map-set VotingDelegations tx-sender {
                    delegate: delegate-to,
                    delegated-at-height: burn-block-height,
                    is-active: true,
                })
                (unwrap-panic (add-delegation-power delegate-to tx-sender))
            )
        )
        (var-set delegation-counter (+ (var-get delegation-counter) u1))
        (ok true)
    )
)

(define-public (revoke-delegation)
    (let ((delegation (unwrap! (map-get? VotingDelegations tx-sender) ERR-NO-DELEGATION-FOUND)))
        (asserts! (get is-active delegation) ERR-NO-DELEGATION-FOUND)
        (map-set VotingDelegations tx-sender
            (merge delegation { is-active: false })
        )
        (unwrap-panic (remove-delegation-power (get delegate delegation) tx-sender))
        (ok true)
    )
)

(define-private (add-delegation-power
        (delegate principal)
        (delegator principal)
    )
    (let (
            (current-power (default-to {
                direct-delegators: u0,
                total-voting-power: u0,
                last-updated: u0,
            }
                (map-get? DelegationPower delegate)
            ))
            (delegator-contribution (default-to u0 (map-get? Contributors delegator)))
            (delegator-weighted (unwrap-panic (get-weighted-voting-power delegator)))
            (voting-power (if (> delegator-weighted u0)
                delegator-weighted
                delegator-contribution
            ))
            (delegators-count (default-to u0 (map-get? DelegatorsCount delegate)))
        )
        (map-set DelegationPower delegate {
            direct-delegators: (+ (get direct-delegators current-power) u1),
            total-voting-power: (+ (get total-voting-power current-power) voting-power),
            last-updated: burn-block-height,
        })
        (map-set DelegatorsList {
            delegate: delegate,
            index: delegators-count,
        }
            delegator
        )
        (map-set DelegatorsCount delegate (+ delegators-count u1))
        (ok true)
    )
)

(define-private (remove-delegation-power
        (delegate principal)
        (delegator principal)
    )
    (let (
            (current-power (unwrap! (map-get? DelegationPower delegate) ERR-NO-DELEGATION-FOUND))
            (delegator-contribution (default-to u0 (map-get? Contributors delegator)))
            (delegator-weighted (unwrap-panic (get-weighted-voting-power delegator)))
            (voting-power (if (> delegator-weighted u0)
                delegator-weighted
                delegator-contribution
            ))
        )
        (map-set DelegationPower delegate {
            direct-delegators: (if (> (get direct-delegators current-power) u0)
                (- (get direct-delegators current-power) u1)
                u0
            ),
            total-voting-power: (if (> (get total-voting-power current-power) voting-power)
                (- (get total-voting-power current-power) voting-power)
                u0
            ),
            last-updated: burn-block-height,
        })
        (ok true)
    )
)

(define-public (get-delegated-voting-power (voter principal))
    (let (
            (own-contribution (default-to u0 (map-get? Contributors voter)))
            (own-weighted (unwrap-panic (get-weighted-voting-power voter)))
            (own-power (if (> own-weighted u0)
                own-weighted
                own-contribution
            ))
            (delegation-info (default-to {
                direct-delegators: u0,
                total-voting-power: u0,
                last-updated: u0,
            }
                (map-get? DelegationPower voter)
            ))
        )
        (ok (+ own-power (get total-voting-power delegation-info)))
    )
)

(define-public (vote-with-delegation
        (proposal-id uint)
        (vote-for bool)
    )
    (let (
            (proposal (unwrap! (map-get? Proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
            (total-power (unwrap! (get-delegated-voting-power tx-sender) ERR-NOT-AUTHORIZED))
            (existing-vote (map-get? ProposalVotes {
                proposal-id: proposal-id,
                voter: tx-sender,
            }))
        )
        (asserts! (> total-power u0) ERR-NOT-AUTHORIZED)
        (asserts! (< burn-block-height (get end-height proposal))
            ERR-VOTING-ENDED
        )
        (asserts! (is-none existing-vote) ERR-ALREADY-VOTED)
        (map-set ProposalVotes {
            proposal-id: proposal-id,
            voter: tx-sender,
        } {
            vote-weight: total-power,
            vote-for: vote-for,
        })
        (map-set Proposals proposal-id
            (merge proposal {
                votes-for: (if vote-for
                    (+ (get votes-for proposal) total-power)
                    (get votes-for proposal)
                ),
                votes-against: (if vote-for
                    (get votes-against proposal)
                    (+ (get votes-against proposal) total-power)
                ),
            })
        )
        (unwrap-panic (increment-governance-participation tx-sender))
        (ok true)
    )
)

(define-public (vote-milestone-with-delegation
        (project-id uint)
        (milestone-id uint)
        (approve bool)
    )
    (let (
            (milestone (unwrap!
                (map-get? Milestones {
                    project-id: project-id,
                    milestone-id: milestone-id,
                })
                ERR-MILESTONE-NOT-FOUND
            ))
            (total-power (unwrap! (get-delegated-voting-power tx-sender) ERR-NOT-AUTHORIZED))
            (existing-vote (map-get? MilestoneVotes {
                project-id: project-id,
                milestone-id: milestone-id,
                voter: tx-sender,
            }))
        )
        (asserts! (> total-power u0) ERR-NOT-AUTHORIZED)
        (asserts! (get submitted milestone) ERR-MILESTONE-NOT-FOUND)
        (asserts! (< burn-block-height (get vote-end-height milestone))
            ERR-VOTING-ENDED
        )
        (asserts! (is-none existing-vote) ERR-ALREADY-VOTED)
        (map-set MilestoneVotes {
            project-id: project-id,
            milestone-id: milestone-id,
            voter: tx-sender,
        }
            approve
        )
        (map-set Milestones {
            project-id: project-id,
            milestone-id: milestone-id,
        }
            (merge milestone {
                votes-for: (if approve
                    (+ (get votes-for milestone) total-power)
                    (get votes-for milestone)
                ),
                votes-against: (if approve
                    (get votes-against milestone)
                    (+ (get votes-against milestone) total-power)
                ),
            })
        )
        (unwrap-panic (increment-project-support tx-sender))
        (ok true)
    )
)

(define-read-only (get-delegation-info (user principal))
    (ok (map-get? VotingDelegations user))
)

(define-read-only (get-delegate-power (delegate principal))
    (ok (map-get? DelegationPower delegate))
)

(define-read-only (get-delegators-count (delegate principal))
    (ok (default-to u0 (map-get? DelegatorsCount delegate)))
)

(define-read-only (get-delegator-by-index
        (delegate principal)
        (index uint)
    )
    (ok (map-get? DelegatorsList {
        delegate: delegate,
        index: index,
    }))
)

(define-read-only (get-active-delegate (user principal))
    (match (map-get? VotingDelegations user)
        delegation (if (get is-active delegation)
            (ok (some (get delegate delegation)))
            (ok none)
        )
        (ok none)
    )
)

(define-public (update-delegation-settings (new-max-depth uint))
    (begin
        (asserts! (is-eq tx-sender (var-get admin)) ERR-NOT-AUTHORIZED)
        (asserts! (> new-max-depth u0) ERR-INVALID-AMOUNT)
        (asserts! (<= new-max-depth u10) ERR-INVALID-AMOUNT)
        (var-set max-delegation-depth new-max-depth)
        (ok true)
    )
)

(define-read-only (get-user-dashboard (user principal))
    (let (
            (contribution (default-to u0 (map-get? Contributors user)))
            (eligible (default-to false (map-get? EligibleRecipients user)))
            (current-period (get-current-period))
            (claimed-entry (map-get? Recipients {
                recipient: user,
                period: current-period,
            }))
            (has-claimed-current (is-some claimed-entry))
            (profile (map-get? ContributorProfiles user))
            (metrics (map-get? ImpactMetrics user))
            (stake (map-get? Stakes user))
            (stake-rewards (default-to u0 (map-get? StakeRewards user)))
            (pending-stake-rewards (unwrap-panic (get-pending-rewards user)))
            (vesting-ids (default-to (list) (map-get? UserVestingIds user)))
            (total-locked (unwrap-panic (get-total-locked-amount user)))
            (vesting-rewards (default-to u0 (map-get? VestingRewards user)))
            (delegation (map-get? VotingDelegations user))
            (delegate-power (map-get? DelegationPower user))
            (weighted-power (match metrics
                m (get weighted-voting-power m)
                u0
            ))
            (delegated-from (default-to {
                direct-delegators: u0,
                total-voting-power: u0,
                last-updated: u0,
            }
                delegate-power
            ))
            (delegated-voting-power (+
                (if (> weighted-power u0)
                    weighted-power
                    contribution
                )
                (get total-voting-power delegated-from)
            ))
            (community-reputation (match metrics
                m (get community-reputation m)
                u0
            ))
            (governance-participation (match profile
                p (get governance-participation p)
                u0
            ))
            (project-support-count (match profile
                p (get project-support-count p)
                u0
            ))
            (multiplier (match profile
                p (get impact-multiplier p)
                (var-get base-multiplier)
            ))
            (active-delegate (match delegation
                d (if (get is-active d)
                    (some (get delegate d))
                    none
                )
                none
            ))
        )
        (ok {
            user: user,
            contribution: contribution,
            eligible: eligible,
            current-period: current-period,
            has-claimed-current: has-claimed-current,
            multiplier: multiplier,
            governance-participation: governance-participation,
            project-support-count: project-support-count,
            weighted-voting-power: weighted-power,
            delegated-voting-power: delegated-voting-power,
            community-reputation: community-reputation,
            stake: stake,
            stake-rewards: stake-rewards,
            pending-stake-rewards: pending-stake-rewards,
            total-locked: total-locked,
            vesting-rewards: vesting-rewards,
            vesting-ids: vesting-ids,
            active-delegate: active-delegate,
        })
    )
)
