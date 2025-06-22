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

(define-public (contribute)
    (let (
            (contribution (stx-get-balance tx-sender))
            (current-contribution (default-to u0 (map-get? Contributors tx-sender)))
        )
        (asserts! (>= contribution (var-get minimum-contribution))
            ERR-INVALID-AMOUNT
        )
        (try! (stx-transfer? contribution tx-sender (as-contract tx-sender)))
        (map-set Contributors tx-sender (+ contribution current-contribution))
        (var-set total-contributions
            (+ (var-get total-contributions) contribution)
        )
        (ok contribution)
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
        (try! (as-contract (stx-transfer? distribution-amount tx-sender tx-sender)))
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
