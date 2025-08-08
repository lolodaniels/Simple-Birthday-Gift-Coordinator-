;; Birthday Gift Coordinator - Core Contract
;; A comprehensive gift planning system for coordinated birthday surprises

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_GIFT_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_CLAIMED (err u102))
(define-constant ERR_INVALID_AMOUNT (err u103))
(define-constant ERR_INSUFFICIENT_FUNDS (err u104))
(define-constant ERR_PARTY_NOT_FOUND (err u105))
(define-constant ERR_ALREADY_CONTRIBUTED (err u106))
(define-constant ERR_PARTY_EXPIRED (err u107))
(define-constant ERR_NOT_ORGANIZER (err u108))
(define-constant ERR_CANNOT_SELF_GIFT (err u109))
(define-constant ERR_PARTY_NOT_ACTIVE (err u110))

;; Data Variables
(define-data-var next-party-id uint u1)
(define-data-var next-gift-id uint u1)

;; Data Maps
(define-map birthday-parties
    uint
    {
        organizer: principal,
        birthday-person: principal,
        party-name: (string-ascii 100),
        target-date: uint,
        total-budget: uint,
        collected-amount: uint,
        is-active: bool,
        is-surprise: bool,
        created-at: uint
    }
)

(define-map gift-items
    uint
    {
        party-id: uint,
        gift-name: (string-ascii 100),
        description: (string-ascii 500),
        estimated-cost: uint,
        claimed-by: (optional principal),
        actual-cost: (optional uint),
        is-purchased: bool,
        claim-date: (optional uint)
    }
)

(define-map party-contributors
    {party-id: uint, contributor: principal}
    {
        amount-contributed: uint,
        contribution-date: uint
    }
)

(define-map user-party-access
    {party-id: uint, user: principal}
    {
        access-granted: bool,
        granted-at: uint,
        granted-by: principal
    }
)

;; Read-only functions
(define-read-only (get-party-details (party-id uint))
    (map-get? birthday-parties party-id)
)

(define-read-only (get-gift-details (gift-id uint))
    (map-get? gift-items gift-id)
)

(define-read-only (get-user-contribution (party-id uint) (user principal))
    (map-get? party-contributors {party-id: party-id, contributor: user})
)

(define-read-only (has-party-access (party-id uint) (user principal))
    (match (map-get? user-party-access {party-id: party-id, user: user})
        access-info (get access-granted access-info)
        false
    )
)

(define-read-only (get-party-budget-status (party-id uint))
    (match (map-get? birthday-parties party-id)
        party-info
        (ok {
            total-budget: (get total-budget party-info),
            collected-amount: (get collected-amount party-info),
            remaining-needed: (if (>= (get collected-amount party-info) (get total-budget party-info))
                                 u0
                                 (- (get total-budget party-info) (get collected-amount party-info)))
        })
        ERR_PARTY_NOT_FOUND
    )
)

(define-read-only (is-gift-available (gift-id uint))
    (match (map-get? gift-items gift-id)
        gift-info (is-none (get claimed-by gift-info))
        false
    )
)

;; Private functions
(define-private (is-party-organizer (party-id uint) (user principal))
    (match (map-get? birthday-parties party-id)
        party-info (is-eq (get organizer party-info) user)
        false
    )
)

(define-private (is-party-active (party-id uint))
    (match (map-get? birthday-parties party-id)
        party-info (and
                    (get is-active party-info)
                    (> (get target-date party-info) stacks-block-height))
        false
    )
)

;; Public functions

;; Create a new birthday party coordination
(define-public (create-birthday-party
    (birthday-person principal)
    (party-name (string-ascii 100))
    (target-date uint)
    (total-budget uint)
    (is-surprise bool))
    (let
        (
            (party-id (var-get next-party-id))
        )
        (asserts! (not (is-eq tx-sender birthday-person)) ERR_CANNOT_SELF_GIFT)
        (asserts! (> target-date stacks-block-height) ERR_INVALID_AMOUNT)
        (asserts! (> total-budget u0) ERR_INVALID_AMOUNT)

        (map-set birthday-parties party-id
            {
                organizer: tx-sender,
                birthday-person: birthday-person,
                party-name: party-name,
                target-date: target-date,
                total-budget: total-budget,
                collected-amount: u0,
                is-active: true,
                is-surprise: is-surprise,
                created-at: stacks-block-height
            }
        )

        ;; Grant organizer access to their own party
        (map-set user-party-access
            {party-id: party-id, user: tx-sender}
            {
                access-granted: true,
                granted-at: stacks-block-height,
                granted-by: tx-sender
            }
        )

        (var-set next-party-id (+ party-id u1))
        (ok party-id)
    )
)

;; Grant access to party (for surprise coordination)
(define-public (grant-party-access (party-id uint) (user principal))
    (begin
        (asserts! (is-party-organizer party-id tx-sender) ERR_NOT_ORGANIZER)
        (asserts! (is-some (map-get? birthday-parties party-id)) ERR_PARTY_NOT_FOUND)

        (map-set user-party-access
            {party-id: party-id, user: user}
            {
                access-granted: true,
                granted-at: stacks-block-height,
                granted-by: tx-sender
            }
        )
        (ok true)
    )
)

;; Add a gift item to the party
(define-public (add-gift-item
    (party-id uint)
    (gift-name (string-ascii 100))
    (description (string-ascii 500))
    (estimated-cost uint))
    (let
        (
            (gift-id (var-get next-gift-id))
        )
        (asserts! (has-party-access party-id tx-sender) ERR_UNAUTHORIZED)
        (asserts! (is-party-active party-id) ERR_PARTY_NOT_ACTIVE)
        (asserts! (> estimated-cost u0) ERR_INVALID_AMOUNT)

        (map-set gift-items gift-id
            {
                party-id: party-id,
                gift-name: gift-name,
                description: description,
                estimated-cost: estimated-cost,
                claimed-by: none,
                actual-cost: none,
                is-purchased: false,
                claim-date: none
            }
        )

        (var-set next-gift-id (+ gift-id u1))
        (ok gift-id)
    )
)

;; Claim a gift item
(define-public (claim-gift (gift-id uint))
    (match (map-get? gift-items gift-id)
        gift-info
        (let
            (
                (party-id (get party-id gift-info))
            )
            (asserts! (has-party-access party-id tx-sender) ERR_UNAUTHORIZED)
            (asserts! (is-party-active party-id) ERR_PARTY_NOT_ACTIVE)
            (asserts! (is-none (get claimed-by gift-info)) ERR_ALREADY_CLAIMED)

            (map-set gift-items gift-id
                (merge gift-info {
                    claimed-by: (some tx-sender),
                    claim-date: (some stacks-block-height)
                })
            )
            (ok true)
        )
        ERR_GIFT_NOT_FOUND
    )
)

;; Mark gift as purchased with actual cost
(define-public (mark-gift-purchased (gift-id uint) (actual-cost uint))
    (match (map-get? gift-items gift-id)
        gift-info
        (let
            (
                (party-id (get party-id gift-info))
            )
            (asserts! (has-party-access party-id tx-sender) ERR_UNAUTHORIZED)
            (asserts! (is-eq (some tx-sender) (get claimed-by gift-info)) ERR_UNAUTHORIZED)
            (asserts! (> actual-cost u0) ERR_INVALID_AMOUNT)

            (map-set gift-items gift-id
                (merge gift-info {
                    actual-cost: (some actual-cost),
                    is-purchased: true
                })
            )
            (ok true)
        )
        ERR_GIFT_NOT_FOUND
    )
)

;; Contribute to party budget pool
(define-public (contribute-to-budget (party-id uint))
    (match (map-get? birthday-parties party-id)
        party-info
        (let
            (
                (contribution-amount (stx-get-balance tx-sender))
                (existing-contribution (map-get? party-contributors {party-id: party-id, contributor: tx-sender}))
            )
            (asserts! (has-party-access party-id tx-sender) ERR_UNAUTHORIZED)
            (asserts! (is-party-active party-id) ERR_PARTY_NOT_ACTIVE)
            (asserts! (> contribution-amount u0) ERR_INVALID_AMOUNT)
            (asserts! (is-none existing-contribution) ERR_ALREADY_CONTRIBUTED)

            ;; Transfer STX to contract
            (try! (stx-transfer? contribution-amount tx-sender (as-contract tx-sender)))

            ;; Record contribution
            (map-set party-contributors
                {party-id: party-id, contributor: tx-sender}
                {
                    amount-contributed: contribution-amount,
                    contribution-date: stacks-block-height
                }
            )

            ;; Update party collected amount
            (map-set birthday-parties party-id
                (merge party-info {
                    collected-amount: (+ (get collected-amount party-info) contribution-amount)
                })
            )

            (ok contribution-amount)
        )
        ERR_PARTY_NOT_FOUND
    )
)

;; Withdraw budget funds (organizer only)
(define-public (withdraw-budget-funds (party-id uint) (amount uint) (recipient principal))
    (match (map-get? birthday-parties party-id)
        party-info
        (begin
            (asserts! (is-party-organizer party-id tx-sender) ERR_NOT_ORGANIZER)
            (asserts! (<= amount (get collected-amount party-info)) ERR_INSUFFICIENT_FUNDS)
            (asserts! (> amount u0) ERR_INVALID_AMOUNT)

            ;; Transfer STX from contract
            (try! (as-contract (stx-transfer? amount tx-sender recipient)))

            ;; Update collected amount
            (map-set birthday-parties party-id
                (merge party-info {
                    collected-amount: (- (get collected-amount party-info) amount)
                })
            )

            (ok amount)
        )
        ERR_PARTY_NOT_FOUND
    )
)

;; Close party (organizer only)
(define-public (close-party (party-id uint))
    (match (map-get? birthday-parties party-id)
        party-info
        (begin
            (asserts! (is-party-organizer party-id tx-sender) ERR_NOT_ORGANIZER)

            (map-set birthday-parties party-id
                (merge party-info {
                    is-active: false
                })
            )
            (ok true)
        )
        ERR_PARTY_NOT_FOUND
    )
)

;; Emergency functions (contract owner only)
(define-public (emergency-pause-party (party-id uint))
    (match (map-get? birthday-parties party-id)
        party-info
        (begin
            (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)

            (map-set birthday-parties party-id
                (merge party-info {
                    is-active: false
                })
            )
            (ok true)
        )
        ERR_PARTY_NOT_FOUND
    )
)

;; Initialize contract
(begin
    (print "Birthday Gift Coordinator contract deployed successfully")
)
