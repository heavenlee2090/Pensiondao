(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INSUFFICIENT_BALANCE (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_RETIREMENT_AGE_NOT_REACHED (err u103))
(define-constant ERR_ALREADY_WITHDRAWN (err u104))
(define-constant ERR_PROPOSAL_NOT_FOUND (err u105))
(define-constant ERR_ALREADY_VOTED (err u106))
(define-constant ERR_VOTING_PERIOD_ENDED (err u107))
(define-constant ERR_PROPOSAL_NOT_PASSED (err u108))

(define-constant RETIREMENT_AGE_BLOCKS u1051200)
(define-constant MIN_CONTRIBUTION u1000000)
(define-constant VOTING_PERIOD u1440)

(define-data-var total-fund uint u0)
(define-data-var proposal-counter uint u0)
(define-data-var fund-manager principal CONTRACT_OWNER)

(define-map member-contributions principal uint)
(define-map member-join-block principal uint)
(define-map member-withdrawn principal bool)
(define-map member-voting-power principal uint)

(define-map proposals uint {
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    amount: uint,
    recipient: principal,
    votes-for: uint,
    votes-against: uint,
    start-block: uint,
    end-block: uint,
    executed: bool
})

(define-map proposal-votes {proposal-id: uint, voter: principal} bool)

(define-public (contribute (amount uint))
    (begin
        (asserts! (>= amount MIN_CONTRIBUTION) ERR_INVALID_AMOUNT)
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        (let ((current-contribution (default-to u0 (map-get? member-contributions tx-sender))))
            (map-set member-contributions tx-sender (+ current-contribution amount))
            (if (is-eq current-contribution u0)
                (map-set member-join-block tx-sender stacks-block-height)
                true)
            (map-set member-voting-power tx-sender (+ (default-to u0 (map-get? member-voting-power tx-sender)) (/ amount u1000000)))
            (var-set total-fund (+ (var-get total-fund) amount))
            (ok amount))))

(define-public (withdraw-pension)
    (let ((contribution (unwrap! (map-get? member-contributions tx-sender) ERR_INSUFFICIENT_BALANCE))
          (join-block (unwrap! (map-get? member-join-block tx-sender) ERR_NOT_AUTHORIZED))
          (already-withdrawn (default-to false (map-get? member-withdrawn tx-sender))))
        (asserts! (not already-withdrawn) ERR_ALREADY_WITHDRAWN)
        (asserts! (>= (- stacks-block-height join-block) RETIREMENT_AGE_BLOCKS) ERR_RETIREMENT_AGE_NOT_REACHED)
        (let ((pension-amount (calculate-pension-amount tx-sender)))
            (try! (as-contract (stx-transfer? pension-amount tx-sender tx-sender)))
            (map-set member-withdrawn tx-sender true)
            (var-set total-fund (- (var-get total-fund) pension-amount))
            (ok pension-amount))))

(define-public (create-proposal (title (string-ascii 100)) (description (string-ascii 500)) (amount uint) (recipient principal))
    (let ((proposer-contribution (default-to u0 (map-get? member-contributions tx-sender)))
          (proposal-id (+ (var-get proposal-counter) u1)))
        (asserts! (> proposer-contribution u0) ERR_NOT_AUTHORIZED)
        (asserts! (<= amount (/ (var-get total-fund) u10)) ERR_INVALID_AMOUNT)
        (map-set proposals proposal-id {
            proposer: tx-sender,
            title: title,
            description: description,
            amount: amount,
            recipient: recipient,
            votes-for: u0,
            votes-against: u0,
            start-block: stacks-block-height,
            end-block: (+ stacks-block-height VOTING_PERIOD),
            executed: false
        })
        (var-set proposal-counter proposal-id)
        (ok proposal-id)))

(define-public (vote-proposal (proposal-id uint) (vote-for bool))
    (let ((proposal (unwrap! (map-get? proposals proposal-id) ERR_PROPOSAL_NOT_FOUND))
          (voter-power (default-to u0 (map-get? member-voting-power tx-sender)))
          (vote-key {proposal-id: proposal-id, voter: tx-sender}))
        (asserts! (> voter-power u0) ERR_NOT_AUTHORIZED)
        (asserts! (<= stacks-block-height (get end-block proposal)) ERR_VOTING_PERIOD_ENDED)
        (asserts! (is-none (map-get? proposal-votes vote-key)) ERR_ALREADY_VOTED)
        (map-set proposal-votes vote-key true)
        (if vote-for
            (map-set proposals proposal-id (merge proposal {votes-for: (+ (get votes-for proposal) voter-power)}))
            (map-set proposals proposal-id (merge proposal {votes-against: (+ (get votes-against proposal) voter-power)})))
        (ok true)))

(define-public (execute-proposal (proposal-id uint))
    (let ((proposal (unwrap! (map-get? proposals proposal-id) ERR_PROPOSAL_NOT_FOUND)))
        (asserts! (> stacks-block-height (get end-block proposal)) ERR_VOTING_PERIOD_ENDED)
        (asserts! (not (get executed proposal)) ERR_ALREADY_WITHDRAWN)
        (asserts! (> (get votes-for proposal) (get votes-against proposal)) ERR_PROPOSAL_NOT_PASSED)
        (try! (as-contract (stx-transfer? (get amount proposal) tx-sender (get recipient proposal))))
        (map-set proposals proposal-id (merge proposal {executed: true}))
        (var-set total-fund (- (var-get total-fund) (get amount proposal)))
        (ok true)))

(define-public (set-fund-manager (new-manager principal))
    (begin
        (asserts! (is-eq tx-sender (var-get fund-manager)) ERR_NOT_AUTHORIZED)
        (var-set fund-manager new-manager)
        (ok true)))

(define-public (emergency-withdraw (amount uint))
    (begin
        (asserts! (is-eq tx-sender (var-get fund-manager)) ERR_NOT_AUTHORIZED)
        (asserts! (<= amount (var-get total-fund)) ERR_INSUFFICIENT_BALANCE)
        (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
        (var-set total-fund (- (var-get total-fund) amount))
        (ok amount)))

(define-read-only (get-member-info (member principal))
    (ok {
        contribution: (default-to u0 (map-get? member-contributions member)),
        join-block: (default-to u0 (map-get? member-join-block member)),
        withdrawn: (default-to false (map-get? member-withdrawn member)),
        voting-power: (default-to u0 (map-get? member-voting-power member)),
        eligible-for-pension: (is-eligible-for-pension member)
    }))

(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals proposal-id))

(define-read-only (get-fund-stats)
    (ok {
        total-fund: (var-get total-fund),
        proposal-counter: (var-get proposal-counter),
        fund-manager: (var-get fund-manager)
    }))

(define-read-only (calculate-pension-amount (member principal))
    (let ((contribution (default-to u0 (map-get? member-contributions member)))
          (join-block (default-to u0 (map-get? member-join-block member))))
        (if (> contribution u0)
            (let ((time-multiplier (/ (- stacks-block-height join-block) u144000)))
                (+ contribution (/ (* contribution time-multiplier) u100)))
            u0)))

(define-read-only (is-eligible-for-pension (member principal))
    (let ((join-block (default-to u0 (map-get? member-join-block member)))
          (withdrawn (default-to false (map-get? member-withdrawn member))))
        (and 
            (> join-block u0)
            (not withdrawn)
            (>= (- stacks-block-height join-block) RETIREMENT_AGE_BLOCKS))))

(define-read-only (get-proposal-status (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal (ok {
            active: (<= stacks-block-height (get end-block proposal)),
            passed: (> (get votes-for proposal) (get votes-against proposal)),
            executed: (get executed proposal)
        })
        ERR_PROPOSAL_NOT_FOUND))

(define-read-only (has-voted (proposal-id uint) (voter principal))
    (is-some (map-get? proposal-votes {proposal-id: proposal-id, voter: voter})))