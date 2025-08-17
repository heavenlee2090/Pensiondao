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
(define-constant ERR_INVALID_STRATEGY (err u109))
(define-constant ERR_ALLOCATION_EXCEEDS_FUND (err u110))
(define-constant ERR_INSUFFICIENT_STRATEGY_BALANCE (err u111))
(define-constant ERR_INVALID_PERFORMANCE_DATA (err u112))
(define-constant ERR_SELF_REFERRAL (err u113))
(define-constant ERR_ALREADY_REFERRED (err u114))
(define-constant ERR_REFERRER_NOT_FOUND (err u115))
(define-constant ERR_INVALID_REFERRAL_CODE (err u116))
(define-constant ERR_REFERRAL_BONUS_CLAIMED (err u117))

(define-constant RETIREMENT_AGE_BLOCKS u1051200)
(define-constant MIN_CONTRIBUTION u1000000)
(define-constant VOTING_PERIOD u1440)
(define-constant REFERRAL_BONUS_TIER_1 u50000)
(define-constant REFERRAL_BONUS_TIER_2 u100000)
(define-constant REFERRAL_BONUS_TIER_3 u200000)
(define-constant REFERRAL_PERCENTAGE_TIER_1 u5)
(define-constant REFERRAL_PERCENTAGE_TIER_2 u7)
(define-constant REFERRAL_PERCENTAGE_TIER_3 u10)

(define-data-var total-fund uint u0)
(define-data-var proposal-counter uint u0)
(define-data-var fund-manager principal CONTRACT_OWNER)
(define-data-var strategy-counter uint u0)
(define-data-var total-allocated-funds uint u0)
(define-data-var performance-update-block uint u0)
(define-data-var referral-counter uint u0)
(define-data-var total-referral-rewards uint u0)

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

(define-map investment-strategies uint {
    name: (string-ascii 50),
    description: (string-ascii 200),
    allocated-amount: uint,
    current-value: uint,
    target-allocation: uint,
    risk-level: uint,
    created-block: uint,
    last-update-block: uint,
    total-returns: uint,
    active: bool
})

(define-map member-strategy-allocations {member: principal, strategy-id: uint} uint)

(define-map strategy-performance-history uint {
    previous-value: uint,
    current-value: uint,
    performance-change: int,
    update-block: uint,
    roi-percentage: uint
})

(define-map member-referrals principal {
    referrer: principal,
    referral-code: uint,
    join-block: uint,
    bonus-claimed: bool,
    active: bool
})

(define-map referrer-stats principal {
    total-referrals: uint,
    active-referrals: uint,
    total-bonuses-earned: uint,
    referral-tier: uint,
    last-bonus-claim: uint
})

(define-map referral-codes uint {
    owner: principal,
    created-block: uint,
    usage-count: uint,
    max-usage: uint,
    active: bool
})

(define-map referral-rewards {referrer: principal, referee: principal} {
    bonus-amount: uint,
    percentage-earned: uint,
    claim-block: uint,
    claimed: bool
})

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

(define-public (create-investment-strategy (name (string-ascii 50)) (description (string-ascii 200)) (target-allocation uint) (risk-level uint))
    (let ((strategy-id (+ (var-get strategy-counter) u1)))
        (asserts! (is-eq tx-sender (var-get fund-manager)) ERR_NOT_AUTHORIZED)
        (asserts! (and (>= risk-level u1) (<= risk-level u10)) ERR_INVALID_STRATEGY)
        (asserts! (<= target-allocation u100) ERR_INVALID_STRATEGY)
        (map-set investment-strategies strategy-id {
            name: name,
            description: description,
            allocated-amount: u0,
            current-value: u0,
            target-allocation: target-allocation,
            risk-level: risk-level,
            created-block: stacks-block-height,
            last-update-block: stacks-block-height,
            total-returns: u0,
            active: true
        })
        (var-set strategy-counter strategy-id)
        (ok strategy-id)))

(define-public (allocate-funds-to-strategy (strategy-id uint) (amount uint))
    (let ((strategy (unwrap! (map-get? investment-strategies strategy-id) ERR_INVALID_STRATEGY))
          (available-funds (- (var-get total-fund) (var-get total-allocated-funds))))
        (asserts! (is-eq tx-sender (var-get fund-manager)) ERR_NOT_AUTHORIZED)
        (asserts! (get active strategy) ERR_INVALID_STRATEGY)
        (asserts! (<= amount available-funds) ERR_ALLOCATION_EXCEEDS_FUND)
        (map-set investment-strategies strategy-id (merge strategy {
            allocated-amount: (+ (get allocated-amount strategy) amount),
            current-value: (+ (get current-value strategy) amount),
            last-update-block: stacks-block-height
        }))
        (var-set total-allocated-funds (+ (var-get total-allocated-funds) amount))
        (ok amount)))

(define-public (update-strategy-performance (strategy-id uint) (new-value uint))
    (let ((strategy (unwrap! (map-get? investment-strategies strategy-id) ERR_INVALID_STRATEGY))
          (previous-value (get current-value strategy))
          (performance-change (- (to-int new-value) (to-int previous-value)))
          (roi-calc (if (> previous-value u0) (/ (* (- new-value previous-value) u10000) previous-value) u0)))
        (asserts! (is-eq tx-sender (var-get fund-manager)) ERR_NOT_AUTHORIZED)
        (asserts! (get active strategy) ERR_INVALID_STRATEGY)
        (asserts! (> new-value u0) ERR_INVALID_PERFORMANCE_DATA)
        (map-set strategy-performance-history strategy-id {
            previous-value: previous-value,
            current-value: new-value,
            performance-change: performance-change,
            update-block: stacks-block-height,
            roi-percentage: roi-calc
        })
        (map-set investment-strategies strategy-id (merge strategy {
            current-value: new-value,
            last-update-block: stacks-block-height,
            total-returns: (if (> new-value (get allocated-amount strategy)) 
                            (- new-value (get allocated-amount strategy)) 
                            u0)
        }))
        (var-set performance-update-block stacks-block-height)
        (ok roi-calc)))

(define-public (rebalance-strategy (strategy-id uint) (new-allocation uint))
    (let ((strategy (unwrap! (map-get? investment-strategies strategy-id) ERR_INVALID_STRATEGY))
          (current-allocation (get allocated-amount strategy))
          (adjustment (if (> new-allocation current-allocation) 
                         (- new-allocation current-allocation) 
                         u0))
          (reduction (if (< new-allocation current-allocation) 
                        (- current-allocation new-allocation) 
                        u0))
          (available-funds (- (var-get total-fund) (var-get total-allocated-funds))))
        (asserts! (is-eq tx-sender (var-get fund-manager)) ERR_NOT_AUTHORIZED)
        (asserts! (get active strategy) ERR_INVALID_STRATEGY)
        (if (> adjustment u0)
            (asserts! (<= adjustment available-funds) ERR_ALLOCATION_EXCEEDS_FUND)
            true)
        (if (> reduction u0)
            (asserts! (<= reduction current-allocation) ERR_INSUFFICIENT_STRATEGY_BALANCE)
            true)
        (map-set investment-strategies strategy-id (merge strategy {
            allocated-amount: new-allocation,
            current-value: (if (> new-allocation current-allocation)
                             (+ (get current-value strategy) adjustment)
                             (- (get current-value strategy) reduction)),
            last-update-block: stacks-block-height
        }))
        (var-set total-allocated-funds (if (> adjustment u0)
                                         (+ (var-get total-allocated-funds) adjustment)
                                         (- (var-get total-allocated-funds) reduction)))
        (ok new-allocation)))

(define-public (allocate-member-to-strategy (member principal) (strategy-id uint) (amount uint))
    (let ((strategy (unwrap! (map-get? investment-strategies strategy-id) ERR_INVALID_STRATEGY))
          (member-contribution (default-to u0 (map-get? member-contributions member)))
          (current-member-allocation (default-to u0 (map-get? member-strategy-allocations {member: member, strategy-id: strategy-id}))))
        (asserts! (is-eq tx-sender (var-get fund-manager)) ERR_NOT_AUTHORIZED)
        (asserts! (get active strategy) ERR_INVALID_STRATEGY)
        (asserts! (> member-contribution u0) ERR_NOT_AUTHORIZED)
        (asserts! (<= (+ current-member-allocation amount) member-contribution) ERR_ALLOCATION_EXCEEDS_FUND)
        (map-set member-strategy-allocations {member: member, strategy-id: strategy-id} (+ current-member-allocation amount))
        (ok amount)))

(define-public (deactivate-strategy (strategy-id uint))
    (let ((strategy (unwrap! (map-get? investment-strategies strategy-id) ERR_INVALID_STRATEGY)))
        (asserts! (is-eq tx-sender (var-get fund-manager)) ERR_NOT_AUTHORIZED)
        (map-set investment-strategies strategy-id (merge strategy {active: false}))
        (ok true)))

(define-read-only (get-investment-strategy (strategy-id uint))
    (map-get? investment-strategies strategy-id))

(define-read-only (get-strategy-performance (strategy-id uint))
    (map-get? strategy-performance-history strategy-id))

(define-read-only (get-member-portfolio (member principal))
    (let ((total-contribution (default-to u0 (map-get? member-contributions member))))
        (ok {
            total-contribution: total-contribution,
            strategy-allocations: (get-member-strategy-list member),
            portfolio-performance: (calculate-member-portfolio-performance member)
        })))

(define-read-only (get-member-strategy-allocation (member principal) (strategy-id uint))
    (default-to u0 (map-get? member-strategy-allocations {member: member, strategy-id: strategy-id})))

(define-read-only (get-portfolio-summary)
    (ok {
        total-fund: (var-get total-fund),
        total-allocated: (var-get total-allocated-funds),
        unallocated-funds: (- (var-get total-fund) (var-get total-allocated-funds)),
        total-strategies: (var-get strategy-counter),
        last-performance-update: (var-get performance-update-block),
        overall-performance: (calculate-overall-portfolio-performance)
    }))

(define-read-only (get-strategy-stats (strategy-id uint))
    (match (map-get? investment-strategies strategy-id)
        strategy (ok {
            basic-info: strategy,
            performance: (map-get? strategy-performance-history strategy-id),
            allocation-percentage: (if (> (var-get total-allocated-funds) u0)
                                     (/ (* (get allocated-amount strategy) u10000) (var-get total-allocated-funds))
                                     u0)
        })
        ERR_INVALID_STRATEGY))

(define-read-only (get-member-strategy-list (member principal))
    (list 
        (get-member-strategy-allocation member u1)
        (get-member-strategy-allocation member u2)
        (get-member-strategy-allocation member u3)
        (get-member-strategy-allocation member u4)
        (get-member-strategy-allocation member u5)))

(define-read-only (calculate-member-portfolio-performance (member principal))
    (let ((total-contribution (default-to u0 (map-get? member-contributions member))))
        (if (> total-contribution u0)
            (let ((strategy-1-alloc (get-member-strategy-allocation member u1))
                  (strategy-2-alloc (get-member-strategy-allocation member u2))
                  (strategy-3-alloc (get-member-strategy-allocation member u3))
                  (strategy-4-alloc (get-member-strategy-allocation member u4))
                  (strategy-5-alloc (get-member-strategy-allocation member u5)))
                (+ (calculate-strategy-member-value member u1 strategy-1-alloc)
                   (+ (calculate-strategy-member-value member u2 strategy-2-alloc)
                      (+ (calculate-strategy-member-value member u3 strategy-3-alloc)
                         (+ (calculate-strategy-member-value member u4 strategy-4-alloc)
                            (calculate-strategy-member-value member u5 strategy-5-alloc))))))
            u0)))

(define-read-only (calculate-strategy-member-value (member principal) (strategy-id uint) (allocation uint))
    (match (map-get? investment-strategies strategy-id)
        strategy (if (and (> allocation u0) (> (get allocated-amount strategy) u0))
                    (/ (* allocation (get current-value strategy)) (get allocated-amount strategy))
                    allocation)
        allocation))

(define-read-only (calculate-overall-portfolio-performance)
    (let ((total-allocated (var-get total-allocated-funds)))
        (if (> total-allocated u0)
            (let ((strategy-1 (default-to {allocated-amount: u0, current-value: u0, name: "", description: "", target-allocation: u0, risk-level: u0, created-block: u0, last-update-block: u0, total-returns: u0, active: false} (map-get? investment-strategies u1)))
                  (strategy-2 (default-to {allocated-amount: u0, current-value: u0, name: "", description: "", target-allocation: u0, risk-level: u0, created-block: u0, last-update-block: u0, total-returns: u0, active: false} (map-get? investment-strategies u2)))
                  (strategy-3 (default-to {allocated-amount: u0, current-value: u0, name: "", description: "", target-allocation: u0, risk-level: u0, created-block: u0, last-update-block: u0, total-returns: u0, active: false} (map-get? investment-strategies u3)))
                  (strategy-4 (default-to {allocated-amount: u0, current-value: u0, name: "", description: "", target-allocation: u0, risk-level: u0, created-block: u0, last-update-block: u0, total-returns: u0, active: false} (map-get? investment-strategies u4)))
                  (strategy-5 (default-to {allocated-amount: u0, current-value: u0, name: "", description: "", target-allocation: u0, risk-level: u0, created-block: u0, last-update-block: u0, total-returns: u0, active: false} (map-get? investment-strategies u5))))
                (+ (get current-value strategy-1)
                   (+ (get current-value strategy-2)
                      (+ (get current-value strategy-3)
                         (+ (get current-value strategy-4)
                            (get current-value strategy-5))))))
            u0)))

(define-public (create-referral-code (max-usage uint))
    (let ((code-id (+ (var-get referral-counter) u1)))
        (asserts! (> max-usage u0) ERR_INVALID_AMOUNT)
        (asserts! (> (default-to u0 (map-get? member-contributions tx-sender)) u0) ERR_NOT_AUTHORIZED)
        (map-set referral-codes code-id {
            owner: tx-sender,
            created-block: stacks-block-height,
            usage-count: u0,
            max-usage: max-usage,
            active: true
        })
        (var-set referral-counter code-id)
        (ok code-id)))

(define-public (join-with-referral (amount uint) (referral-code uint))
    (let ((code-data (unwrap! (map-get? referral-codes referral-code) ERR_INVALID_REFERRAL_CODE))
          (referrer (get owner code-data))
          (current-contribution (default-to u0 (map-get? member-contributions tx-sender))))
        (asserts! (>= amount MIN_CONTRIBUTION) ERR_INVALID_AMOUNT)
        (asserts! (not (is-eq tx-sender referrer)) ERR_SELF_REFERRAL)
        (asserts! (get active code-data) ERR_INVALID_REFERRAL_CODE)
        (asserts! (< (get usage-count code-data) (get max-usage code-data)) ERR_INVALID_REFERRAL_CODE)
        (asserts! (is-eq current-contribution u0) ERR_ALREADY_REFERRED)
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        (map-set member-contributions tx-sender amount)
        (map-set member-join-block tx-sender stacks-block-height)
        (map-set member-voting-power tx-sender (/ amount u1000000))
        (map-set member-referrals tx-sender {
            referrer: referrer,
            referral-code: referral-code,
            join-block: stacks-block-height,
            bonus-claimed: false,
            active: true
        })
        (map-set referral-codes referral-code (merge code-data {
            usage-count: (+ (get usage-count code-data) u1)
        }))
        (let ((referrer-current-stats (default-to {total-referrals: u0, active-referrals: u0, total-bonuses-earned: u0, referral-tier: u1, last-bonus-claim: u0} (map-get? referrer-stats referrer))))
            (map-set referrer-stats referrer (merge referrer-current-stats {
                total-referrals: (+ (get total-referrals referrer-current-stats) u1),
                active-referrals: (+ (get active-referrals referrer-current-stats) u1)
            })))
        (var-set total-fund (+ (var-get total-fund) amount))
        (ok amount)))

(define-public (claim-referral-bonus (referee principal))
    (let ((referral-data (unwrap! (map-get? member-referrals referee) ERR_REFERRER_NOT_FOUND))
          (referrer (get referrer referral-data))
          (referee-contribution (default-to u0 (map-get? member-contributions referee)))
          (referrer-stats-current (default-to {total-referrals: u0, active-referrals: u0, total-bonuses-earned: u0, referral-tier: u1, last-bonus-claim: u0} (map-get? referrer-stats referrer))))
        (asserts! (is-eq tx-sender referrer) ERR_NOT_AUTHORIZED)
        (asserts! (not (get bonus-claimed referral-data)) ERR_REFERRAL_BONUS_CLAIMED)
        (asserts! (> referee-contribution u0) ERR_INSUFFICIENT_BALANCE)
        (let ((tier (calculate-referrer-tier referrer))
              (bonus-amount (calculate-referral-bonus referee-contribution tier))
              (percentage-bonus (calculate-percentage-bonus tier)))
            (try! (as-contract (stx-transfer? bonus-amount tx-sender referrer)))
            (map-set member-referrals referee (merge referral-data {bonus-claimed: true}))
            (map-set referrer-stats referrer (merge referrer-stats-current {
                total-bonuses-earned: (+ (get total-bonuses-earned referrer-stats-current) bonus-amount),
                referral-tier: tier,
                last-bonus-claim: stacks-block-height
            }))
            (map-set referral-rewards {referrer: referrer, referee: referee} {
                bonus-amount: bonus-amount,
                percentage-earned: percentage-bonus,
                claim-block: stacks-block-height,
                claimed: true
            })
            (var-set total-referral-rewards (+ (var-get total-referral-rewards) bonus-amount))
            (ok bonus-amount))))

(define-public (update-referral-tier (member principal))
    (let ((current-stats (default-to {total-referrals: u0, active-referrals: u0, total-bonuses-earned: u0, referral-tier: u1, last-bonus-claim: u0} (map-get? referrer-stats member)))
          (new-tier (calculate-referrer-tier member)))
        (asserts! (> (default-to u0 (map-get? member-contributions tx-sender)) u0) ERR_NOT_AUTHORIZED)
        (map-set referrer-stats member (merge current-stats {referral-tier: new-tier}))
        (ok new-tier)))

(define-public (deactivate-referral-code (code-id uint))
    (let ((code-data (unwrap! (map-get? referral-codes code-id) ERR_INVALID_REFERRAL_CODE)))
        (asserts! (is-eq tx-sender (get owner code-data)) ERR_NOT_AUTHORIZED)
        (map-set referral-codes code-id (merge code-data {active: false}))
        (ok true)))

(define-public (bulk-reward-active-referrers (bonus-pool uint))
    (let ((pool-per-referrer (/ bonus-pool u10)))
        (asserts! (is-eq tx-sender (var-get fund-manager)) ERR_NOT_AUTHORIZED)
        (asserts! (<= bonus-pool (var-get total-fund)) ERR_INSUFFICIENT_BALANCE)
        (var-set total-referral-rewards (+ (var-get total-referral-rewards) bonus-pool))
        (var-set total-fund (- (var-get total-fund) bonus-pool))
        (ok pool-per-referrer)))

(define-read-only (get-referral-info (member principal))
    (map-get? member-referrals member))

(define-read-only (get-referrer-stats (member principal))
    (map-get? referrer-stats member))

(define-read-only (get-referral-code-info (code-id uint))
    (map-get? referral-codes code-id))

(define-read-only (get-referral-reward (referrer principal) (referee principal))
    (map-get? referral-rewards {referrer: referrer, referee: referee}))

(define-read-only (get-referral-summary)
    (ok {
        total-referral-codes: (var-get referral-counter),
        total-referral-rewards: (var-get total-referral-rewards),
        tier-1-bonus: REFERRAL_BONUS_TIER_1,
        tier-2-bonus: REFERRAL_BONUS_TIER_2,
        tier-3-bonus: REFERRAL_BONUS_TIER_3
    }))

(define-read-only (calculate-referrer-tier (member principal))
    (let ((stats (default-to {total-referrals: u0, active-referrals: u0, total-bonuses-earned: u0, referral-tier: u1, last-bonus-claim: u0} (map-get? referrer-stats member)))
          (active-refs (get active-referrals stats)))
        (if (>= active-refs u10)
            u3
            (if (>= active-refs u5)
                u2
                u1))))

(define-read-only (calculate-referral-bonus (contribution-amount uint) (tier uint))
    (if (is-eq tier u3)
        REFERRAL_BONUS_TIER_3
        (if (is-eq tier u2)
            REFERRAL_BONUS_TIER_2
            REFERRAL_BONUS_TIER_1)))

(define-read-only (calculate-percentage-bonus (tier uint))
    (if (is-eq tier u3)
        REFERRAL_PERCENTAGE_TIER_3
        (if (is-eq tier u2)
            REFERRAL_PERCENTAGE_TIER_2
            REFERRAL_PERCENTAGE_TIER_1)))

(define-read-only (get-member-referral-potential (member principal))
    (let ((contribution (default-to u0 (map-get? member-contributions member)))
          (tier (calculate-referrer-tier member)))
        (ok {
            current-tier: tier,
            next-tier-requirement: (if (is-eq tier u1) u5 (if (is-eq tier u2) u10 u10)),
            potential-bonus: (calculate-referral-bonus contribution tier),
            percentage-bonus: (calculate-percentage-bonus tier)
        })))

(define-read-only (get-referral-leaderboard)
    (ok {
        total-active-referrers: (var-get referral-counter),
        total-rewards-distributed: (var-get total-referral-rewards),
        tier-1-count: u0,
        tier-2-count: u0,
        tier-3-count: u0,
        average-referrals-per-member: (if (> (var-get referral-counter) u0)
                                        (/ (var-get total-referral-rewards) (var-get referral-counter))
                                        u0)
    }))

(define-read-only (estimate-referral-impact (new-member-contribution uint) (referrer principal))
    (let ((referrer-tier (calculate-referrer-tier referrer))
          (estimated-bonus (calculate-referral-bonus new-member-contribution referrer-tier))
          (fund-growth-percentage (/ (* new-member-contribution u10000) (var-get total-fund))))
        (ok {
            referrer-bonus: estimated-bonus,
            fund-growth-impact: fund-growth-percentage,
            new-voting-power: (/ new-member-contribution u1000000),
            referrer-tier: referrer-tier
        })))







    