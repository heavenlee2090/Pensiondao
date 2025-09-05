;; Pension Optimizer & Risk Management Contract
;; Provides automated optimization, risk assessment, and personalized pension strategies

(define-constant ERR_UNAUTHORIZED (err u400))
(define-constant ERR_MEMBER_NOT_FOUND (err u401))
(define-constant ERR_INVALID_RISK_PROFILE (err u402))
(define-constant ERR_OPTIMIZATION_FAILED (err u403))
(define-constant ERR_INSUFFICIENT_DATA (err u404))
(define-constant ERR_INVALID_TARGET (err u405))

;; Risk and optimization constants
(define-constant CONSERVATIVE_RISK_THRESHOLD u30)
(define-constant MODERATE_RISK_THRESHOLD u60)
(define-constant AGGRESSIVE_RISK_THRESHOLD u80)
(define-constant MIN_REBALANCE_THRESHOLD u500) ;; 5% deviation triggers rebalance
(define-constant OPTIMIZATION_INTERVAL u1440) ;; Daily optimization checks
(define-constant RISK_DECAY_FACTOR u2) ;; Risk reduces as retirement approaches

;; Data variables
(define-data-var total-optimizations uint u0)
(define-data-var last-optimization-block uint u0)
(define-data-var market-volatility-index uint u5000) ;; Base volatility index (50%)

;; Member risk profiles and optimization preferences
(define-map member-risk-profiles
  { member: principal }
  {
    risk-tolerance: uint, ;; 1-100 scale
    retirement-target-block: uint,
    preferred-return-target: uint,
    risk-capacity: uint,
    last-assessment: uint,
    auto-rebalance-enabled: bool,
    optimization-frequency: uint
  }
)

;; Optimization recommendations and history
(define-map optimization-recommendations
  { member: principal, recommendation-id: uint }
  {
    strategy-allocation: (list 5 uint), ;; Recommended allocation percentages
    expected-return: uint,
    risk-score: uint,
    confidence-level: uint,
    created-block: uint,
    implemented: bool,
    performance-impact: int
  }
)

;; Risk assessment data
(define-map risk-assessments
  { member: principal }
  {
    current-portfolio-risk: uint,
    optimal-portfolio-risk: uint,
    risk-adjustment-needed: int,
    volatility-exposure: uint,
    diversification-score: uint,
    time-horizon-risk: uint,
    last-assessment-block: uint
  }
)

;; Market conditions and adjustment factors
(define-map market-conditions
  { condition-id: uint }
  {
    market-trend: (string-ascii 20), ;; "bullish", "bearish", "neutral"
    volatility-level: uint,
    risk-adjustment-factor: uint,
    recommended-action: (string-ascii 50),
    effective-blocks: uint,
    created-block: uint
  }
)

;; Member optimization history tracking
(define-map optimization-history
  { member: principal }
  {
    total-optimizations: uint,
    last-optimization-block: uint,
    average-performance-improvement: uint,
    best-optimization-return: uint,
    optimization-success-rate: uint
  }
)

;; Set member risk profile and preferences
(define-public (set-risk-profile 
    (risk-tolerance uint) 
    (retirement-target-block uint)
    (return-target uint)
    (auto-rebalance bool)
)
    (let
        (
            (current-block stacks-block-height)
            (member-key { member: tx-sender })
        )
        (asserts! (and (>= risk-tolerance u1) (<= risk-tolerance u100)) ERR_INVALID_RISK_PROFILE)
        (asserts! (> retirement-target-block current-block) ERR_INVALID_TARGET)
        
        ;; Calculate risk capacity based on time to retirement
        (let
            (
                (time-to-retirement (- retirement-target-block current-block))
                (risk-capacity (if (> time-to-retirement u525600) ;; More than 1 year
                    (if (> risk-tolerance u70) u100 risk-tolerance)
                    (if (< risk-tolerance u40) risk-tolerance u40))) ;; Reduce risk near retirement
            )
            (map-set member-risk-profiles
                member-key
                {
                    risk-tolerance: risk-tolerance,
                    retirement-target-block: retirement-target-block,
                    preferred-return-target: return-target,
                    risk-capacity: risk-capacity,
                    last-assessment: current-block,
                    auto-rebalance-enabled: auto-rebalance,
                    optimization-frequency: (if auto-rebalance u1440 u7200) ;; Daily or weekly
                }
            )
            (ok risk-capacity)
        )
    )
)

;; Generate optimization recommendation for a member
(define-public (generate-optimization-recommendation (member principal))
    (let
        (
            (risk-profile (unwrap! (map-get? member-risk-profiles { member: member }) ERR_MEMBER_NOT_FOUND))
            (current-block stacks-block-height)
            (recommendation-id (+ (var-get total-optimizations) u1))
            (time-to-retirement (- (get retirement-target-block risk-profile) current-block))
        )
        
        ;; Calculate optimal allocation based on risk profile and time horizon
        (let
            (
                (risk-adjusted-allocation (calculate-optimal-allocation 
                    (get risk-tolerance risk-profile) 
                    time-to-retirement))
                (expected-return (calculate-expected-return risk-adjusted-allocation))
                (portfolio-risk (calculate-portfolio-risk risk-adjusted-allocation))
                (confidence (calculate-confidence-level risk-profile))
            )
            
            (map-set optimization-recommendations
                { member: member, recommendation-id: recommendation-id }
                {
                    strategy-allocation: risk-adjusted-allocation,
                    expected-return: expected-return,
                    risk-score: portfolio-risk,
                    confidence-level: confidence,
                    created-block: current-block,
                    implemented: false,
                    performance-impact: 0
                }
            )
            
            (var-set total-optimizations recommendation-id)
            (ok recommendation-id)
        )
    )
)

;; Perform comprehensive risk assessment for member
(define-public (assess-member-risk (member principal))
    (let
        (
            (risk-profile (unwrap! (map-get? member-risk-profiles { member: member }) ERR_MEMBER_NOT_FOUND))
            (current-block stacks-block-height)
            (time-to-retirement (- (get retirement-target-block risk-profile) current-block))
        )
        
        (let
            (
                ;; Calculate various risk metrics
                (portfolio-risk (calculate-current-portfolio-risk member))
                (optimal-risk (calculate-optimal-risk-level 
                    (get risk-tolerance risk-profile) 
                    time-to-retirement))
                (risk-adjustment (- (to-int optimal-risk) (to-int portfolio-risk)))
                (volatility-exposure (calculate-volatility-exposure member))
                (diversification (calculate-diversification-score member))
                (time-horizon-risk (calculate-time-horizon-risk time-to-retirement))
            )
            
            (map-set risk-assessments
                { member: member }
                {
                    current-portfolio-risk: portfolio-risk,
                    optimal-portfolio-risk: optimal-risk,
                    risk-adjustment-needed: risk-adjustment,
                    volatility-exposure: volatility-exposure,
                    diversification-score: diversification,
                    time-horizon-risk: time-horizon-risk,
                    last-assessment-block: current-block
                }
            )
            
            (ok optimal-risk)
        )
    )
)

;; Update market conditions for optimization adjustments
(define-public (update-market-conditions 
    (trend (string-ascii 20))
    (volatility uint)
    (risk-factor uint)
    (action (string-ascii 50))
)
    (let
        (
            (condition-id u1) ;; Simplified to single market condition
            (current-block stacks-block-height)
        )
        (asserts! (and (>= volatility u1) (<= volatility u100)) ERR_INVALID_RISK_PROFILE)
        (asserts! (and (>= risk-factor u50) (<= risk-factor u150)) ERR_INVALID_RISK_PROFILE)
        
        (map-set market-conditions
            { condition-id: condition-id }
            {
                market-trend: trend,
                volatility-level: volatility,
                risk-adjustment-factor: risk-factor,
                recommended-action: action,
                effective-blocks: u7200, ;; Effective for ~50 days
                created-block: current-block
            }
        )
        
        (var-set market-volatility-index volatility)
        (ok true)
    )
)

;; Calculate optimal allocation based on risk tolerance and time horizon
(define-private (calculate-optimal-allocation (risk-tolerance uint) (time-to-retirement uint))
    (let
        (
            ;; Adjust risk based on time to retirement
            (time-adjusted-risk (if (> time-to-retirement u525600) ;; More than 1 year
                risk-tolerance
                (/ (* risk-tolerance u70) u100))) ;; Reduce risk by 30% near retirement
            
            ;; Base allocation percentages for 5 strategies
            (conservative-weight (if (<= time-adjusted-risk CONSERVATIVE_RISK_THRESHOLD) u60 u20))
            (moderate-weight (if (and (> time-adjusted-risk CONSERVATIVE_RISK_THRESHOLD) 
                                    (<= time-adjusted-risk MODERATE_RISK_THRESHOLD)) u50 u30))
            (balanced-weight u20)
            (growth-weight (if (> time-adjusted-risk MODERATE_RISK_THRESHOLD) u40 u15))
            (aggressive-weight (if (> time-adjusted-risk AGGRESSIVE_RISK_THRESHOLD) u30 u10))
        )
        
        ;; Normalize to ensure total equals 100%
        (let
            (
                (total-weight (+ conservative-weight (+ moderate-weight (+ balanced-weight (+ growth-weight aggressive-weight)))))
                (normalization-factor (/ u10000 total-weight))
            )
            (list 
                (/ (* conservative-weight normalization-factor) u100)
                (/ (* moderate-weight normalization-factor) u100)
                (/ (* balanced-weight normalization-factor) u100)
                (/ (* growth-weight normalization-factor) u100)
                (/ (* aggressive-weight normalization-factor) u100))
        )
    )
)

;; Calculate expected return for given allocation
(define-private (calculate-expected-return (allocation (list 5 uint)))
    (let
        (
            ;; Expected returns for each strategy type (basis points)
            (conservative-return u400) ;; 4%
            (moderate-return u600) ;; 6%
            (balanced-return u750) ;; 7.5%
            (growth-return u900) ;; 9%
            (aggressive-return u1200) ;; 12%
        )
        
        ;; Weighted average return
        (+ (/ (* (unwrap-panic (element-at allocation u0)) conservative-return) u100)
           (+ (/ (* (unwrap-panic (element-at allocation u1)) moderate-return) u100)
              (+ (/ (* (unwrap-panic (element-at allocation u2)) balanced-return) u100)
                 (+ (/ (* (unwrap-panic (element-at allocation u3)) growth-return) u100)
                    (/ (* (unwrap-panic (element-at allocation u4)) aggressive-return) u100)))))
    )
)

;; Calculate portfolio risk score
(define-private (calculate-portfolio-risk (allocation (list 5 uint)))
    (let
        (
            ;; Risk scores for each strategy type
            (conservative-risk u10)
            (moderate-risk u25)
            (balanced-risk u40)
            (growth-risk u65)
            (aggressive-risk u90)
        )
        
        ;; Weighted average risk
        (+ (/ (* (unwrap-panic (element-at allocation u0)) conservative-risk) u100)
           (+ (/ (* (unwrap-panic (element-at allocation u1)) moderate-risk) u100)
              (+ (/ (* (unwrap-panic (element-at allocation u2)) balanced-risk) u100)
                 (+ (/ (* (unwrap-panic (element-at allocation u3)) growth-risk) u100)
                    (/ (* (unwrap-panic (element-at allocation u4)) aggressive-risk) u100)))))
    )
)

;; Calculate confidence level for recommendation
(define-private (calculate-confidence-level (risk-profile {risk-tolerance: uint, retirement-target-block: uint, preferred-return-target: uint, risk-capacity: uint, last-assessment: uint, auto-rebalance-enabled: bool, optimization-frequency: uint}))
    (let
        (
            (time-to-retirement (- (get retirement-target-block risk-profile) stacks-block-height))
            (market-volatility (var-get market-volatility-index))
        )
        
        ;; Higher confidence with longer time horizon and lower market volatility
        (let
            (
                (time-confidence (if (> time-to-retirement u525600) u80 u60))
                (market-confidence (- u100 (/ market-volatility u100)))
                (profile-confidence (if (> (get risk-capacity risk-profile) u50) u75 u65))
            )
            ;; Average of confidence factors
            (/ (+ time-confidence (+ market-confidence profile-confidence)) u3)
        )
    )
)

;; Calculate current portfolio risk for member
(define-private (calculate-current-portfolio-risk (member principal))
    ;; Simplified calculation - in practice would analyze actual allocations
    (let
        (
            (base-risk u45) ;; Default moderate risk
            (volatility-adjustment (/ (var-get market-volatility-index) u100))
        )
        (+ base-risk volatility-adjustment)
    )
)

;; Calculate optimal risk level based on profile and time horizon
(define-private (calculate-optimal-risk-level (risk-tolerance uint) (time-to-retirement uint))
    (let
        (
            ;; Reduce risk as retirement approaches
            (time-factor (if (> time-to-retirement u525600) u100 u75))
            (risk-with-time (/ (* risk-tolerance time-factor) u100))
        )
        ;; Apply market conditions
        (let
            (
                (market-factor (/ (var-get market-volatility-index) u100))
                (market-adjusted-risk (/ (* risk-with-time (+ u50 market-factor)) u100))
            )
            (if (> market-adjusted-risk u100) u100 market-adjusted-risk)
        )
    )
)

;; Calculate volatility exposure
(define-private (calculate-volatility-exposure (member principal))
    ;; Simplified calculation based on market volatility
    (/ (* (var-get market-volatility-index) u80) u100)
)

;; Calculate diversification score
(define-private (calculate-diversification-score (member principal))
    ;; Simplified score - higher is better diversification
    u75 ;; Assume reasonable diversification
)

;; Calculate time horizon risk
(define-private (calculate-time-horizon-risk (time-to-retirement uint))
    (if (> time-to-retirement u1051200) ;; More than 2 years
        u20 ;; Low risk with long horizon
        (if (> time-to-retirement u262800) ;; More than 6 months
            u50 ;; Medium risk
            u80)) ;; High risk near retirement
)

;; Read-only functions
(define-read-only (get-member-risk-profile (member principal))
    (map-get? member-risk-profiles { member: member })
)

(define-read-only (get-optimization-recommendation (member principal) (recommendation-id uint))
    (map-get? optimization-recommendations { member: member, recommendation-id: recommendation-id })
)

(define-read-only (get-risk-assessment (member principal))
    (map-get? risk-assessments { member: member })
)

(define-read-only (get-market-conditions)
    (map-get? market-conditions { condition-id: u1 })
)

(define-read-only (get-optimization-stats)
    {
        total-optimizations: (var-get total-optimizations),
        last-optimization-block: (var-get last-optimization-block),
        current-market-volatility: (var-get market-volatility-index)
    }
)

;; Get personalized pension projection
(define-read-only (get-pension-projection (member principal))
    (let
        (
            (risk-profile (map-get? member-risk-profiles { member: member }))
        )
        (match risk-profile
            profile (let
                (
                    (time-to-retirement (- (get retirement-target-block profile) stacks-block-height))
                    (optimal-allocation (calculate-optimal-allocation 
                        (get risk-tolerance profile) 
                        time-to-retirement))
                    (expected-return (calculate-expected-return optimal-allocation))
                    (risk-score (calculate-portfolio-risk optimal-allocation))
                )
                {
                    time-to-retirement: time-to-retirement,
                    recommended-allocation: optimal-allocation,
                    projected-annual-return: expected-return,
                    portfolio-risk-score: risk-score,
                    optimization-confidence: (calculate-confidence-level profile),
                    market-adjusted: true
                }
            )
            {
                time-to-retirement: u0,
                recommended-allocation: (list u20 u20 u20 u20 u20),
                projected-annual-return: u600,
                portfolio-risk-score: u50,
                optimization-confidence: u50,
                market-adjusted: false
            }
        )
    )
)

;; Check if member needs rebalancing
(define-read-only (needs-rebalancing (member principal))
    (let
        (
            (risk-assessment (map-get? risk-assessments { member: member }))
        )
        (match risk-assessment
            assessment (let
                (
                    (risk-deviation (if (>= (get risk-adjustment-needed assessment) 0)
                        (to-uint (get risk-adjustment-needed assessment))
                        (to-uint (- 0 (get risk-adjustment-needed assessment)))))
                )
                (> risk-deviation MIN_REBALANCE_THRESHOLD)
            )
            false
        )
    )
)

;; Get optimization summary for member
(define-read-only (get-member-optimization-summary (member principal))
    (let
        (
            (risk-profile (map-get? member-risk-profiles { member: member }))
            (risk-assessment (map-get? risk-assessments { member: member }))
            (needs-rebalance (needs-rebalancing member))
        )
        {
            has-profile: (is-some risk-profile),
            risk-tolerance: (match risk-profile profile (get risk-tolerance profile) u50),
            current-risk-level: (match risk-assessment assessment (get current-portfolio-risk assessment) u0),
            optimal-risk-level: (match risk-assessment assessment (get optimal-portfolio-risk assessment) u0),
            needs-rebalancing: needs-rebalance,
            auto-rebalance-enabled: (match risk-profile profile (get auto-rebalance-enabled profile) false),
            last-optimization: (match risk-profile profile (get last-assessment profile) u0)
        }
    )
)
