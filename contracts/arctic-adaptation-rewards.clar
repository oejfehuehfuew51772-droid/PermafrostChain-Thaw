;; PermafrostChain-Thaw: Arctic Adaptation Rewards Contract
;; Token incentives for infrastructure winterization, carbon monitoring, and climate research support

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u400))
(define-constant ERR_PARTICIPANT_NOT_FOUND (err u401))
(define-constant ERR_INVALID_AMOUNT (err u402))
(define-constant ERR_INSUFFICIENT_BALANCE (err u403))
(define-constant ERR_ALREADY_EXISTS (err u404))
(define-constant ERR_INVALID_ACTION (err u405))
(define-constant ERR_REWARD_NOT_FOUND (err u406))
(define-constant ERR_ALREADY_CLAIMED (err u407))
(define-constant ERR_PROGRAM_ENDED (err u408))

;; Token and reward constants
(define-constant TOKEN_DECIMALS u6)
(define-constant TOKENS_PER_UNIT (pow u10 TOKEN_DECIMALS)) ;; 1,000,000 micro-tokens per token
(define-constant MAX_SUPPLY (* u100000000 TOKENS_PER_UNIT)) ;; 100M tokens max supply
(define-constant INITIAL_SUPPLY (* u10000000 TOKENS_PER_UNIT)) ;; 10M tokens initial supply

;; Reward rates (in micro-tokens)
(define-constant WINTERIZATION_REWARD (* u100 TOKENS_PER_UNIT)) ;; 100 tokens per project
(define-constant MONITORING_REWARD (* u50 TOKENS_PER_UNIT)) ;; 50 tokens per month
(define-constant RESEARCH_REWARD (* u200 TOKENS_PER_UNIT)) ;; 200 tokens per research contribution
(define-constant DATA_CONTRIBUTION_REWARD (* u25 TOKENS_PER_UNIT)) ;; 25 tokens per data point
(define-constant COMMUNITY_REWARD (* u75 TOKENS_PER_UNIT)) ;; 75 tokens per community action

;; Action type constants
(define-constant ACTION_WINTERIZATION "WINTERIZATION")
(define-constant ACTION_MONITORING "MONITORING")
(define-constant ACTION_RESEARCH "RESEARCH")
(define-constant ACTION_DATA_CONTRIBUTION "DATA_CONTRIBUTION")
(define-constant ACTION_COMMUNITY_ENGAGEMENT "COMMUNITY_ENGAGEMENT")
(define-constant ACTION_INFRASTRUCTURE_UPGRADE "INFRASTRUCTURE_UPGRADE")

;; Program status
(define-constant STATUS_ACTIVE "ACTIVE")
(define-constant STATUS_PAUSED "PAUSED")
(define-constant STATUS_ENDED "ENDED")

;; data maps and vars
(define-map participants
    { participant: principal }
    {
        registration-date: uint,
        total-rewards-earned: uint,
        total-rewards-claimed: uint,
        actions-completed: uint,
        reputation-score: uint, ;; 0-1000 scale
        active: bool,
        kyc-verified: bool
    }
)

(define-map reward-actions
    { action-id: uint }
    {
        participant: principal,
        action-type: (string-ascii 32),
        description: (string-ascii 256),
        reward-amount: uint,
        verification-required: bool,
        verified: bool,
        verifier: (optional principal),
        submission-date: uint,
        verification-date: (optional uint),
        evidence-hash: (optional (string-ascii 64)),
        location: (optional (string-ascii 128))
    }
)

(define-map reward-programs
    { program-id: uint }
    {
        program-name: (string-ascii 64),
        description: (string-ascii 256),
        action-type: (string-ascii 32),
        reward-per-action: uint,
        total-budget: uint,
        remaining-budget: uint,
        start-date: uint,
        end-date: uint,
        participants-limit: uint,
        current-participants: uint,
        status: (string-ascii 16),
        created-by: principal
    }
)

(define-map participant-programs
    { participant: principal, program-id: uint }
    {
        enrollment-date: uint,
        actions-completed: uint,
        total-earned: uint,
        status: (string-ascii 16)
    }
)

(define-map verification-queue
    { action-id: uint }
    {
        submitted-date: uint,
        priority: uint, ;; 1-5 scale
        assigned-verifier: (optional principal),
        verification-deadline: uint
    }
)

(define-map research-contributions
    { contribution-id: uint }
    {
        contributor: principal,
        research-type: (string-ascii 64),
        title: (string-ascii 128),
        data-hash: (string-ascii 64),
        peer-reviews: uint,
        impact-score: uint, ;; 0-100 scale
        reward-multiplier: uint, ;; 100 = 1x, 150 = 1.5x etc.
        publication-date: uint,
        verified: bool
    }
)

(define-data-var total-participants uint u0)
(define-data-var total-actions uint u0)
(define-data-var next-action-id uint u1)
(define-data-var next-program-id uint u1)
(define-data-var next-contribution-id uint u1)
(define-data-var total-rewards-distributed uint u0)
(define-data-var contract-token-balance uint INITIAL_SUPPLY)
(define-data-var program-status (string-ascii 16) STATUS_ACTIVE)

;; Token balance tracking
(define-map token-balances { holder: principal } { balance: uint })

;; private functions
(define-private (is-valid-action-type (action-type (string-ascii 32)))
    (or (is-eq action-type ACTION_WINTERIZATION)
        (or (is-eq action-type ACTION_MONITORING)
            (or (is-eq action-type ACTION_RESEARCH)
                (or (is-eq action-type ACTION_DATA_CONTRIBUTION)
                    (or (is-eq action-type ACTION_COMMUNITY_ENGAGEMENT)
                        (is-eq action-type ACTION_INFRASTRUCTURE_UPGRADE)
                    )
                )
            )
        )
    )
)

(define-private (get-reward-amount (action-type (string-ascii 32)))
    (if (is-eq action-type ACTION_WINTERIZATION)
        WINTERIZATION_REWARD
        (if (is-eq action-type ACTION_MONITORING)
            MONITORING_REWARD
            (if (is-eq action-type ACTION_RESEARCH)
                RESEARCH_REWARD
                (if (is-eq action-type ACTION_DATA_CONTRIBUTION)
                    DATA_CONTRIBUTION_REWARD
                    (if (is-eq action-type ACTION_COMMUNITY_ENGAGEMENT)
                        COMMUNITY_REWARD
                        (* u150 TOKENS_PER_UNIT) ;; Infrastructure upgrade: 150 tokens
                    )
                )
            )
        )
    )
)

(define-private (calculate-reputation-bonus (reputation uint) (base-reward uint))
    (let (
        (bonus-multiplier (if (>= reputation u800) u150 ;; 50% bonus for high reputation
                             (if (>= reputation u600) u125 ;; 25% bonus for good reputation
                                 (if (>= reputation u400) u110 ;; 10% bonus for average reputation
                                     u100)))) ;; No bonus for low reputation
    )
        (/ (* base-reward bonus-multiplier) u100)
    )
)

(define-private (update-reputation-score (participant principal) (action-type (string-ascii 32)) (verified bool))
    (let (
        (current-participant (default-to
            { registration-date: stacks-stacks-block-height, total-rewards-earned: u0, total-rewards-claimed: u0,
              actions-completed: u0, reputation-score: u500, active: true, kyc-verified: false }
            (map-get? participants { participant: participant })
        ))
        (current-score (get reputation-score current-participant))
        (score-change (if verified
                         (if (is-eq action-type ACTION_RESEARCH) u50 u25) ;; Higher reputation gain for research
                         (- u0 u10))) ;; Reputation penalty for unverified actions
        (new-score (if (> (+ current-score score-change) u1000)
                      u1000
                      (if (< (+ current-score score-change) u0)
                          u0
                          (+ current-score score-change))))
    )
        (map-set participants { participant: participant }
            (merge current-participant { reputation-score: new-score })
        )
    )
)

(define-private (transfer-tokens (from principal) (to principal) (amount uint))
    (let (
        (from-balance (default-to u0 (get balance (map-get? token-balances { holder: from }))))
        (to-balance (default-to u0 (get balance (map-get? token-balances { holder: to }))))
    )
        (if (>= from-balance amount)
            (begin
                (map-set token-balances { holder: from } { balance: (- from-balance amount) })
                (map-set token-balances { holder: to } { balance: (+ to-balance amount) })
                (ok true)
            )
            (err ERR_INSUFFICIENT_BALANCE)
        )
    )
)

(define-private (mint-tokens (to principal) (amount uint))
    (let (
        (current-balance (default-to u0 (get balance (map-get? token-balances { holder: to }))))
        (contract-balance (var-get contract-token-balance))
    )
        (if (>= contract-balance amount)
            (begin
                (map-set token-balances { holder: to } { balance: (+ current-balance amount) })
                (var-set contract-token-balance (- contract-balance amount))
                (ok true)
            )
            (err ERR_INSUFFICIENT_BALANCE)
        )
    )
)

;; public functions
(define-public (register-participant)
    (begin
        (asserts! (is-eq (var-get program-status) STATUS_ACTIVE) ERR_PROGRAM_ENDED)
        (asserts! (is-none (map-get? participants { participant: tx-sender })) ERR_ALREADY_EXISTS)
        
        (map-set participants { participant: tx-sender }
            {
                registration-date: stacks-stacks-block-height,
                total-rewards-earned: u0,
                total-rewards-claimed: u0,
                actions-completed: u0,
                reputation-score: u500, ;; Start with medium reputation
                active: true,
                kyc-verified: false
            }
        )
        (var-set total-participants (+ (var-get total-participants) u1))
        (ok true)
    )
)

(define-public (submit-action (action-type (string-ascii 32)) (description (string-ascii 256)) 
                             (evidence-hash (optional (string-ascii 64))) (location (optional (string-ascii 128))))
    (let (
        (participant (map-get? participants { participant: tx-sender }))
        (action-id (var-get next-action-id))
        (base-reward (get-reward-amount action-type))
    )
        (asserts! (is-eq (var-get program-status) STATUS_ACTIVE) ERR_PROGRAM_ENDED)
        (asserts! (is-some participant) ERR_PARTICIPANT_NOT_FOUND)
        (asserts! (get active (unwrap! participant ERR_PARTICIPANT_NOT_FOUND)) ERR_PARTICIPANT_NOT_FOUND)
        (asserts! (is-valid-action-type action-type) ERR_INVALID_ACTION)
        
        (let (
            (participant-data (unwrap! participant ERR_PARTICIPANT_NOT_FOUND))
            (reputation-bonus (calculate-reputation-bonus (get reputation-score participant-data) base-reward))
            (verification-required (or (is-eq action-type ACTION_RESEARCH) 
                                      (or (is-eq action-type ACTION_WINTERIZATION)
                                          (is-eq action-type ACTION_INFRASTRUCTURE_UPGRADE))))
        )
            (map-set reward-actions { action-id: action-id }
                {
                    participant: tx-sender,
                    action-type: action-type,
                    description: description,
                    reward-amount: reputation-bonus,
                    verification-required: verification-required,
                    verified: (not verification-required), ;; Auto-verify if no verification needed
                    verifier: none,
                    submission-date: stacks-block-height,
                    verification-date: (if verification-required none (some stacks-block-height)),
                    evidence-hash: evidence-hash,
                    location: location
                }
            )
            
            ;; Add to verification queue if needed
            (if verification-required
                (map-set verification-queue { action-id: action-id }
                    {
                        submitted-date: stacks-block-height,
                        priority: (if (is-eq action-type ACTION_RESEARCH) u5 u3),
                        assigned-verifier: none,
                        verification-deadline: (+ stacks-block-height u1440) ;; 1 day deadline
                    }
                )
                true
            )
            
            ;; Update participant stats
            (map-set participants { participant: tx-sender }
                (merge participant-data 
                    { 
                        actions-completed: (+ (get actions-completed participant-data) u1),
                        total-rewards-earned: (+ (get total-rewards-earned participant-data) reputation-bonus)
                    }
                )
            )
            
            (var-set next-action-id (+ action-id u1))
            (var-set total-actions (+ (var-get total-actions) u1))
            (ok action-id)
        )
    )
)

(define-public (verify-action (action-id uint) (approved bool))
    (let (
        (action (map-get? reward-actions { action-id: action-id }))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (is-some action) ERR_REWARD_NOT_FOUND)
        
        (let (
            (action-data (unwrap! action ERR_REWARD_NOT_FOUND))
            (participant (get participant action-data))
        )
            (asserts! (get verification-required action-data) ERR_INVALID_ACTION)
            (asserts! (not (get verified action-data)) ERR_ALREADY_CLAIMED)
            
            ;; Update action verification status
            (map-set reward-actions { action-id: action-id }
                (merge action-data 
                    {
                        verified: approved,
                        verifier: (some tx-sender),
                        verification-date: (some stacks-block-height)
                    }
                )
            )
            
            ;; Update reputation
            (update-reputation-score participant (get action-type action-data) approved)
            
            ;; Distribute reward if approved
            (if approved
                (try! (mint-tokens participant (get reward-amount action-data)))
                true
            )
            
            ;; Update totals if approved
            (if approved
                (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) (get reward-amount action-data)))
                true
            )
            
            (ok approved)
        )
    )
)

(define-public (create-reward-program (program-name (string-ascii 64)) (description (string-ascii 256)) 
                                     (action-type (string-ascii 32)) (reward-per-action uint) 
                                     (total-budget uint) (duration-blocks uint) (participants-limit uint))
    (let (
        (program-id (var-get next-program-id))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (is-valid-action-type action-type) ERR_INVALID_ACTION)
        (asserts! (> total-budget u0) ERR_INVALID_AMOUNT)
        (asserts! (> participants-limit u0) ERR_INVALID_AMOUNT)
        
        (map-set reward-programs { program-id: program-id }
            {
                program-name: program-name,
                description: description,
                action-type: action-type,
                reward-per-action: reward-per-action,
                total-budget: total-budget,
                remaining-budget: total-budget,
                start-date: stacks-block-height,
                end-date: (+ stacks-block-height duration-blocks),
                participants-limit: participants-limit,
                current-participants: u0,
                status: STATUS_ACTIVE,
                created-by: tx-sender
            }
        )
        
        (var-set next-program-id (+ program-id u1))
        (ok program-id)
    )
)

(define-public (submit-research-contribution (research-type (string-ascii 64)) (title (string-ascii 128)) 
                                           (data-hash (string-ascii 64)) (impact-score uint))
    (let (
        (contribution-id (var-get next-contribution-id))
        (participant (map-get? participants { participant: tx-sender }))
    )
        (asserts! (is-some participant) ERR_PARTICIPANT_NOT_FOUND)
        (asserts! (get active (unwrap! participant ERR_PARTICIPANT_NOT_FOUND)) ERR_PARTICIPANT_NOT_FOUND)
        (asserts! (<= impact-score u100) ERR_INVALID_AMOUNT)
        
        (let (
            (multiplier (+ u100 (/ impact-score u2))) ;; Higher impact = higher multiplier
        )
            (map-set research-contributions { contribution-id: contribution-id }
                {
                    contributor: tx-sender,
                    research-type: research-type,
                    title: title,
                    data-hash: data-hash,
                    peer-reviews: u0,
                    impact-score: impact-score,
                    reward-multiplier: multiplier,
                    publication-date: stacks-block-height,
                    verified: false
                }
            )
            
            (var-set next-contribution-id (+ contribution-id u1))
            (ok contribution-id)
        )
    )
)

(define-public (claim-rewards)
    (let (
        (participant (map-get? participants { participant: tx-sender }))
    )
        (asserts! (is-some participant) ERR_PARTICIPANT_NOT_FOUND)
        
        (let (
            (participant-data (unwrap! participant ERR_PARTICIPANT_NOT_FOUND))
            (unclaimed-amount (- (get total-rewards-earned participant-data) 
                                (get total-rewards-claimed participant-data)))
        )
            (asserts! (> unclaimed-amount u0) ERR_INVALID_AMOUNT)
            
            (try! (mint-tokens tx-sender unclaimed-amount))
            
            (map-set participants { participant: tx-sender }
                (merge participant-data { total-rewards-claimed: (get total-rewards-earned participant-data) })
            )
            
            (ok unclaimed-amount)
        )
    )
)

(define-public (verify-kyc (participant principal))
    (let (
        (participant-data (map-get? participants { participant: participant }))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (is-some participant-data) ERR_PARTICIPANT_NOT_FOUND)
        
        (map-set participants { participant: participant }
            (merge (unwrap! participant-data ERR_PARTICIPANT_NOT_FOUND) { kyc-verified: true })
        )
        (ok true)
    )
)

(define-public (pause-program)
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (var-set program-status STATUS_PAUSED)
        (ok true)
    )
)

(define-public (resume-program)
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (var-set program-status STATUS_ACTIVE)
        (ok true)
    )
)

;; read-only functions
(define-read-only (get-participant-info (participant principal))
    (map-get? participants { participant: participant })
)

(define-read-only (get-action-details (action-id uint))
    (map-get? reward-actions { action-id: action-id })
)

(define-read-only (get-reward-program (program-id uint))
    (map-get? reward-programs { program-id: program-id })
)

(define-read-only (get-research-contribution (contribution-id uint))
    (map-get? research-contributions { contribution-id: contribution-id })
)

(define-read-only (get-token-balance (holder principal))
    (default-to u0 (get balance (map-get? token-balances { holder: holder })))
)

(define-read-only (get-system-stats)
    {
        total-participants: (var-get total-participants),
        total-actions: (var-get total-actions),
        total-rewards-distributed: (var-get total-rewards-distributed),
        contract-token-balance: (var-get contract-token-balance),
        program-status: (var-get program-status),
        next-action-id: (var-get next-action-id)
    }
)

(define-read-only (get-unclaimed-rewards (participant principal))
    (match (map-get? participants { participant: participant })
        participant-data
        (- (get total-rewards-earned participant-data) (get total-rewards-claimed participant-data))
        u0
    )
)

(define-read-only (calculate-potential-reward (participant principal) (action-type (string-ascii 32)))
    (match (map-get? participants { participant: participant })
        participant-data
        (let (
            (base-reward (get-reward-amount action-type))
            (reputation (get reputation-score participant-data))
        )
            (calculate-reputation-bonus reputation base-reward)
        )
        u0
    )
)

(define-read-only (get-verification-queue-item (action-id uint))
    (map-get? verification-queue { action-id: action-id })
)

(define-read-only (is-participant-active (participant principal))
    (match (map-get? participants { participant: participant })
        participant-data (get active participant-data)
        false
    )
)

(define-read-only (get-reputation-level (participant principal))
    (match (map-get? participants { participant: participant })
        participant-data
        (let (
            (score (get reputation-score participant-data))
        )
            (if (>= score u800) "EXCELLENT"
                (if (>= score u600) "GOOD"
                    (if (>= score u400) "AVERAGE"
                        (if (>= score u200) "POOR"
                            "VERY_POOR"))))
        )
        "UNKNOWN"
    )
)
