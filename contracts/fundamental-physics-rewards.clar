;; title: fundamental-physics-rewards
;; version: 1.0.0
;; summary: Token incentives for dark matter research, detector operation, and theoretical physics contributions
;; description: Comprehensive reward system for incentivizing dark matter detection research and community governance

;; token definitions
(define-fungible-token dark-matter-token)

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u400))
(define-constant ERR_INSUFFICIENT_BALANCE (err u401))
(define-constant ERR_INVALID_REWARD_AMOUNT (err u402))
(define-constant ERR_RESEARCHER_NOT_FOUND (err u403))
(define-constant ERR_INVALID_CONTRIBUTION_TYPE (err u404))
(define-constant ERR_REWARD_ALREADY_CLAIMED (err u405))
(define-constant ERR_GOVERNANCE_PROPOSAL_NOT_FOUND (err u406))
(define-constant DETECTOR_OPERATION_REWARD u1000)
(define-constant DETECTION_EVENT_REWARD u500)
(define-constant CORRELATION_DISCOVERY_REWARD u2000)
(define-constant THEORETICAL_BREAKTHROUGH_REWARD u5000)
(define-constant MIN_GOVERNANCE_STAKE u100)
(define-constant PROPOSAL_VOTING_PERIOD u144) ;; ~24 hours in blocks

;; data vars
(define-data-var total-supply uint u10000000) ;; 10M initial supply
(define-data-var reward-pool uint u5000000) ;; 5M tokens for rewards
(define-data-var governance-treasury uint u2000000) ;; 2M tokens for governance
(define-data-var research-fund uint u3000000) ;; 3M tokens for research funding
(define-data-var proposal-counter uint u0)
(define-data-var reward-multiplier uint u100) ;; Base multiplier (100%)

;; data maps
(define-map researcher-profiles
  { researcher: principal }
  {
    total-contributions: uint,
    detector-operations: uint,
    detection-events: uint,
    correlation-discoveries: uint,
    theoretical-papers: uint,
    reputation-score: uint,
    total-rewards-earned: uint,
    specialization: (string-ascii 64),
    institution: (string-ascii 128),
    registration-date: uint
  }
)

(define-map reward-claims
  { claim-id: uint }
  {
    researcher: principal,
    contribution-type: (string-ascii 32),
    reward-amount: uint,
    evidence-hash: (string-ascii 64),
    claim-timestamp: uint,
    verified: bool,
    paid: bool,
    verifier: (optional principal)
  }
)

(define-map governance-proposals
  { proposal-id: uint }
  {
    proposer: principal,
    title: (string-ascii 128),
    description: (string-ascii 512),
    proposal-type: (string-ascii 32),
    funding-request: uint,
    votes-for: uint,
    votes-against: uint,
    voting-deadline: uint,
    executed: bool,
    minimum-quorum: uint
  }
)

(define-map governance-votes
  { proposal-id: uint, voter: principal }
  { vote-weight: uint, vote-direction: bool, vote-timestamp: uint }
)

(define-map research-grants
  { grant-id: uint }
  {
    recipient: principal,
    project-title: (string-ascii 128),
    funding-amount: uint,
    milestone-count: uint,
    completed-milestones: uint,
    grant-start: uint,
    grant-duration: uint,
    final-report-hash: (optional (string-ascii 64))
  }
)

(define-map maintenance-rewards
  { detector-id: uint, maintenance-period: uint }
  {
    operator: principal,
    uptime-percentage: uint,
    calibration-frequency: uint,
    reward-amount: uint,
    period-start: uint,
    period-end: uint
  }
)

;; public functions
(define-public (register-researcher
  (specialization (string-ascii 64))
  (institution (string-ascii 128)))
  (let ((current-profile (map-get? researcher-profiles {researcher: tx-sender})))
    (asserts! (is-none current-profile) ERR_UNAUTHORIZED)
    
    (map-set researcher-profiles
      {researcher: tx-sender}
      {
        total-contributions: u0,
        detector-operations: u0,
        detection-events: u0,
        correlation-discoveries: u0,
        theoretical-papers: u0,
        reputation-score: u100,
        total-rewards-earned: u0,
        specialization: specialization,
        institution: institution,
        registration-date: stacks-block-height
      }
    )
    
    ;; Mint initial registration bonus
    (try! (ft-mint? dark-matter-token u100 tx-sender))
    (ok true)
  )
)

(define-public (claim-detection-reward
  (contribution-type (string-ascii 32))
  (evidence-hash (string-ascii 64))
  (detector-id (optional uint)))
  (let ((claim-id (+ (var-get proposal-counter) u1))
        (reward-amount (calculate-reward-amount contribution-type))
        (profile (unwrap! (map-get? researcher-profiles {researcher: tx-sender}) ERR_RESEARCHER_NOT_FOUND)))
    
    (asserts! (> reward-amount u0) ERR_INVALID_REWARD_AMOUNT)
    (asserts! (<= reward-amount (var-get reward-pool)) ERR_INSUFFICIENT_BALANCE)
    
    (map-set reward-claims
      {claim-id: claim-id}
      {
        researcher: tx-sender,
        contribution-type: contribution-type,
        reward-amount: reward-amount,
        evidence-hash: evidence-hash,
        claim-timestamp: stacks-block-height,
        verified: false,
        paid: false,
        verifier: none
      }
    )
    
    (var-set proposal-counter claim-id)
    (ok claim-id)
  )
)

(define-public (verify-and-pay-reward (claim-id uint))
  (let ((claim (unwrap! (map-get? reward-claims {claim-id: claim-id}) ERR_REWARD_ALREADY_CLAIMED))
        (researcher (get researcher claim))
        (reward-amount (get reward-amount claim)))
    
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (not (get verified claim)) ERR_REWARD_ALREADY_CLAIMED)
    (asserts! (<= reward-amount (var-get reward-pool)) ERR_INSUFFICIENT_BALANCE)
    
    (map-set reward-claims
      {claim-id: claim-id}
      (merge claim {verified: true, paid: true, verifier: (some tx-sender)})
    )
    
    (var-set reward-pool (- (var-get reward-pool) reward-amount))
    
    (let ((profile (unwrap-panic (map-get? researcher-profiles {researcher: researcher}))))
      (map-set researcher-profiles
        {researcher: researcher}
        (merge profile {
          total-rewards-earned: (+ (get total-rewards-earned profile) reward-amount),
          reputation-score: (if (< (+ (get reputation-score profile) u10) u1000) (+ (get reputation-score profile) u10) u1000)
        })
      )
    )
    
    (try! (ft-mint? dark-matter-token reward-amount researcher))
    (ok true)
  )
)

(define-public (create-governance-proposal
  (title (string-ascii 128))
  (description (string-ascii 512))
  (proposal-type (string-ascii 32))
  (funding-request uint)
  (minimum-quorum uint))
  (let ((proposal-id (+ (var-get proposal-counter) u1))
        (stake-balance (ft-get-balance dark-matter-token tx-sender)))
    
    (asserts! (>= stake-balance MIN_GOVERNANCE_STAKE) ERR_INSUFFICIENT_BALANCE)
    (asserts! (<= funding-request (var-get governance-treasury)) ERR_INVALID_REWARD_AMOUNT)
    
    (map-set governance-proposals
      {proposal-id: proposal-id}
      {
        proposer: tx-sender,
        title: title,
        description: description,
        proposal-type: proposal-type,
        funding-request: funding-request,
        votes-for: u0,
        votes-against: u0,
        voting-deadline: (+ stacks-block-height PROPOSAL_VOTING_PERIOD),
        executed: false,
        minimum-quorum: minimum-quorum
      }
    )
    
    (var-set proposal-counter proposal-id)
    (ok proposal-id)
  )
)

(define-public (vote-on-proposal (proposal-id uint) (vote-direction bool))
  (let ((proposal (unwrap! (map-get? governance-proposals {proposal-id: proposal-id}) ERR_GOVERNANCE_PROPOSAL_NOT_FOUND))
        (vote-weight (ft-get-balance dark-matter-token tx-sender))
        (existing-vote (map-get? governance-votes {proposal-id: proposal-id, voter: tx-sender})))
    
    (asserts! (< stacks-block-height (get voting-deadline proposal)) ERR_UNAUTHORIZED)
    (asserts! (> vote-weight u0) ERR_INSUFFICIENT_BALANCE)
    (asserts! (is-none existing-vote) ERR_UNAUTHORIZED)
    
    (map-set governance-votes
      {proposal-id: proposal-id, voter: tx-sender}
      {vote-weight: vote-weight, vote-direction: vote-direction, vote-timestamp: stacks-block-height}
    )
    
    (let ((updated-proposal 
           (if vote-direction
             (merge proposal {votes-for: (+ (get votes-for proposal) vote-weight)})
             (merge proposal {votes-against: (+ (get votes-against proposal) vote-weight)}))))
      (map-set governance-proposals {proposal-id: proposal-id} updated-proposal)
    )
    
    (ok true)
  )
)

(define-public (execute-proposal (proposal-id uint))
  (let ((proposal (unwrap! (map-get? governance-proposals {proposal-id: proposal-id}) ERR_GOVERNANCE_PROPOSAL_NOT_FOUND)))
    (asserts! (>= stacks-block-height (get voting-deadline proposal)) ERR_UNAUTHORIZED)
    (asserts! (not (get executed proposal)) ERR_UNAUTHORIZED)
    (asserts! (> (get votes-for proposal) (get votes-against proposal)) ERR_UNAUTHORIZED)
    (asserts! (>= (+ (get votes-for proposal) (get votes-against proposal)) (get minimum-quorum proposal)) ERR_INSUFFICIENT_BALANCE)
    
    (map-set governance-proposals
      {proposal-id: proposal-id}
      (merge proposal {executed: true})
    )
    
    (let ((funding-amount (get funding-request proposal))
          (recipient (get proposer proposal)))
      (if (> funding-amount u0)
        (begin
          (var-set governance-treasury (- (var-get governance-treasury) funding-amount))
          (try! (ft-mint? dark-matter-token funding-amount recipient))
        )
        true
      )
    )
    
    (ok true)
  )
)

(define-public (award-maintenance-bonus
  (detector-id uint)
  (operator principal)
  (uptime-percentage uint)
  (calibration-frequency uint)
  (maintenance-period uint))
  (let ((reward-amount (calculate-maintenance-reward uptime-percentage calibration-frequency)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (<= uptime-percentage u100) ERR_INVALID_REWARD_AMOUNT)
    
    (map-set maintenance-rewards
      {detector-id: detector-id, maintenance-period: maintenance-period}
      {
        operator: operator,
        uptime-percentage: uptime-percentage,
        calibration-frequency: calibration-frequency,
        reward-amount: reward-amount,
        period-start: (- stacks-block-height u144),
        period-end: stacks-block-height
      }
    )
    
    (var-set reward-pool (- (var-get reward-pool) reward-amount))
    (try! (ft-mint? dark-matter-token reward-amount operator))
    (ok reward-amount)
  )
)

;; read only functions
(define-read-only (get-researcher-profile (researcher principal))
  (map-get? researcher-profiles {researcher: researcher})
)

(define-read-only (get-reward-claim (claim-id uint))
  (map-get? reward-claims {claim-id: claim-id})
)

(define-read-only (get-governance-proposal (proposal-id uint))
  (map-get? governance-proposals {proposal-id: proposal-id})
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? governance-votes {proposal-id: proposal-id, voter: voter})
)

(define-read-only (get-research-grant (grant-id uint))
  (map-get? research-grants {grant-id: grant-id})
)

(define-read-only (get-token-stats)
  {
    total-supply: (var-get total-supply),
    reward-pool: (var-get reward-pool),
    governance-treasury: (var-get governance-treasury),
    research-fund: (var-get research-fund),
    reward-multiplier: (var-get reward-multiplier)
  }
)

(define-read-only (calculate-reputation-bonus (reputation-score uint) (base-reward uint))
  (let ((bonus-multiplier (/ reputation-score u100)))
    (+ base-reward (/ (* base-reward bonus-multiplier) u10))
  )
)

(define-read-only (get-voting-power (voter principal))
  (ft-get-balance dark-matter-token voter)
)

(define-read-only (estimate-proposal-outcome (proposal-id uint))
  (let ((proposal (map-get? governance-proposals {proposal-id: proposal-id})))
    (match proposal
      some-proposal
      {
        votes-for: (get votes-for some-proposal),
        votes-against: (get votes-against some-proposal),
        total-votes: (+ (get votes-for some-proposal) (get votes-against some-proposal)),
        likely-outcome: (> (get votes-for some-proposal) (get votes-against some-proposal)),
        quorum-met: (>= (+ (get votes-for some-proposal) (get votes-against some-proposal)) (get minimum-quorum some-proposal))
      }
      {votes-for: u0, votes-against: u0, total-votes: u0, likely-outcome: false, quorum-met: false}
    )
  )
)

;; private functions
(define-private (calculate-reward-amount (contribution-type (string-ascii 32)))
  (let ((base-reward
         (if (is-eq contribution-type "detector-operation")
           DETECTOR_OPERATION_REWARD
           (if (is-eq contribution-type "detection-event")
             DETECTION_EVENT_REWARD
             (if (is-eq contribution-type "correlation-discovery")
               CORRELATION_DISCOVERY_REWARD
               (if (is-eq contribution-type "theoretical-breakthrough")
                 THEORETICAL_BREAKTHROUGH_REWARD
                 u0))))))
    (/ (* base-reward (var-get reward-multiplier)) u100)
  )
)

(define-private (calculate-maintenance-reward (uptime-percentage uint) (calibration-frequency uint))
  (let ((uptime-bonus (/ (* DETECTOR_OPERATION_REWARD uptime-percentage) u100))
        (calibration-bonus (* calibration-frequency u50)))
    (+ uptime-bonus calibration-bonus)
  )
)

(define-private (update-researcher-stats (researcher principal) (contribution-type (string-ascii 32)))
  (let ((profile (default-to
                  {total-contributions: u0, detector-operations: u0, detection-events: u0, 
                   correlation-discoveries: u0, theoretical-papers: u0, reputation-score: u100,
                   total-rewards-earned: u0, specialization: "", institution: "", registration-date: stacks-block-height}
                  (map-get? researcher-profiles {researcher: researcher}))))
    (let ((updated-profile
           (merge profile {
             total-contributions: (+ (get total-contributions profile) u1),
             detector-operations: (if (is-eq contribution-type "detector-operation")
                                   (+ (get detector-operations profile) u1)
                                   (get detector-operations profile)),
             detection-events: (if (is-eq contribution-type "detection-event")
                                (+ (get detection-events profile) u1)
                                (get detection-events profile)),
             correlation-discoveries: (if (is-eq contribution-type "correlation-discovery")
                                       (+ (get correlation-discoveries profile) u1)
                                       (get correlation-discoveries profile)),
             theoretical-papers: (if (is-eq contribution-type "theoretical-breakthrough")
                                  (+ (get theoretical-papers profile) u1)
                                  (get theoretical-papers profile))
           })))
      (map-set researcher-profiles {researcher: researcher} updated-profile)
    )
  )
)

