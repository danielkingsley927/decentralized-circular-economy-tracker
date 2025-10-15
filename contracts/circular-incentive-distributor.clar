;; Circular Incentive Distributor Contract
;; Distribute incentives for circular business practices, reward sustainable design choices,
;; calculate environmental benefits, track waste reduction outcomes, and promote circular economy adoption

;; Constants
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-INSUFFICIENT-FUNDS (err u201))
(define-constant ERR-REWARD-NOT-FOUND (err u202))
(define-constant ERR-INVALID-SCORE (err u203))
(define-constant ERR-PARTICIPANT-NOT-FOUND (err u204))
(define-constant ERR-ALREADY-CLAIMED (err u205))
(define-constant ERR-INVALID-PERIOD (err u206))

(define-constant CONTRACT-OWNER tx-sender)
(define-constant REWARD-POOL-INITIAL u1000000) ;; Initial reward pool
(define-constant MAX-SUSTAINABILITY-SCORE u100)
(define-constant CIRCULAR-DESIGN-BONUS u25)
(define-constant WASTE-REDUCTION-MULTIPLIER u2)

;; Reward tiers
(define-constant TIER-BRONZE u25)
(define-constant TIER-SILVER u50)
(define-constant TIER-GOLD u75)
(define-constant TIER-PLATINUM u90)

;; Data Structures
(define-map reward-programs
  { program-id: uint }
  {
    program-name: (string-ascii 100),
    administrator: principal,
    reward-type: (string-ascii 50),
    total-budget: uint,
    allocated-rewards: uint,
    active: bool,
    sustainability-threshold: uint,
    created-at: uint,
    expires-at: uint
  }
)

(define-map participant-profiles
  { participant: principal }
  {
    organization-name: (string-ascii 100),
    sustainability-score: uint,
    circular-practices-adopted: uint,
    total-rewards-earned: uint,
    waste-reduction-percentage: uint,
    environmental-impact-score: uint,
    participation-level: (string-ascii 20),
    joined-at: uint,
    last-updated: uint
  }
)

(define-map reward-distributions
  { distribution-id: uint }
  {
    program-id: uint,
    recipient: principal,
    reward-amount: uint,
    sustainability-score: uint,
    circular-practices: (list 10 (string-ascii 50)),
    environmental-benefits: uint,
    distributed-at: uint,
    claimed: bool,
    claim-deadline: uint
  }
)

(define-map environmental-benefits
  { benefit-id: uint }
  {
    participant: principal,
    benefit-type: (string-ascii 50),
    carbon-reduction: uint,
    waste-diverted: uint,
    resource-saved: uint,
    circular-rate: uint,
    monetary-value: uint,
    verification-status: (string-ascii 20),
    calculated-at: uint
  }
)

(define-map reduction-outcomes
  { outcome-id: uint }
  {
    participant: principal,
    period: uint,
    waste-baseline: uint,
    waste-current: uint,
    reduction-percentage: uint,
    methods-used: (list 5 (string-ascii 50)),
    cost-savings: uint,
    environmental-impact: uint,
    verified: bool,
    recorded-at: uint
  }
)

(define-map adoption-tracking
  { tracking-id: uint }
  {
    participant: principal,
    circular-practice: (string-ascii 100),
    adoption-date: uint,
    implementation-level: uint,
    impact-measurement: uint,
    business-benefits: uint,
    challenges-faced: (string-ascii 200),
    success-metrics: (list 5 uint)
  }
)

(define-map sustainable-design-rewards
  { design-id: uint }
  {
    designer: principal,
    design-category: (string-ascii 50),
    sustainability-features: (list 10 (string-ascii 50)),
    lifecycle-extension: uint,
    recyclability-score: uint,
    innovation-level: uint,
    reward-earned: uint,
    peer-validation: bool,
    awarded-at: uint
  }
)

;; Data Variables
(define-data-var next-program-id uint u1)
(define-data-var next-distribution-id uint u1)
(define-data-var next-benefit-id uint u1)
(define-data-var next-outcome-id uint u1)
(define-data-var next-tracking-id uint u1)
(define-data-var next-design-id uint u1)
(define-data-var total-reward-pool uint REWARD-POOL-INITIAL)
(define-data-var total-rewards-distributed uint u0)
(define-data-var active-participants uint u0)

;; Private Functions
(define-private (is-authorized (caller principal))
  (or (is-eq caller CONTRACT-OWNER)
      (is-some (map-get? participant-profiles { participant: caller }))
      (is-some (map-get? reward-programs { program-id: u1 }))))

(define-private (calculate-reward-amount (sustainability uint) (waste-reduction uint) (base-reward uint))
  (let ((sustainability-bonus (/ (* sustainability base-reward) MAX-SUSTAINABILITY-SCORE))
        (reduction-bonus (* waste-reduction WASTE-REDUCTION-MULTIPLIER))
        (tier-multiplier (determine-tier-multiplier sustainability)))
    (* (+ sustainability-bonus reduction-bonus base-reward) tier-multiplier)))

(define-private (determine-tier-multiplier (score uint))
  (if (>= score TIER-PLATINUM) u4
    (if (>= score TIER-GOLD) u3
      (if (>= score TIER-SILVER) u2 u1))))

(define-private (calculate-environmental-value (carbon-reduction uint) (waste-diverted uint) (resource-saved uint))
  (+ (* carbon-reduction u50) (* waste-diverted u10) (* resource-saved u25)))

(define-private (determine-participation-level (practices-adopted uint) (sustainability uint))
  (if (and (>= practices-adopted u8) (>= sustainability TIER-PLATINUM)) "champion"
    (if (and (>= practices-adopted u5) (>= sustainability TIER-GOLD)) "leader"
      (if (and (>= practices-adopted u3) (>= sustainability TIER-SILVER)) "adopter" "beginner"))))

(define-private (update-participant-stats (participant principal) (reward-amount uint) (sustainability uint))
  (match (map-get? participant-profiles { participant: participant })
    profile (map-set participant-profiles
              { participant: participant }
              (merge profile {
                total-rewards-earned: (+ (get total-rewards-earned profile) reward-amount),
                sustainability-score: sustainability,
                last-updated: block-height
              }))
    false))

;; Public Functions

;; Register as participant
(define-public (register-participant (organization-name (string-ascii 100)))
  (let ((caller tx-sender))
    (asserts! (is-none (map-get? participant-profiles { participant: caller })) ERR-PARTICIPANT-NOT-FOUND)
    (map-set participant-profiles
      { participant: caller }
      {
        organization-name: organization-name,
        sustainability-score: u0,
        circular-practices-adopted: u0,
        total-rewards-earned: u0,
        waste-reduction-percentage: u0,
        environmental-impact-score: u0,
        participation-level: "beginner",
        joined-at: block-height,
        last-updated: block-height
      })
    (var-set active-participants (+ (var-get active-participants) u1))
    (ok caller)))

;; Create reward program
(define-public (create-reward-program 
                (program-name (string-ascii 100))
                (reward-type (string-ascii 50))
                (total-budget uint)
                (sustainability-threshold uint)
                (duration uint))
  (let ((program-id (var-get next-program-id))
        (caller tx-sender))
    (asserts! (is-eq caller CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= total-budget (var-get total-reward-pool)) ERR-INSUFFICIENT-FUNDS)
    (map-set reward-programs
      { program-id: program-id }
      {
        program-name: program-name,
        administrator: caller,
        reward-type: reward-type,
        total-budget: total-budget,
        allocated-rewards: u0,
        active: true,
        sustainability-threshold: sustainability-threshold,
        created-at: block-height,
        expires-at: (+ block-height duration)
      })
    (var-set next-program-id (+ program-id u1))
    (var-set total-reward-pool (- (var-get total-reward-pool) total-budget))
    (ok program-id)))

;; Distribute rewards for sustainable practices
(define-public (distribute-rewards 
                (program-id uint)
                (recipient principal)
                (sustainability-score uint)
                (circular-practices (list 10 (string-ascii 50)))
                (base-reward uint))
  (let ((distribution-id (var-get next-distribution-id))
        (caller tx-sender))
    (asserts! (is-authorized caller) ERR-NOT-AUTHORIZED)
    (asserts! (<= sustainability-score MAX-SUSTAINABILITY-SCORE) ERR-INVALID-SCORE)
    (match (map-get? reward-programs { program-id: program-id })
      program (begin
                (asserts! (get active program) ERR-NOT-AUTHORIZED)
                (asserts! (>= sustainability-score (get sustainability-threshold program)) ERR-INVALID-SCORE)
                (let ((waste-reduction (default-to u0 
                        (get waste-reduction-percentage 
                          (map-get? participant-profiles { participant: recipient }))))
                      (reward-amount (calculate-reward-amount sustainability-score waste-reduction base-reward)))
                  (asserts! (<= (+ (get allocated-rewards program) reward-amount) 
                               (get total-budget program)) ERR-INSUFFICIENT-FUNDS)
                  (map-set reward-distributions
                    { distribution-id: distribution-id }
                    {
                      program-id: program-id,
                      recipient: recipient,
                      reward-amount: reward-amount,
                      sustainability-score: sustainability-score,
                      circular-practices: circular-practices,
                      environmental-benefits: u0, ;; To be calculated
                      distributed-at: block-height,
                      claimed: false,
                      claim-deadline: (+ block-height u1000) ;; 1000 blocks to claim
                    })
                  ;; Update program allocation
                  (map-set reward-programs
                    { program-id: program-id }
                    (merge program {
                      allocated-rewards: (+ (get allocated-rewards program) reward-amount)
                    }))
                  (update-participant-stats recipient reward-amount sustainability-score)
                  (var-set next-distribution-id (+ distribution-id u1))
                  (ok distribution-id)))
      ERR-REWARD-NOT-FOUND)))

;; Calculate environmental benefits
(define-public (calculate-environmental-benefits 
                (participant principal)
                (carbon-reduction uint)
                (waste-diverted uint)
                (resource-saved uint)
                (circular-rate uint))
  (let ((benefit-id (var-get next-benefit-id))
        (caller tx-sender))
    (asserts! (is-authorized caller) ERR-NOT-AUTHORIZED)
    (let ((monetary-value (calculate-environmental-value carbon-reduction waste-diverted resource-saved)))
      (map-set environmental-benefits
        { benefit-id: benefit-id }
        {
          participant: participant,
          benefit-type: "comprehensive-impact",
          carbon-reduction: carbon-reduction,
          waste-diverted: waste-diverted,
          resource-saved: resource-saved,
          circular-rate: circular-rate,
          monetary-value: monetary-value,
          verification-status: "pending",
          calculated-at: block-height
        })
      ;; Update participant environmental score
      (match (map-get? participant-profiles { participant: participant })
        profile (map-set participant-profiles
                  { participant: participant }
                  (merge profile {
                    environmental-impact-score: monetary-value,
                    last-updated: block-height
                  }))
        false)
      (var-set next-benefit-id (+ benefit-id u1))
      (ok monetary-value))))

;; Track waste reduction outcomes
(define-public (track-reduction-outcomes 
                (participant principal)
                (period uint)
                (waste-baseline uint)
                (waste-current uint)
                (methods-used (list 5 (string-ascii 50)))
                (cost-savings uint))
  (let ((outcome-id (var-get next-outcome-id))
        (caller tx-sender))
    (asserts! (is-authorized caller) ERR-NOT-AUTHORIZED)
    (let ((reduction-percentage (if (> waste-baseline u0)
                                  (/ (* (- waste-baseline waste-current) u100) waste-baseline)
                                  u0))
          (environmental-impact (calculate-environmental-value reduction-percentage u0 cost-savings)))
      (map-set reduction-outcomes
        { outcome-id: outcome-id }
        {
          participant: participant,
          period: period,
          waste-baseline: waste-baseline,
          waste-current: waste-current,
          reduction-percentage: reduction-percentage,
          methods-used: methods-used,
          cost-savings: cost-savings,
          environmental-impact: environmental-impact,
          verified: false,
          recorded-at: block-height
        })
      ;; Update participant profile
      (match (map-get? participant-profiles { participant: participant })
        profile (map-set participant-profiles
                  { participant: participant }
                  (merge profile {
                    waste-reduction-percentage: reduction-percentage,
                    last-updated: block-height
                  }))
        false)
      (var-set next-outcome-id (+ outcome-id u1))
      (ok reduction-percentage))))

;; Promote circular economy adoption
(define-public (promote-adoption 
                (participant principal)
                (circular-practice (string-ascii 100))
                (implementation-level uint)
                (impact-measurement uint)
                (business-benefits uint)
                (challenges-faced (string-ascii 200)))
  (let ((tracking-id (var-get next-tracking-id))
        (caller tx-sender))
    (asserts! (is-authorized caller) ERR-NOT-AUTHORIZED)
    (map-set adoption-tracking
      { tracking-id: tracking-id }
      {
        participant: participant,
        circular-practice: circular-practice,
        adoption-date: block-height,
        implementation-level: implementation-level,
        impact-measurement: impact-measurement,
        business-benefits: business-benefits,
        challenges-faced: challenges-faced,
        success-metrics: (list u0 u0 u0 u0 u0) ;; Placeholder for metrics
      })
    ;; Update participant adoption count
    (match (map-get? participant-profiles { participant: participant })
      profile (let ((new-practices (+ (get circular-practices-adopted profile) u1))
                    (new-sustainability (+ (get sustainability-score profile) implementation-level))
                    (new-level (determine-participation-level new-practices new-sustainability)))
                (map-set participant-profiles
                  { participant: participant }
                  (merge profile {
                    circular-practices-adopted: new-practices,
                    sustainability-score: new-sustainability,
                    participation-level: new-level,
                    last-updated: block-height
                  })))
      false)
    (var-set next-tracking-id (+ tracking-id u1))
    (ok tracking-id)))

;; Measure circular impact
(define-public (measure-circular-impact 
                (participant principal)
                (measurement-period uint))
  (let ((caller tx-sender))
    (asserts! (is-authorized caller) ERR-NOT-AUTHORIZED)
    (match (map-get? participant-profiles { participant: participant })
      profile (let ((impact-score (+ (get environmental-impact-score profile)
                                    (* (get circular-practices-adopted profile) u10)
                                    (get waste-reduction-percentage profile))))
                (ok {
                  participant: participant,
                  total-impact: impact-score,
                  circular-practices: (get circular-practices-adopted profile),
                  sustainability-score: (get sustainability-score profile),
                  participation-level: (get participation-level profile),
                  rewards-earned: (get total-rewards-earned profile),
                  measurement-date: block-height
                }))
      ERR-PARTICIPANT-NOT-FOUND)))

;; Reward sustainable design choices
(define-public (reward-sustainable-design 
                (design-category (string-ascii 50))
                (sustainability-features (list 10 (string-ascii 50)))
                (lifecycle-extension uint)
                (recyclability-score uint)
                (innovation-level uint))
  (let ((design-id (var-get next-design-id))
        (caller tx-sender))
    (asserts! (is-authorized caller) ERR-NOT-AUTHORIZED)
    (let ((feature-count (len sustainability-features))
          (design-score (+ lifecycle-extension recyclability-score innovation-level))
          (reward-amount (+ (* feature-count u100) (* design-score u10) CIRCULAR-DESIGN-BONUS)))
      (map-set sustainable-design-rewards
        { design-id: design-id }
        {
          designer: caller,
          design-category: design-category,
          sustainability-features: sustainability-features,
          lifecycle-extension: lifecycle-extension,
          recyclability-score: recyclability-score,
          innovation-level: innovation-level,
          reward-earned: reward-amount,
          peer-validation: false,
          awarded-at: block-height
        })
      (update-participant-stats caller reward-amount design-score)
      (var-set next-design-id (+ design-id u1))
      (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) reward-amount))
      (ok reward-amount))))

;; Claim distributed rewards
(define-public (claim-reward (distribution-id uint))
  (let ((caller tx-sender))
    (match (map-get? reward-distributions { distribution-id: distribution-id })
      distribution (begin
                     (asserts! (is-eq caller (get recipient distribution)) ERR-NOT-AUTHORIZED)
                     (asserts! (not (get claimed distribution)) ERR-ALREADY-CLAIMED)
                     (asserts! (<= block-height (get claim-deadline distribution)) ERR-INVALID-PERIOD)
                     (map-set reward-distributions
                       { distribution-id: distribution-id }
                       (merge distribution { claimed: true }))
                     (var-set total-rewards-distributed 
                              (+ (var-get total-rewards-distributed) (get reward-amount distribution)))
                     (ok (get reward-amount distribution)))
      ERR-REWARD-NOT-FOUND)))

;; Read-only functions
(define-read-only (get-reward-program (program-id uint))
  (map-get? reward-programs { program-id: program-id }))

(define-read-only (get-participant-profile (participant principal))
  (map-get? participant-profiles { participant: participant }))

(define-read-only (get-reward-distribution (distribution-id uint))
  (map-get? reward-distributions { distribution-id: distribution-id }))

(define-read-only (get-environmental-benefit (benefit-id uint))
  (map-get? environmental-benefits { benefit-id: benefit-id }))

(define-read-only (get-reduction-outcome (outcome-id uint))
  (map-get? reduction-outcomes { outcome-id: outcome-id }))

(define-read-only (get-adoption-tracking (tracking-id uint))
  (map-get? adoption-tracking { tracking-id: tracking-id }))

(define-read-only (get-design-reward (design-id uint))
  (map-get? sustainable-design-rewards { design-id: design-id }))

(define-read-only (get-platform-stats)
  {
    total-reward-pool: (var-get total-reward-pool),
    total-rewards-distributed: (var-get total-rewards-distributed),
    active-participants: (var-get active-participants),
    next-program-id: (var-get next-program-id),
    next-distribution-id: (var-get next-distribution-id)
  })

