;; VolunteerFireChain Emergency Network - Emergency Service Rewards
;; Token rewards for volunteer firefighters maintaining training and responding to emergencies

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u400))
(define-constant ERR-VOLUNTEER-NOT-FOUND (err u401))
(define-constant ERR-INSUFFICIENT-BALANCE (err u402))
(define-constant ERR-INVALID-AMOUNT (err u403))
(define-constant ERR-REWARD-ALREADY-CLAIMED (err u404))
(define-constant ERR-REWARD-NOT-ELIGIBLE (err u405))
(define-constant ERR-INVALID-PERIOD (err u406))
(define-constant ERR-TRANSFER-FAILED (err u407))

;; Reward type constants
(define-constant REWARD-TRAINING-COMPLETION u1)
(define-constant REWARD-EMERGENCY-RESPONSE u2)
(define-constant REWARD-PERFECT-ATTENDANCE u3)
(define-constant REWARD-LEADERSHIP u4)
(define-constant REWARD-COMMUNITY-SERVICE u5)
(define-constant REWARD-SAFETY-RECORD u6)
(define-constant REWARD-MENTORSHIP u7)

;; Token constants
(define-constant TOKEN-NAME "VolunteerFire")
(define-constant TOKEN-SYMBOL "VFIRE")
(define-constant TOKEN-DECIMALS u6)
(define-constant MICROSTACKS u1000000)

;; Reward amounts (in microSTX)
(define-constant TRAINING-REWARD u50000000) ;; 50 STX
(define-constant RESPONSE-REWARD u25000000) ;; 25 STX
(define-constant ATTENDANCE-REWARD u100000000) ;; 100 STX
(define-constant LEADERSHIP-REWARD u75000000) ;; 75 STX
(define-constant SERVICE-REWARD u30000000) ;; 30 STX
(define-constant SAFETY-REWARD u60000000) ;; 60 STX
(define-constant MENTORSHIP-REWARD u40000000) ;; 40 STX

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var total-rewards-distributed uint u0)
(define-data-var total-active-volunteers uint u0)
(define-data-var reward-pool-balance uint u0)
(define-data-var next-reward-id uint u1)

;; Data maps
(define-map volunteer-balances
  { volunteer: principal }
  { balance: uint, total-earned: uint, last-claim: uint }
)

(define-map reward-records
  { reward-id: uint }
  {
    volunteer: principal,
    reward-type: uint,
    amount: uint,
    reason: (string-ascii 200),
    awarded-at: uint,
    awarded-by: principal,
    claimed: bool,
    claimed-at: (optional uint),
    incident-id: (optional uint),
    training-id: (optional uint)
  }
)

(define-map volunteer-performance
  { volunteer: principal, period: uint }
  {
    emergency-responses: uint,
    training-completed: uint,
    attendance-rate: uint,
    leadership-activities: uint,
    community-service-hours: uint,
    safety-violations: uint,
    mentorship-sessions: uint
  }
)

(define-map reward-eligibility
  { volunteer: principal, reward-type: uint }
  {
    last-awarded: uint,
    total-awards: uint,
    next-eligible: uint,
    is-eligible: bool
  }
)

(define-map seasonal-bonuses
  { season: uint, volunteer: principal }
  {
    base-performance-score: uint,
    bonus-multiplier: uint,
    bonus-amount: uint,
    awarded: bool
  }
)

(define-map achievement-badges
  { volunteer: principal, achievement-type: uint }
  {
    earned-at: uint,
    level: uint,
    badge-name: (string-ascii 50),
    reward-amount: uint,
    is-active: bool
  }
)

;; Private functions
(define-private (is-authorized-admin (caller principal))
  (is-eq caller (var-get contract-owner))
)

(define-private (is-valid-reward-type (reward-type uint))
  (or (is-eq reward-type REWARD-TRAINING-COMPLETION)
      (is-eq reward-type REWARD-EMERGENCY-RESPONSE)
      (is-eq reward-type REWARD-PERFECT-ATTENDANCE)
      (is-eq reward-type REWARD-LEADERSHIP)
      (is-eq reward-type REWARD-COMMUNITY-SERVICE)
      (is-eq reward-type REWARD-SAFETY-RECORD)
      (is-eq reward-type REWARD-MENTORSHIP))
)

(define-private (get-reward-amount (reward-type uint))
  (if (is-eq reward-type REWARD-TRAINING-COMPLETION)
    TRAINING-REWARD
    (if (is-eq reward-type REWARD-EMERGENCY-RESPONSE)
      RESPONSE-REWARD
      (if (is-eq reward-type REWARD-PERFECT-ATTENDANCE)
        ATTENDANCE-REWARD
        (if (is-eq reward-type REWARD-LEADERSHIP)
          LEADERSHIP-REWARD
          (if (is-eq reward-type REWARD-COMMUNITY-SERVICE)
            SERVICE-REWARD
            (if (is-eq reward-type REWARD-SAFETY-RECORD)
              SAFETY-REWARD
              MENTORSHIP-REWARD
            )
          )
        )
      )
    )
  )
)

(define-private (calculate-performance-score (volunteer principal) (period uint))
  (let ((performance (default-to
    { emergency-responses: u0, training-completed: u0, attendance-rate: u0,
      leadership-activities: u0, community-service-hours: u0, safety-violations: u0,
      mentorship-sessions: u0 }
    (map-get? volunteer-performance { volunteer: volunteer, period: period }))))
    
    ;; Calculate weighted performance score
    (+ (* (get emergency-responses performance) u10)
       (* (get training-completed performance) u8)
       (* (get attendance-rate performance) u5)
       (* (get leadership-activities performance) u12)
       (* (get community-service-hours performance) u3)
       (- u0 (* (get safety-violations performance) u15))
       (* (get mentorship-sessions performance) u7)
    )
  )
)

(define-private (update-volunteer-balance (volunteer principal) (amount uint) (add bool))
  (let ((current-balance (default-to
    { balance: u0, total-earned: u0, last-claim: u0 }
    (map-get? volunteer-balances { volunteer: volunteer }))))
    
    (if add
      (map-set volunteer-balances
        { volunteer: volunteer }
        { balance: (+ (get balance current-balance) amount),
          total-earned: (+ (get total-earned current-balance) amount),
          last-claim: (get last-claim current-balance) })
      (map-set volunteer-balances
        { volunteer: volunteer }
        { balance: (- (get balance current-balance) amount),
          total-earned: (get total-earned current-balance),
          last-claim: stacks-stacks-block-height })
    )
  )
)

;; Public functions
(define-public (award-reward
    (volunteer principal)
    (reward-type uint)
    (reason (string-ascii 200))
    (incident-id (optional uint))
    (training-id (optional uint)))
  (let ((reward-id (var-get next-reward-id))
        (amount (get-reward-amount reward-type)))
    (asserts! (is-authorized-admin tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-reward-type reward-type) ERR-INVALID-AMOUNT)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    
    ;; Create reward record
    (map-set reward-records
      { reward-id: reward-id }
      {
        volunteer: volunteer,
        reward-type: reward-type,
        amount: amount,
        reason: reason,
        awarded-at: stacks-block-height,
        awarded-by: tx-sender,
        claimed: false,
        claimed-at: none,
        incident-id: incident-id,
        training-id: training-id
      }
    )
    
    ;; Update volunteer balance
    (update-volunteer-balance volunteer amount true)
    
    ;; Update eligibility tracking
    (map-set reward-eligibility
      { volunteer: volunteer, reward-type: reward-type }
      {
        last-awarded: stacks-block-height,
        total-awards: (+ (get total-awards (default-to { last-awarded: u0, total-awards: u0, next-eligible: u0, is-eligible: true }
                         (map-get? reward-eligibility { volunteer: volunteer, reward-type: reward-type }))) u1),
        next-eligible: (+ stacks-block-height u1440), ;; Next eligible after 1 day
        is-eligible: true
      }
    )
    
    ;; Update counters
    (var-set next-reward-id (+ reward-id u1))
    (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) amount))
    
    (ok reward-id)
  )
)

(define-public (claim-reward (reward-id uint))
  (let ((reward (unwrap! (map-get? reward-records { reward-id: reward-id }) ERR-REWARD-NOT-ELIGIBLE))
        (volunteer (get volunteer reward)))
    (asserts! (is-eq tx-sender volunteer) ERR-NOT-AUTHORIZED)
    (asserts! (not (get claimed reward)) ERR-REWARD-ALREADY-CLAIMED)
    
    ;; Transfer STX to volunteer (simplified - in practice would use STX transfer)
    ;; For this example, we'll just mark as claimed
    (map-set reward-records
      { reward-id: reward-id }
      (merge reward { claimed: true, claimed-at: (some stacks-block-height) })
    )
    
    ;; Update last claim time
    (let ((balance-info (unwrap! (map-get? volunteer-balances { volunteer: volunteer }) ERR-VOLUNTEER-NOT-FOUND)))
      (map-set volunteer-balances
        { volunteer: volunteer }
        (merge balance-info { last-claim: stacks-block-height })
      )
    )
    
    (ok (get amount reward))
  )
)

(define-public (update-volunteer-performance
    (volunteer principal)
    (period uint)
    (emergency-responses uint)
    (training-completed uint)
    (attendance-rate uint)
    (leadership-activities uint)
    (community-service-hours uint)
    (safety-violations uint)
    (mentorship-sessions uint))
  (begin
    (asserts! (is-authorized-admin tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (<= attendance-rate u100) ERR-INVALID-AMOUNT)
    
    (map-set volunteer-performance
      { volunteer: volunteer, period: period }
      {
        emergency-responses: emergency-responses,
        training-completed: training-completed,
        attendance-rate: attendance-rate,
        leadership-activities: leadership-activities,
        community-service-hours: community-service-hours,
        safety-violations: safety-violations,
        mentorship-sessions: mentorship-sessions
      }
    )
    
    (ok true)
  )
)

(define-public (award-seasonal-bonus (volunteer principal) (season uint))
  (let ((performance-score (calculate-performance-score volunteer season))
        (bonus-multiplier (if (>= performance-score u100) u3
                         (if (>= performance-score u75) u2
                         (if (>= performance-score u50) u1 u0))))
        (bonus-amount (* TRAINING-REWARD bonus-multiplier)))
    (asserts! (is-authorized-admin tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (> bonus-multiplier u0) ERR-REWARD-NOT-ELIGIBLE)
    
    ;; Check if already awarded for this season
    (asserts! (is-none (map-get? seasonal-bonuses { season: season, volunteer: volunteer })) ERR-REWARD-ALREADY-CLAIMED)
    
    ;; Award seasonal bonus
    (map-set seasonal-bonuses
      { season: season, volunteer: volunteer }
      {
        base-performance-score: performance-score,
        bonus-multiplier: bonus-multiplier,
        bonus-amount: bonus-amount,
        awarded: true
      }
    )
    
    ;; Update volunteer balance
    (update-volunteer-balance volunteer bonus-amount true)
    
    (ok bonus-amount)
  )
)

(define-public (award-achievement-badge
    (volunteer principal)
    (achievement-type uint)
    (level uint)
    (badge-name (string-ascii 50))
    (reward-amount uint))
  (begin
    (asserts! (is-authorized-admin tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (> reward-amount u0) ERR-INVALID-AMOUNT)
    
    (map-set achievement-badges
      { volunteer: volunteer, achievement-type: achievement-type }
      {
        earned-at: stacks-block-height,
        level: level,
        badge-name: badge-name,
        reward-amount: reward-amount,
        is-active: true
      }
    )
    
    ;; Update volunteer balance
    (update-volunteer-balance volunteer reward-amount true)
    
    (ok true)
  )
)

(define-public (fund-reward-pool (amount uint))
  (begin
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    ;; In practice, this would transfer STX to the contract
    (var-set reward-pool-balance (+ (var-get reward-pool-balance) amount))
    (ok true)
  )
)

(define-public (withdraw-from-balance (amount uint))
  (let ((volunteer tx-sender)
        (balance-info (unwrap! (map-get? volunteer-balances { volunteer: volunteer }) ERR-VOLUNTEER-NOT-FOUND)))
    (asserts! (>= (get balance balance-info) amount) ERR-INSUFFICIENT-BALANCE)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    
    ;; Update balance
    (update-volunteer-balance volunteer amount false)
    
    ;; In practice, this would transfer STX to the volunteer
    (ok amount)
  )
)

;; Read-only functions
(define-read-only (get-volunteer-balance (volunteer principal))
  (map-get? volunteer-balances { volunteer: volunteer })
)

(define-read-only (get-reward-record (reward-id uint))
  (map-get? reward-records { reward-id: reward-id })
)

(define-read-only (get-volunteer-performance (volunteer principal) (period uint))
  (map-get? volunteer-performance { volunteer: volunteer, period: period })
)

(define-read-only (get-reward-eligibility (volunteer principal) (reward-type uint))
  (map-get? reward-eligibility { volunteer: volunteer, reward-type: reward-type })
)

(define-read-only (get-seasonal-bonus (volunteer principal) (season uint))
  (map-get? seasonal-bonuses { season: season, volunteer: volunteer })
)

(define-read-only (get-achievement-badge (volunteer principal) (achievement-type uint))
  (map-get? achievement-badges { volunteer: volunteer, achievement-type: achievement-type })
)

(define-read-only (get-total-rewards-distributed)
  (var-get total-rewards-distributed)
)

(define-read-only (get-reward-pool-balance)
  (var-get reward-pool-balance)
)

(define-read-only (calculate-volunteer-score (volunteer principal) (period uint))
  (calculate-performance-score volunteer period)
)

(define-read-only (is-reward-claimable (reward-id uint))
  (match (map-get? reward-records { reward-id: reward-id })
    reward (and (not (get claimed reward)) (> stacks-block-height (get awarded-at reward)))
    false
  )
)

;; Admin functions
(define-public (set-reward-amounts
    (training-amount uint)
    (response-amount uint)
    (attendance-amount uint)
    (leadership-amount uint)
    (service-amount uint)
    (safety-amount uint)
    (mentorship-amount uint))
  (begin
    (asserts! (is-authorized-admin tx-sender) ERR-NOT-AUTHORIZED)
    ;; In practice, these would be stored in data variables
    ;; For this example, amounts are constants
    (ok true)
  )
)

(define-public (emergency-withdraw (amount uint) (recipient principal))
  (begin
    (asserts! (is-authorized-admin tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (<= amount (var-get reward-pool-balance)) ERR-INSUFFICIENT-BALANCE)
    (var-set reward-pool-balance (- (var-get reward-pool-balance) amount))
    ;; In practice, this would transfer STX to recipient
    (ok amount)
  )
)

(define-public (set-contract-owner (new-owner principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (var-set contract-owner new-owner)
    (ok true)
  )
)

