;; VolunteerFireChain Emergency Network - Training Certification Tracking
;; Track firefighter training requirements and certification maintenance for emergency readiness

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u300))
(define-constant ERR-TRAINING-NOT-FOUND (err u301))
(define-constant ERR-INVALID-STATUS (err u302))
(define-constant ERR-ALREADY-ENROLLED (err u303))
(define-constant ERR-NOT-ENROLLED (err u304))
(define-constant ERR-TRAINING-COMPLETED (err u305))
(define-constant ERR-INVALID-SCORE (err u306))
(define-constant ERR-PROVIDER-NOT-AUTHORIZED (err u307))

;; Training status constants
(define-constant STATUS-SCHEDULED u1)
(define-constant STATUS-IN-PROGRESS u2)
(define-constant STATUS-COMPLETED u3)
(define-constant STATUS-CANCELLED u4)
(define-constant STATUS-EXPIRED u5)

;; Training type constants
(define-constant TRAINING-BASIC-FIREFIGHTING u1)
(define-constant TRAINING-ADVANCED-FIREFIGHTING u2)
(define-constant TRAINING-EMT-BASIC u3)
(define-constant TRAINING-HAZMAT-OPERATIONS u4)
(define-constant TRAINING-RESCUE-OPERATIONS u5)
(define-constant TRAINING-LEADERSHIP u6)
(define-constant TRAINING-SAFETY-OFFICER u7)

;; Certification level constants
(define-constant CERT-LEVEL-BASIC u1)
(define-constant CERT-LEVEL-INTERMEDIATE u2)
(define-constant CERT-LEVEL-ADVANCED u3)
(define-constant CERT-LEVEL-INSTRUCTOR u4)

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var next-training-id uint u1)
(define-data-var next-enrollment-id uint u1)
(define-data-var total-trainings uint u0)
(define-data-var active-trainings uint u0)

;; Data maps
(define-map training-programs
  { training-id: uint }
  {
    provider: principal,
    training-type: uint,
    title: (string-ascii 100),
    description: (string-ascii 500),
    certification-level: uint,
    duration-hours: uint,
    max-participants: uint,
    current-participants: uint,
    start-date: uint,
    end-date: uint,
    status: uint,
    prerequisites: (list 10 uint),
    created-at: uint
  }
)

(define-map training-enrollments
  { enrollment-id: uint }
  {
    training-id: uint,
    volunteer-id: uint,
    volunteer-principal: principal,
    enrolled-at: uint,
    status: uint,
    completion-date: (optional uint),
    score: (optional uint),
    certificate-issued: bool,
    notes: (string-ascii 300)
  }
)

(define-map volunteer-training-records
  { volunteer-id: uint, training-type: uint }
  {
    total-hours: uint,
    last-completed: uint,
    certification-level: uint,
    renewal-due: uint,
    is-current: bool,
    training-history: (list 20 uint)
  }
)

(define-map training-providers
  { provider: principal }
  {
    name: (string-ascii 100),
    accreditation-number: (string-ascii 50),
    authorized-training-types: (list 20 uint),
    is-active: bool,
    registered-at: uint
  }
)

(define-map certification-requirements
  { training-type: uint }
  {
    required-hours: uint,
    renewal-period: uint,
    prerequisite-types: (list 5 uint),
    minimum-score: uint,
    is-mandatory: bool
  }
)

(define-map training-materials
  { training-id: uint, material-id: uint }
  {
    title: (string-ascii 100),
    content-hash: (string-ascii 64),
    material-type: (string-ascii 20),
    upload-date: uint,
    is-required: bool
  }
)

;; Private functions
(define-private (is-authorized-admin (caller principal))
  (is-eq caller (var-get contract-owner))
)

(define-private (is-authorized-provider (caller principal))
  (or (is-eq caller (var-get contract-owner))
      (is-some (map-get? training-providers { provider: caller })))
)

(define-private (is-valid-training-status (status uint))
  (or (is-eq status STATUS-SCHEDULED)
      (is-eq status STATUS-IN-PROGRESS)
      (is-eq status STATUS-COMPLETED)
      (is-eq status STATUS-CANCELLED)
      (is-eq status STATUS-EXPIRED))
)

(define-private (is-valid-training-type (training-type uint))
  (or (is-eq training-type TRAINING-BASIC-FIREFIGHTING)
      (is-eq training-type TRAINING-ADVANCED-FIREFIGHTING)
      (is-eq training-type TRAINING-EMT-BASIC)
      (is-eq training-type TRAINING-HAZMAT-OPERATIONS)
      (is-eq training-type TRAINING-RESCUE-OPERATIONS)
      (is-eq training-type TRAINING-LEADERSHIP)
      (is-eq training-type TRAINING-SAFETY-OFFICER))
)

(define-private (is-valid-cert-level (level uint))
  (or (is-eq level CERT-LEVEL-BASIC)
      (is-eq level CERT-LEVEL-INTERMEDIATE)
      (is-eq level CERT-LEVEL-ADVANCED)
      (is-eq level CERT-LEVEL-INSTRUCTOR))
)

(define-private (calculate-renewal-date (training-type uint) (completion-date uint))
  (let ((requirements (map-get? certification-requirements { training-type: training-type })))
    (match requirements
      req (+ completion-date (get renewal-period req))
      (+ completion-date u52560000) ;; Default 2 years if not specified
    )
  )
)

(define-private (check-prerequisites (volunteer-id uint) (required-types (list 5 uint)))
  (fold check-single-prerequisite required-types true)
)

(define-private (check-single-prerequisite (training-type uint) (acc bool))
  (and acc
    (match (map-get? volunteer-training-records { volunteer-id: u1, training-type: training-type })
      record (get is-current record)
      false
    )
  )
)

;; Public functions
(define-public (register-training-provider
    (provider principal)
    (name (string-ascii 100))
    (accreditation-number (string-ascii 50))
    (authorized-training-types (list 20 uint)))
  (begin
    (asserts! (is-authorized-admin tx-sender) ERR-NOT-AUTHORIZED)
    (map-set training-providers
      { provider: provider }
      {
        name: name,
        accreditation-number: accreditation-number,
        authorized-training-types: authorized-training-types,
        is-active: true,
        registered-at: stacks-stacks-block-height
      }
    )
    (ok true)
  )
)

(define-public (create-training-program
    (training-type uint)
    (title (string-ascii 100))
    (description (string-ascii 500))
    (certification-level uint)
    (duration-hours uint)
    (max-participants uint)
    (start-date uint)
    (end-date uint)
    (prerequisites (list 10 uint)))
  (let ((training-id (var-get next-training-id))
        (caller tx-sender))
    (asserts! (is-authorized-provider caller) ERR-PROVIDER-NOT-AUTHORIZED)
    (asserts! (is-valid-training-type training-type) ERR-INVALID-STATUS)
    (asserts! (is-valid-cert-level certification-level) ERR-INVALID-STATUS)
    
    ;; Create training program
    (map-set training-programs
      { training-id: training-id }
      {
        provider: caller,
        training-type: training-type,
        title: title,
        description: description,
        certification-level: certification-level,
        duration-hours: duration-hours,
        max-participants: max-participants,
        current-participants: u0,
        start-date: start-date,
        end-date: end-date,
        status: STATUS-SCHEDULED,
        prerequisites: prerequisites,
        created-at: stacks-block-height
      }
    )
    
    ;; Update counters
    (var-set next-training-id (+ training-id u1))
    (var-set total-trainings (+ (var-get total-trainings) u1))
    (var-set active-trainings (+ (var-get active-trainings) u1))
    
    (ok training-id)
  )
)

(define-public (enroll-in-training
    (training-id uint)
    (volunteer-id uint))
  (let ((training (unwrap! (map-get? training-programs { training-id: training-id }) ERR-TRAINING-NOT-FOUND))
        (enrollment-id (var-get next-enrollment-id)))
    (asserts! (< (get current-participants training) (get max-participants training)) ERR-ALREADY-ENROLLED)
    (asserts! (is-eq (get status training) STATUS-SCHEDULED) ERR-INVALID-STATUS)
    
    ;; Create enrollment record
    (map-set training-enrollments
      { enrollment-id: enrollment-id }
      {
        training-id: training-id,
        volunteer-id: volunteer-id,
        volunteer-principal: tx-sender,
        enrolled-at: stacks-block-height,
        status: STATUS-SCHEDULED,
        completion-date: none,
        score: none,
        certificate-issued: false,
        notes: ""
      }
    )
    
    ;; Update participant count
    (map-set training-programs
      { training-id: training-id }
      (merge training { current-participants: (+ (get current-participants training) u1) })
    )
    
    (var-set next-enrollment-id (+ enrollment-id u1))
    (ok enrollment-id)
  )
)

(define-public (start-training (training-id uint))
  (let ((training (unwrap! (map-get? training-programs { training-id: training-id }) ERR-TRAINING-NOT-FOUND)))
    (asserts! (or (is-eq tx-sender (get provider training))
                  (is-authorized-admin tx-sender)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status training) STATUS-SCHEDULED) ERR-INVALID-STATUS)
    
    (map-set training-programs
      { training-id: training-id }
      (merge training { status: STATUS-IN-PROGRESS })
    )
    
    (ok true)
  )
)

(define-public (complete-training
    (enrollment-id uint)
    (score uint)
    (notes (string-ascii 300)))
  (let ((enrollment (unwrap! (map-get? training-enrollments { enrollment-id: enrollment-id }) ERR-NOT-ENROLLED))
        (training (unwrap! (map-get? training-programs { training-id: (get training-id enrollment) }) ERR-TRAINING-NOT-FOUND)))
    (asserts! (or (is-eq tx-sender (get provider training))
                  (is-authorized-admin tx-sender)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status enrollment) STATUS-IN-PROGRESS) ERR-INVALID-STATUS)
    (asserts! (<= score u100) ERR-INVALID-SCORE)
    
    ;; Update enrollment record
    (map-set training-enrollments
      { enrollment-id: enrollment-id }
      (merge enrollment {
        status: STATUS-COMPLETED,
        completion-date: (some stacks-block-height),
        score: (some score),
        certificate-issued: (>= score u70),
        notes: notes
      })
    )
    
    ;; Update volunteer training record
    (let ((training-type (get training-type training))
          (volunteer-id (get volunteer-id enrollment))
          (current-record (default-to
            { total-hours: u0, last-completed: u0, certification-level: u0, 
              renewal-due: u0, is-current: false, training-history: (list) }
            (map-get? volunteer-training-records { volunteer-id: volunteer-id, training-type: training-type }))))
      
      (if (>= score u70)
        (map-set volunteer-training-records
          { volunteer-id: volunteer-id, training-type: training-type }
          (merge current-record {
            total-hours: (+ (get total-hours current-record) (get duration-hours training)),
            last-completed: stacks-block-height,
            certification-level: (get certification-level training),
            renewal-due: (calculate-renewal-date training-type stacks-block-height),
            is-current: true,
            training-history: (unwrap-panic (as-max-len? 
                               (append (get training-history current-record) (get training-id enrollment)) 
                               u20))
          })
        )
        false
      )
    )
    
    (ok true)
  )
)

(define-public (update-training-status (training-id uint) (new-status uint))
  (let ((training (unwrap! (map-get? training-programs { training-id: training-id }) ERR-TRAINING-NOT-FOUND)))
    (asserts! (or (is-eq tx-sender (get provider training))
                  (is-authorized-admin tx-sender)) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-training-status new-status) ERR-INVALID-STATUS)
    
    ;; Update active training count
    (if (and (not (is-eq (get status training) STATUS-COMPLETED))
             (not (is-eq (get status training) STATUS-CANCELLED))
             (or (is-eq new-status STATUS-COMPLETED) (is-eq new-status STATUS-CANCELLED)))
      (var-set active-trainings (- (var-get active-trainings) u1))
      false
    )
    
    (map-set training-programs
      { training-id: training-id }
      (merge training { status: new-status })
    )
    
    (ok true)
  )
)

(define-public (set-certification-requirements
    (training-type uint)
    (required-hours uint)
    (renewal-period uint)
    (prerequisite-types (list 5 uint))
    (minimum-score uint)
    (is-mandatory bool))
  (begin
    (asserts! (is-authorized-admin tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-training-type training-type) ERR-INVALID-STATUS)
    
    (map-set certification-requirements
      { training-type: training-type }
      {
        required-hours: required-hours,
        renewal-period: renewal-period,
        prerequisite-types: prerequisite-types,
        minimum-score: minimum-score,
        is-mandatory: is-mandatory
      }
    )
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-training-program (training-id uint))
  (map-get? training-programs { training-id: training-id })
)

(define-read-only (get-training-enrollment (enrollment-id uint))
  (map-get? training-enrollments { enrollment-id: enrollment-id })
)

(define-read-only (get-volunteer-training-record (volunteer-id uint) (training-type uint))
  (map-get? volunteer-training-records { volunteer-id: volunteer-id, training-type: training-type })
)

(define-read-only (get-training-provider (provider principal))
  (map-get? training-providers { provider: provider })
)

(define-read-only (get-certification-requirements (training-type uint))
  (map-get? certification-requirements { training-type: training-type })
)

(define-read-only (get-total-trainings)
  (var-get total-trainings)
)

(define-read-only (get-active-trainings)
  (var-get active-trainings)
)

(define-read-only (is-volunteer-certified (volunteer-id uint) (training-type uint))
  (match (map-get? volunteer-training-records { volunteer-id: volunteer-id, training-type: training-type })
    record (and (get is-current record) (> (get renewal-due record) stacks-block-height))
    false
  )
)

(define-read-only (get-certification-expiry (volunteer-id uint) (training-type uint))
  (match (map-get? volunteer-training-records { volunteer-id: volunteer-id, training-type: training-type })
    record (some (get renewal-due record))
    none
  )
)

;; Admin functions
(define-public (set-contract-owner (new-owner principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (var-set contract-owner new-owner)
    (ok true)
  )
)

