;; VolunteerFireChain Emergency Network - Volunteer Firefighter Registry
;; Register volunteer firefighters with training certifications and availability for emergency response

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ALREADY-REGISTERED (err u101))
(define-constant ERR-NOT-FOUND (err u102))
(define-constant ERR-INVALID-STATUS (err u103))
(define-constant ERR-CERTIFICATION-EXPIRED (err u104))
(define-constant ERR-INVALID-CERTIFICATION (err u105))

;; Status constants
(define-constant STATUS-ACTIVE u1)
(define-constant STATUS-INACTIVE u2)
(define-constant STATUS-ON-CALL u3)
(define-constant STATUS-TRAINING u4)

;; Certification level constants
(define-constant CERT-FIREFIGHTER-I u1)
(define-constant CERT-FIREFIGHTER-II u2)
(define-constant CERT-EMT-BASIC u3)
(define-constant CERT-HAZMAT-OPS u4)
(define-constant CERT-OFFICER u5)

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var next-volunteer-id uint u1)
(define-data-var total-volunteers uint u0)
(define-data-var active-volunteers uint u0)

;; Data maps
(define-map volunteers
  { volunteer-id: uint }
  {
    owner: principal,
    first-name: (string-ascii 50),
    last-name: (string-ascii 50),
    department: (string-ascii 100),
    status: uint,
    registration-date: uint,
    last-active: uint,
    contact-info: (string-ascii 200),
    years-experience: uint,
    specializations: (list 10 uint),
    availability-hours: (list 7 uint)
  }
)

(define-map volunteer-certifications
  { volunteer-id: uint, cert-type: uint }
  {
    issue-date: uint,
    expiry-date: uint,
    issuing-authority: (string-ascii 100),
    certification-number: (string-ascii 50),
    is-active: bool
  }
)

(define-map principal-to-volunteer
  { owner: principal }
  { volunteer-id: uint }
)

(define-map department-volunteers
  { department: (string-ascii 100) }
  { count: uint, volunteer-ids: (list 100 uint) }
)

(define-map volunteer-availability
  { volunteer-id: uint }
  {
    is-available: bool,
    last-updated: uint,
    unavailable-until: uint,
    reason: (string-ascii 100)
  }
)

;; Private functions
(define-private (is-authorized (caller principal))
  (or (is-eq caller (var-get contract-owner))
      (is-some (map-get? principal-to-volunteer { owner: caller })))
)

(define-private (is-valid-status (status uint))
  (or (is-eq status STATUS-ACTIVE)
      (is-eq status STATUS-INACTIVE)
      (is-eq status STATUS-ON-CALL)
      (is-eq status STATUS-TRAINING))
)

(define-private (is-valid-certification (cert-type uint))
  (or (is-eq cert-type CERT-FIREFIGHTER-I)
      (is-eq cert-type CERT-FIREFIGHTER-II)
      (is-eq cert-type CERT-EMT-BASIC)
      (is-eq cert-type CERT-HAZMAT-OPS)
      (is-eq cert-type CERT-OFFICER))
)

(define-private (update-department-count (department (string-ascii 100)) (volunteer-id uint) (add bool))
  (let ((current-data (default-to { count: u0, volunteer-ids: (list) } 
                                  (map-get? department-volunteers { department: department }))))
    (begin
      (if add
        (map-set department-volunteers
          { department: department }
          { count: (+ (get count current-data) u1),
            volunteer-ids: (unwrap-panic (as-max-len? 
                                          (append (get volunteer-ids current-data) volunteer-id) 
                                          u100)) })
        (map-set department-volunteers
          { department: department }
          { count: (- (get count current-data) u1),
            volunteer-ids: (filter (lambda (id) (not (is-eq id volunteer-id)))
                                  (get volunteer-ids current-data)) })
      )
      true
    )
  )
)

;; Public functions
(define-public (register-volunteer
    (first-name (string-ascii 50))
    (last-name (string-ascii 50))
    (department (string-ascii 100))
    (contact-info (string-ascii 200))
    (years-experience uint)
    (specializations (list 10 uint))
    (availability-hours (list 7 uint)))
  (let ((volunteer-id (var-get next-volunteer-id))
        (caller tx-sender))
    (asserts! (is-none (map-get? principal-to-volunteer { owner: caller })) ERR-ALREADY-REGISTERED)
    
    ;; Create volunteer record
    (map-set volunteers
      { volunteer-id: volunteer-id }
      {
        owner: caller,
        first-name: first-name,
        last-name: last-name,
        department: department,
        status: STATUS-ACTIVE,
        registration-date: stacks-block-height,
        last-active: stacks-block-height,
        contact-info: contact-info,
        years-experience: years-experience,
        specializations: specializations,
        availability-hours: availability-hours
      }
    )
    
    ;; Map principal to volunteer ID
    (map-set principal-to-volunteer
      { owner: caller }
      { volunteer-id: volunteer-id }
    )
    
    ;; Set initial availability
    (map-set volunteer-availability
      { volunteer-id: volunteer-id }
      {
        is-available: true,
        last-updated: stacks-block-height,
        unavailable-until: u0,
        reason: ""
      }
    )
    
    ;; Update department count
    (update-department-count department volunteer-id true)
    
    ;; Update counters
    (var-set next-volunteer-id (+ volunteer-id u1))
    (var-set total-volunteers (+ (var-get total-volunteers) u1))
    (var-set active-volunteers (+ (var-get active-volunteers) u1))
    
    (ok volunteer-id)
  )
)

(define-public (add-certification
    (volunteer-id uint)
    (cert-type uint)
    (issue-date uint)
    (expiry-date uint)
    (issuing-authority (string-ascii 100))
    (certification-number (string-ascii 50)))
  (let ((volunteer (unwrap! (map-get? volunteers { volunteer-id: volunteer-id }) ERR-NOT-FOUND)))
    (asserts! (or (is-eq tx-sender (get owner volunteer))
                  (is-eq tx-sender (var-get contract-owner))) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-certification cert-type) ERR-INVALID-CERTIFICATION)
    (asserts! (> expiry-date stacks-block-height) ERR-CERTIFICATION-EXPIRED)
    
    (map-set volunteer-certifications
      { volunteer-id: volunteer-id, cert-type: cert-type }
      {
        issue-date: issue-date,
        expiry-date: expiry-date,
        issuing-authority: issuing-authority,
        certification-number: certification-number,
        is-active: true
      }
    )
    
    (ok true)
  )
)

(define-public (update-volunteer-status (volunteer-id uint) (new-status uint))
  (let ((volunteer (unwrap! (map-get? volunteers { volunteer-id: volunteer-id }) ERR-NOT-FOUND)))
    (asserts! (or (is-eq tx-sender (get owner volunteer))
                  (is-eq tx-sender (var-get contract-owner))) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-status new-status) ERR-INVALID-STATUS)
    
    ;; Update active volunteers count
    (if (and (is-eq (get status volunteer) STATUS-ACTIVE) (not (is-eq new-status STATUS-ACTIVE)))
      (var-set active-volunteers (- (var-get active-volunteers) u1))
      (if (and (not (is-eq (get status volunteer) STATUS-ACTIVE)) (is-eq new-status STATUS-ACTIVE))
        (var-set active-volunteers (+ (var-get active-volunteers) u1))
        false
      )
    )
    
    (map-set volunteers
      { volunteer-id: volunteer-id }
      (merge volunteer { status: new-status, last-active: stacks-block-height })
    )
    
    (ok true)
  )
)

(define-public (update-availability
    (volunteer-id uint)
    (is-available bool)
    (unavailable-until uint)
    (reason (string-ascii 100)))
  (let ((volunteer (unwrap! (map-get? volunteers { volunteer-id: volunteer-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get owner volunteer)) ERR-NOT-AUTHORIZED)
    
    (map-set volunteer-availability
      { volunteer-id: volunteer-id }
      {
        is-available: is-available,
        last-updated: stacks-block-height,
        unavailable-until: unavailable-until,
        reason: reason
      }
    )
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-volunteer (volunteer-id uint))
  (map-get? volunteers { volunteer-id: volunteer-id })
)

(define-read-only (get-volunteer-by-principal (owner principal))
  (match (map-get? principal-to-volunteer { owner: owner })
    volunteer-record (map-get? volunteers { volunteer-id: (get volunteer-id volunteer-record) })
    none
  )
)

(define-read-only (get-volunteer-certification (volunteer-id uint) (cert-type uint))
  (map-get? volunteer-certifications { volunteer-id: volunteer-id, cert-type: cert-type })
)

(define-read-only (get-volunteer-availability (volunteer-id uint))
  (map-get? volunteer-availability { volunteer-id: volunteer-id })
)

(define-read-only (get-department-info (department (string-ascii 100)))
  (map-get? department-volunteers { department: department })
)

(define-read-only (get-total-volunteers)
  (var-get total-volunteers)
)

(define-read-only (get-active-volunteers)
  (var-get active-volunteers)
)

(define-read-only (is-certification-valid (volunteer-id uint) (cert-type uint))
  (match (map-get? volunteer-certifications { volunteer-id: volunteer-id, cert-type: cert-type })
    cert (and (get is-active cert) (> (get expiry-date cert) stacks-block-height))
    false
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

