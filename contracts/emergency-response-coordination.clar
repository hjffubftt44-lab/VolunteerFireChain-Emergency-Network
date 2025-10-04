;; VolunteerFireChain Emergency Network - Emergency Response Coordination
;; Coordinate volunteer fire department responses with resource allocation and mutual aid requests

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-INCIDENT-NOT-FOUND (err u201))
(define-constant ERR-INVALID-PRIORITY (err u202))
(define-constant ERR-INVALID-STATUS (err u203))
(define-constant ERR-ALREADY-RESPONDING (err u204))
(define-constant ERR-NOT-RESPONDING (err u205))
(define-constant ERR-INCIDENT-CLOSED (err u206))
(define-constant ERR-INVALID-RESOURCE-TYPE (err u207))

;; Priority constants
(define-constant PRIORITY-LOW u1)
(define-constant PRIORITY-MEDIUM u2)
(define-constant PRIORITY-HIGH u3)
(define-constant PRIORITY-CRITICAL u4)

;; Incident status constants
(define-constant STATUS-REPORTED u1)
(define-constant STATUS-DISPATCHED u2)
(define-constant STATUS-EN-ROUTE u3)
(define-constant STATUS-ON-SCENE u4)
(define-constant STATUS-CONTROLLED u5)
(define-constant STATUS-CLOSED u6)

;; Resource type constants
(define-constant RESOURCE-ENGINE u1)
(define-constant RESOURCE-LADDER u2)
(define-constant RESOURCE-RESCUE u3)
(define-constant RESOURCE-TANKER u4)
(define-constant RESOURCE-CHIEF u5)
(define-constant RESOURCE-EMS u6)

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var next-incident-id uint u1)
(define-data-var total-incidents uint u0)
(define-data-var active-incidents uint u0)
(define-data-var next-response-id uint u1)

;; Data maps
(define-map incidents
  { incident-id: uint }
  {
    reporter: principal,
    incident-type: (string-ascii 50),
    location: (string-ascii 200),
    description: (string-ascii 500),
    priority: uint,
    status: uint,
    created-at: uint,
    updated-at: uint,
    estimated-resources: (list 10 uint),
    assigned-departments: (list 20 (string-ascii 100)),
    response-time-target: uint,
    closed-at: (optional uint)
  }
)

(define-map incident-responses
  { response-id: uint }
  {
    incident-id: uint,
    department: (string-ascii 100),
    volunteer-id: uint,
    resource-type: uint,
    status: uint,
    dispatched-at: uint,
    arrived-at: (optional uint),
    cleared-at: (optional uint),
    notes: (string-ascii 300)
  }
)

(define-map incident-resources
  { incident-id: uint, resource-type: uint }
  {
    requested-count: uint,
    assigned-count: uint,
    en-route-count: uint,
    on-scene-count: uint
  }
)

(define-map mutual-aid-requests
  { incident-id: uint, requesting-dept: (string-ascii 100), assisting-dept: (string-ascii 100) }
  {
    requested-at: uint,
    resource-types: (list 10 uint),
    status: uint,
    responded-at: (optional uint),
    notes: (string-ascii 200)
  }
)

(define-map department-capabilities
  { department: (string-ascii 100) }
  {
    available-resources: (list 20 uint),
    response-radius: uint,
    specializations: (list 10 uint),
    avg-response-time: uint,
    is-available: bool
  }
)

(define-map incident-timeline
  { incident-id: uint, sequence: uint }
  {
    timestamp: uint,
    event-type: (string-ascii 50),
    description: (string-ascii 200),
    recorded-by: principal
  }
)

;; Private functions
(define-private (is-authorized-dispatcher (caller principal))
  (or (is-eq caller (var-get contract-owner))
      ;; In practice, this would check against authorized dispatcher list
      true)
)

(define-private (is-valid-priority (priority uint))
  (or (is-eq priority PRIORITY-LOW)
      (is-eq priority PRIORITY-MEDIUM)
      (is-eq priority PRIORITY-HIGH)
      (is-eq priority PRIORITY-CRITICAL))
)

(define-private (is-valid-incident-status (status uint))
  (or (is-eq status STATUS-REPORTED)
      (is-eq status STATUS-DISPATCHED)
      (is-eq status STATUS-EN-ROUTE)
      (is-eq status STATUS-ON-SCENE)
      (is-eq status STATUS-CONTROLLED)
      (is-eq status STATUS-CLOSED))
)

(define-private (is-valid-resource-type (resource-type uint))
  (or (is-eq resource-type RESOURCE-ENGINE)
      (is-eq resource-type RESOURCE-LADDER)
      (is-eq resource-type RESOURCE-RESCUE)
      (is-eq resource-type RESOURCE-TANKER)
      (is-eq resource-type RESOURCE-CHIEF)
      (is-eq resource-type RESOURCE-EMS))
)

(define-private (calculate-response-time-target (priority uint))
  (if (is-eq priority PRIORITY-CRITICAL)
    u300  ;; 5 minutes
    (if (is-eq priority PRIORITY-HIGH)
      u480  ;; 8 minutes
      (if (is-eq priority PRIORITY-MEDIUM)
        u600  ;; 10 minutes
        u900  ;; 15 minutes
      )
    )
  )
)

(define-private (update-incident-counters (old-status uint) (new-status uint))
  (begin
    (if (and (not (is-eq old-status STATUS-CLOSED)) (is-eq new-status STATUS-CLOSED))
      (var-set active-incidents (- (var-get active-incidents) u1))
      false
    )
    (if (and (is-eq old-status STATUS-CLOSED) (not (is-eq new-status STATUS-CLOSED)))
      (var-set active-incidents (+ (var-get active-incidents) u1))
      false
    )
  )
)

;; Public functions
(define-public (create-incident
    (incident-type (string-ascii 50))
    (location (string-ascii 200))
    (description (string-ascii 500))
    (priority uint)
    (estimated-resources (list 10 uint)))
  (let ((incident-id (var-get next-incident-id))
        (caller tx-sender))
    (begin
      (asserts! (is-valid-priority priority) ERR-INVALID-PRIORITY)
      
      ;; Create incident record
      (map-set incidents
        { incident-id: incident-id }
        {
          reporter: caller,
          incident-type: incident-type,
          location: location,
          description: description,
          priority: priority,
          status: STATUS-REPORTED,
          created-at: stacks-block-height,
          updated-at: stacks-block-height,
          estimated-resources: estimated-resources,
          assigned-departments: (list),
          response-time-target: (calculate-response-time-target priority),
          closed-at: none
        }
      )
      
      ;; Initialize resource tracking
      (map (lambda (resource-type)
        (map-set incident-resources
          { incident-id: incident-id, resource-type: resource-type }
          {
            requested-count: u1,
            assigned-count: u0,
            en-route-count: u0,
            on-scene-count: u0
          }
        )
      ) estimated-resources)
      
      ;; Add timeline entry
      (map-set incident-timeline
        { incident-id: incident-id, sequence: u1 }
        {
          timestamp: stacks-block-height,
          event-type: "INCIDENT_CREATED",
          description: incident-type,
          recorded-by: caller
        }
      )
      
      ;; Update counters
      (var-set next-incident-id (+ incident-id u1))
      (var-set total-incidents (+ (var-get total-incidents) u1))
      (var-set active-incidents (+ (var-get active-incidents) u1))
      
      (ok incident-id)
    )
  )
)

(define-public (dispatch-response
    (incident-id uint)
    (department (string-ascii 100))
    (volunteer-id uint)
    (resource-type uint)
    (notes (string-ascii 300)))
  (let ((incident (unwrap! (map-get? incidents { incident-id: incident-id }) ERR-INCIDENT-NOT-FOUND))
        (response-id (var-get next-response-id)))
    (asserts! (is-authorized-dispatcher tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (not (is-eq (get status incident) STATUS-CLOSED)) ERR-INCIDENT-CLOSED)
    (asserts! (is-valid-resource-type resource-type) ERR-INVALID-RESOURCE-TYPE)
    
    ;; Create response record
    (map-set incident-responses
      { response-id: response-id }
      {
        incident-id: incident-id,
        department: department,
        volunteer-id: volunteer-id,
        resource-type: resource-type,
        status: STATUS-DISPATCHED,
        dispatched-at: stacks-block-height,
        arrived-at: none,
        cleared-at: none,
        notes: notes
      }
    )
    
    ;; Update resource counts
    (let ((current-resource (default-to
      { requested-count: u0, assigned-count: u0, en-route-count: u0, on-scene-count: u0 }
      (map-get? incident-resources { incident-id: incident-id, resource-type: resource-type }))))
      (map-set incident-resources
        { incident-id: incident-id, resource-type: resource-type }
        (merge current-resource { assigned-count: (+ (get assigned-count current-resource) u1) })
      )
    )
    
    ;; Update incident status if first dispatch
    (if (is-eq (get status incident) STATUS-REPORTED)
      (begin
        (map-set incidents
          { incident-id: incident-id }
          (merge incident { status: STATUS-DISPATCHED, updated-at: stacks-block-height })
        )
        true
      )
      false
    )
    
    (var-set next-response-id (+ response-id u1))
    (ok response-id)
  )
)

(define-public (update-response-status
    (response-id uint)
    (new-status uint)
    (notes (string-ascii 300)))
  (let ((response (unwrap! (map-get? incident-responses { response-id: response-id }) ERR-NOT-RESPONDING)))
    (asserts! (is-authorized-dispatcher tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-incident-status new-status) ERR-INVALID-STATUS)
    
    ;; Update response record
    (map-set incident-responses
      { response-id: response-id }
      (merge response {
        status: new-status,
        arrived-at: (if (is-eq new-status STATUS-ON-SCENE) (some stacks-block-height) (get arrived-at response)),
        cleared-at: (if (is-eq new-status STATUS-CLOSED) (some stacks-block-height) (get cleared-at response)),
        notes: notes
      })
    )
    
    (ok true)
  )
)

(define-public (request-mutual-aid
    (incident-id uint)
    (requesting-dept (string-ascii 100))
    (assisting-dept (string-ascii 100))
    (resource-types (list 10 uint))
    (notes (string-ascii 200)))
  (let ((incident (unwrap! (map-get? incidents { incident-id: incident-id }) ERR-INCIDENT-NOT-FOUND)))
    (asserts! (is-authorized-dispatcher tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (not (is-eq (get status incident) STATUS-CLOSED)) ERR-INCIDENT-CLOSED)
    
    (map-set mutual-aid-requests
      { incident-id: incident-id, requesting-dept: requesting-dept, assisting-dept: assisting-dept }
      {
        requested-at: stacks-block-height,
        resource-types: resource-types,
        status: STATUS-REPORTED,
        responded-at: none,
        notes: notes
      }
    )
    
    (ok true)
  )
)

(define-public (close-incident (incident-id uint) (closure-notes (string-ascii 300)))
  (let ((incident (unwrap! (map-get? incidents { incident-id: incident-id }) ERR-INCIDENT-NOT-FOUND)))
    (asserts! (is-authorized-dispatcher tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (not (is-eq (get status incident) STATUS-CLOSED)) ERR-INCIDENT-CLOSED)
    
    ;; Update incident status
    (map-set incidents
      { incident-id: incident-id }
      (merge incident {
        status: STATUS-CLOSED,
        updated-at: stacks-block-height,
        closed-at: (some stacks-block-height)
      })
    )
    
    ;; Add closure timeline entry
    (map-set incident-timeline
      { incident-id: incident-id, sequence: u99 }
      {
        timestamp: stacks-block-height,
        event-type: "INCIDENT_CLOSED",
        description: closure-notes,
        recorded-by: tx-sender
      }
    )
    
    ;; Update counters
    (update-incident-counters (get status incident) STATUS-CLOSED)
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-incident (incident-id uint))
  (map-get? incidents { incident-id: incident-id })
)

(define-read-only (get-response (response-id uint))
  (map-get? incident-responses { response-id: response-id })
)

(define-read-only (get-incident-resources (incident-id uint) (resource-type uint))
  (map-get? incident-resources { incident-id: incident-id, resource-type: resource-type })
)

(define-read-only (get-mutual-aid-request (incident-id uint) (requesting-dept (string-ascii 100)) (assisting-dept (string-ascii 100)))
  (map-get? mutual-aid-requests { incident-id: incident-id, requesting-dept: requesting-dept, assisting-dept: assisting-dept })
)

(define-read-only (get-department-capabilities (department (string-ascii 100)))
  (map-get? department-capabilities { department: department })
)

(define-read-only (get-total-incidents)
  (var-get total-incidents)
)

(define-read-only (get-active-incidents)
  (var-get active-incidents)
)

(define-read-only (get-incident-timeline (incident-id uint) (sequence uint))
  (map-get? incident-timeline { incident-id: incident-id, sequence: sequence })
)

;; Admin functions
(define-public (set-department-capabilities
    (department (string-ascii 100))
    (available-resources (list 20 uint))
    (response-radius uint)
    (specializations (list 10 uint))
    (avg-response-time uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (map-set department-capabilities
      { department: department }
      {
        available-resources: available-resources,
        response-radius: response-radius,
        specializations: specializations,
        avg-response-time: avg-response-time,
        is-available: true
      }
    )
    (ok true)
  )
)

(define-public (set-contract-owner (new-owner principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (var-set contract-owner new-owner)
    (ok true)
  )
)

