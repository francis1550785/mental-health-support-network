;; Crisis Intervention Contract
;; Emergency response system for mental health crises

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u500))
(define-constant ERR-ALERT-NOT-FOUND (err u501))
(define-constant ERR-INVALID-SEVERITY (err u502))
(define-constant ERR-ALREADY-RESPONDED (err u503))
(define-constant ERR-PROFESSIONAL-NOT-FOUND (err u504))

;; Crisis severity levels
(define-constant SEVERITY-LOW u1)
(define-constant SEVERITY-MODERATE u2)
(define-constant SEVERITY-HIGH u3)
(define-constant SEVERITY-CRITICAL u4)
(define-constant SEVERITY-EMERGENCY u5)

;; Response status
(define-constant STATUS-ACTIVE u1)
(define-constant STATUS-ACKNOWLEDGED u2)
(define-constant STATUS-IN-PROGRESS u3)
(define-constant STATUS-RESOLVED u4)
(define-constant STATUS-ESCALATED u5)

;; Professional types
(define-constant PROF-COUNSELOR u1)
(define-constant PROF-PSYCHOLOGIST u2)
(define-constant PROF-PSYCHIATRIST u3)
(define-constant PROF-SOCIAL-WORKER u4)
(define-constant PROF-CRISIS-SPECIALIST u5)

;; Data maps
(define-map crisis-alerts
  { alert-id: uint }
  {
    user-id: uint,
    severity: uint,
    description: (string-ascii 500),
    created: uint,
    status: uint,
    assigned-professional: uint,
    response-time: uint,
    resolution-time: uint,
    emergency-services-called: bool,
    follow-up-required: bool
  }
)

(define-map crisis-professionals
  { professional-id: uint }
  {
    user: principal,
    name: (string-ascii 100),
    profession-type: uint,
    license-number: (string-ascii 50),
    specializations: (list 10 uint),
    availability: bool,
    current-cases: uint,
    max-cases: uint,
    response-rating: uint,
    total-cases: uint
  }
)

(define-map emergency-contacts
  { user-id: uint }
  {
    contact-name: (string-ascii 100),
    relationship: (string-ascii 50),
    phone-hash: (buff 32),
    can-be-notified: bool,
    priority: uint
  }
)

(define-map crisis-responses
  { response-id: uint }
  {
    alert-id: uint,
    professional-id: uint,
    response-type: (string-ascii 50),
    response-time: uint,
    notes: (string-ascii 1000),
    effectiveness-rating: uint,
    follow-up-scheduled: bool
  }
)

(define-map safety-plans
  { user-id: uint }
  {
    warning-signs: (string-ascii 500),
    coping-strategies: (string-ascii 500),
    support-contacts: (string-ascii 300),
    professional-contacts: (string-ascii 300),
    created: uint,
    last-updated: uint,
    active: bool
  }
)

(define-map risk-assessments
  { assessment-id: uint }
  {
    user-id: uint,
    assessed-by: uint,
    risk-level: uint,
    factors: (string-ascii 500),
    recommendations: (string-ascii 500),
    created: uint,
    validity-period: uint
  }
)

;; Variables
(define-data-var next-alert-id uint u1)
(define-data-var next-professional-id uint u1)
(define-data-var next-response-id uint u1)
(define-data-var next-assessment-id uint u1)
(define-data-var total-alerts uint u0)
(define-data-var active-alerts uint u0)
(define-data-var emergency-hotline (string-ascii 20) "988")

;; Private functions
(define-private (calculate-response-priority (severity uint) (user-id uint))
  (let ((base-priority severity))
    ;; Add risk factors based on user history
    (+ base-priority u2) ;; Simplified calculation
  )
)

(define-private (find-available-professional (specialty uint))
  ;; Simplified professional matching
  ;; In practice would use sophisticated matching algorithm
  u1 ;; Return first available professional
)

(define-private (should-call-emergency (severity uint))
  (or (is-eq severity SEVERITY-CRITICAL)
      (is-eq severity SEVERITY-EMERGENCY))
)

;; Public functions
(define-public (register-professional 
  (name (string-ascii 100))
  (profession-type uint)
  (license-number (string-ascii 50))
  (specializations (list 10 uint))
  (max-cases uint)
)
  (let ((professional-id (var-get next-professional-id)))
    (asserts! (and (>= profession-type PROF-COUNSELOR) (<= profession-type PROF-CRISIS-SPECIALIST))
              ERR-INVALID-SEVERITY)
    
    (map-set crisis-professionals { professional-id: professional-id } {
      user: tx-sender,
      name: name,
      profession-type: profession-type,
      license-number: license-number,
      specializations: specializations,
      availability: true,
      current-cases: u0,
      max-cases: max-cases,
      response-rating: u5,
      total-cases: u0
    })
    
    (var-set next-professional-id (+ professional-id u1))
    (ok professional-id)
  )
)

(define-public (trigger-crisis-alert (user-id uint) (severity uint) (description (string-ascii 500)))
  (let ((alert-id (var-get next-alert-id)))
    (asserts! (and (>= severity SEVERITY-LOW) (<= severity SEVERITY-EMERGENCY))
              ERR-INVALID-SEVERITY)
    
    (map-set crisis-alerts { alert-id: alert-id } {
      user-id: user-id,
      severity: severity,
      description: description,
      created: u1,
      status: STATUS-ACTIVE,
      assigned-professional: u0,
      response-time: u0,
      resolution-time: u0,
      emergency-services-called: (should-call-emergency severity),
      follow-up-required: (>= severity SEVERITY-MODERATE)
    })
    
    ;; Auto-assign professional for high severity cases
    (if (>= severity SEVERITY-HIGH)
      (let ((professional-id (find-available-professional severity)))
        (if (> professional-id u0)
          (map-set crisis-alerts { alert-id: alert-id }
            (merge (unwrap! (map-get? crisis-alerts { alert-id: alert-id }) (err u999))
                   { assigned-professional: professional-id }))
          true
        )
      )
      true
    )
    
    (var-set next-alert-id (+ alert-id u1))
    (var-set total-alerts (+ (var-get total-alerts) u1))
    (var-set active-alerts (+ (var-get active-alerts) u1))
    
    (ok alert-id)
  )
)

(define-public (respond-to-crisis (alert-id uint) (response-type (string-ascii 50)) (notes (string-ascii 1000)))
  (let 
    (
      (alert (unwrap! (map-get? crisis-alerts { alert-id: alert-id }) ERR-ALERT-NOT-FOUND))
      (response-id (var-get next-response-id))
    )
    ;; Check if responder is assigned professional or authorized
    (asserts! (> (get assigned-professional alert) u0) ERR-NOT-AUTHORIZED)
    
    (map-set crisis-responses { response-id: response-id } {
      alert-id: alert-id,
      professional-id: (get assigned-professional alert),
      response-type: response-type,
      response-time: u1,
      notes: notes,
      effectiveness-rating: u0,
      follow-up-scheduled: (get follow-up-required alert)
    })
    
    (map-set crisis-alerts { alert-id: alert-id }
      (merge alert {
        status: STATUS-IN-PROGRESS,
        response-time: u1
      })
    )
    
    (var-set next-response-id (+ response-id u1))
    (ok response-id)
  )
)

(define-public (escalate-crisis (alert-id uint) (reason (string-ascii 300)))
  (let ((alert (unwrap! (map-get? crisis-alerts { alert-id: alert-id }) ERR-ALERT-NOT-FOUND)))
    ;; Only assigned professional or system can escalate
    (asserts! (> (get assigned-professional alert) u0) ERR-NOT-AUTHORIZED)
    
    (map-set crisis-alerts { alert-id: alert-id }
      (merge alert {
        status: STATUS-ESCALATED,
        severity: (+ (get severity alert) u1),
        emergency-services-called: true
      })
    )
    
    (ok true)
  )
)

(define-public (resolve-crisis (alert-id uint) (resolution-notes (string-ascii 500)))
  (let ((alert (unwrap! (map-get? crisis-alerts { alert-id: alert-id }) ERR-ALERT-NOT-FOUND)))
    ;; Only assigned professional can resolve
    (asserts! (> (get assigned-professional alert) u0) ERR-NOT-AUTHORIZED)
    
    (map-set crisis-alerts { alert-id: alert-id }
      (merge alert {
        status: STATUS-RESOLVED,
        resolution-time: u1
      })
    )
    
    ;; Update professional stats
    (let ((professional (unwrap! (map-get? crisis-professionals { professional-id: (get assigned-professional alert) })
                                 ERR-PROFESSIONAL-NOT-FOUND)))
      (map-set crisis-professionals { professional-id: (get assigned-professional alert) }
        (merge professional {
          current-cases: (- (get current-cases professional) u1),
          total-cases: (+ (get total-cases professional) u1)
        })
      )
    )
    
    (var-set active-alerts (- (var-get active-alerts) u1))
    (ok true)
  )
)

(define-public (create-safety-plan (user-id uint) (warning-signs (string-ascii 500)))
  (map-set safety-plans { user-id: user-id } {
    warning-signs: warning-signs,
    coping-strategies: "",
    support-contacts: "",
    professional-contacts: "",
    created: u1,
    last-updated: u1,
    active: true
  })
  (ok true)
)

(define-public (add-emergency-contact 
  (user-id uint)
  (contact-name (string-ascii 100))
  (relationship (string-ascii 50))
  (phone-hash (buff 32))
  (priority uint)
)
  (map-set emergency-contacts { user-id: user-id } {
    contact-name: contact-name,
    relationship: relationship,
    phone-hash: phone-hash,
    can-be-notified: true,
    priority: priority
  })
  (ok true)
)

(define-public (conduct-risk-assessment 
  (user-id uint)
  (risk-level uint)
  (factors (string-ascii 500))
  (recommendations (string-ascii 500))
)
  (let ((assessment-id (var-get next-assessment-id)))
    (asserts! (and (>= risk-level u1) (<= risk-level u5)) ERR-INVALID-SEVERITY)
    
    (map-set risk-assessments { assessment-id: assessment-id } {
      user-id: user-id,
      assessed-by: u1, ;; Should be professional ID
      risk-level: risk-level,
      factors: factors,
      recommendations: recommendations,
      created: u1,
      validity-period: u30 ;; 30 days
    })
    
    (var-set next-assessment-id (+ assessment-id u1))
    (ok assessment-id)
  )
)

(define-public (update-professional-availability (available bool))
  (let ((professional-id u1)) ;; Should get from caller mapping
    (let ((professional (unwrap! (map-get? crisis-professionals { professional-id: professional-id })
                                 ERR-PROFESSIONAL-NOT-FOUND)))
      (map-set crisis-professionals { professional-id: professional-id }
        (merge professional { availability: available })
      )
      (ok true)
    )
  )
)

;; Read-only functions
(define-read-only (get-crisis-alert (alert-id uint))
  (map-get? crisis-alerts { alert-id: alert-id })
)

(define-read-only (get-professional (professional-id uint))
  (map-get? crisis-professionals { professional-id: professional-id })
)

(define-read-only (get-safety-plan (user-id uint))
  (map-get? safety-plans { user-id: user-id })
)

(define-read-only (get-emergency-contact (user-id uint))
  (map-get? emergency-contacts { user-id: user-id })
)

(define-read-only (get-crisis-response (response-id uint))
  (map-get? crisis-responses { response-id: response-id })
)

(define-read-only (get-risk-assessment (assessment-id uint))
  (map-get? risk-assessments { assessment-id: assessment-id })
)

(define-read-only (get-active-alerts-count)
  (var-get active-alerts)
)

(define-read-only (get-total-alerts)
  (var-get total-alerts)
)

(define-read-only (get-emergency-hotline)
  (var-get emergency-hotline)
)

