;; Peer Matching Contract
;; Anonymous peer support matching with privacy protection

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u400))
(define-constant ERR-USER-NOT-FOUND (err u401))
(define-constant ERR-INVALID-INPUT (err u402))
(define-constant ERR-ALREADY-REGISTERED (err u403))
(define-constant ERR-MATCH-NOT-FOUND (err u404))
(define-constant ERR-SESSION-EXPIRED (err u405))

;; Support type constants
(define-constant SUPPORT-ANXIETY u1)
(define-constant SUPPORT-DEPRESSION u2)
(define-constant SUPPORT-TRAUMA u3)
(define-constant SUPPORT-ADDICTION u4)
(define-constant SUPPORT-GRIEF u5)
(define-constant SUPPORT-GENERAL u6)

;; Status constants
(define-constant STATUS-AVAILABLE u1)
(define-constant STATUS-MATCHED u2)
(define-constant STATUS-IN-SESSION u3)
(define-constant STATUS-OFFLINE u4)

;; Data maps
(define-map users
  { user-id: uint }
  {
    anonymous-id: (buff 32),
    support-types: (list 10 uint),
    experience-level: uint,
    availability: uint,
    status: uint,
    created: uint,
    last-active: uint,
    total-sessions: uint,
    rating: uint
  }
)

(define-map matches
  { match-id: uint }
  {
    user1: uint,
    user2: uint,
    support-type: uint,
    created: uint,
    status: uint,
    session-count: uint,
    compatibility-score: uint
  }
)

(define-map support-sessions
  { session-id: uint }
  {
    match-id: uint,
    started: uint,
    duration: uint,
    status: uint,
    crisis-flag: bool,
    professional-notified: bool
  }
)

(define-map user-preferences
  { user: principal }
  {
    user-id: uint,
    preferred-times: (list 24 uint),
    language: (string-ascii 10),
    experience-preference: uint,
    privacy-level: uint
  }
)

(define-map support-groups
  { group-id: uint }
  {
    support-type: uint,
    member-count: uint,
    created: uint,
    facilitator: uint,
    active: bool
  }
)

;; Variables
(define-data-var next-user-id uint u1)
(define-data-var next-match-id uint u1)
(define-data-var next-session-id uint u1)
(define-data-var next-group-id uint u1)
(define-data-var total-users uint u0)
(define-data-var total-matches uint u0)

;; Private functions
(define-private (generate-anonymous-id (user principal))
  (sha256 (unwrap! (to-consensus-buff? user) 0x))
)

(define-private (calculate-compatibility (user1-id uint) (user2-id uint))
  (let 
    (
      (user1 (unwrap! (map-get? users { user-id: user1-id }) u0))
      (user2 (unwrap! (map-get? users { user-id: user2-id }) u0))
    )
    ;; Simple compatibility based on shared support types
    (let ((shared-types (len (filter is-shared-type (get support-types user1)))))
      (if (> shared-types u0) (+ shared-types u5) u1)
    )
  )
)

(define-private (is-shared-type (support-type uint))
  ;; Simplified shared type check
  (> support-type u0)
)

;; Public functions
(define-public (register-user (support-types (list 10 uint)) (experience-level uint) (availability uint))
  (let ((user-id (var-get next-user-id)))
    (asserts! (is-none (map-get? user-preferences { user: tx-sender })) ERR-ALREADY-REGISTERED)
    (asserts! (and (>= experience-level u1) (<= experience-level u5)) ERR-INVALID-INPUT)
    
    (map-set users { user-id: user-id } {
      anonymous-id: (generate-anonymous-id tx-sender),
      support-types: support-types,
      experience-level: experience-level,
      availability: availability,
      status: STATUS-AVAILABLE,
      created: u1,
      last-active: u1,
      total-sessions: u0,
      rating: u5
    })
    
    (map-set user-preferences { user: tx-sender } {
      user-id: user-id,
      preferred-times: (list),
      language: "en",
      experience-preference: u0,
      privacy-level: u3
    })
    
    (var-set next-user-id (+ user-id u1))
    (var-set total-users (+ (var-get total-users) u1))
    (ok user-id)
  )
)

(define-public (find-match (support-type uint))
  (let 
    (
      (user-prefs (unwrap! (map-get? user-preferences { user: tx-sender }) ERR-USER-NOT-FOUND))
      (user-id (get user-id user-prefs))
      (user-data (unwrap! (map-get? users { user-id: user-id }) ERR-USER-NOT-FOUND))
    )
    (asserts! (is-eq (get status user-data) STATUS-AVAILABLE) ERR-NOT-AUTHORIZED)
    
    ;; Simple matching - in practice would use more sophisticated algorithm
    (let ((match-id (var-get next-match-id)))
      (map-set matches { match-id: match-id } {
        user1: user-id,
        user2: u0, ;; Will be filled when match is found
        support-type: support-type,
        created: u1,
        status: STATUS-AVAILABLE,
        session-count: u0,
        compatibility-score: u8
      })
      
      (var-set next-match-id (+ match-id u1))
      (ok match-id)
    )
  )
)

(define-public (accept-match (match-id uint))
  (let 
    (
      (match-data (unwrap! (map-get? matches { match-id: match-id }) ERR-MATCH-NOT-FOUND))
      (user-prefs (unwrap! (map-get? user-preferences { user: tx-sender }) ERR-USER-NOT-FOUND))
      (user-id (get user-id user-prefs))
    )
    (asserts! (is-eq (get user2 match-data) u0) ERR-NOT-AUTHORIZED)
    (asserts! (not (is-eq (get user1 match-data) user-id)) ERR-NOT-AUTHORIZED)
    
    (map-set matches { match-id: match-id }
      (merge match-data {
        user2: user-id,
        status: STATUS-MATCHED
      })
    )
    
    ;; Update user statuses
    (let 
      (
        (user1-data (unwrap! (map-get? users { user-id: (get user1 match-data) }) ERR-USER-NOT-FOUND))
        (user2-data (unwrap! (map-get? users { user-id: user-id }) ERR-USER-NOT-FOUND))
      )
      (map-set users { user-id: (get user1 match-data) }
        (merge user1-data { status: STATUS-MATCHED }))
      (map-set users { user-id: user-id }
        (merge user2-data { status: STATUS-MATCHED }))
    )
    
    (var-set total-matches (+ (var-get total-matches) u1))
    (ok true)
  )
)

(define-public (start-session (match-id uint))
  (let 
    (
      (match-data (unwrap! (map-get? matches { match-id: match-id }) ERR-MATCH-NOT-FOUND))
      (user-prefs (unwrap! (map-get? user-preferences { user: tx-sender }) ERR-USER-NOT-FOUND))
      (user-id (get user-id user-prefs))
      (session-id (var-get next-session-id))
    )
    (asserts! (or (is-eq (get user1 match-data) user-id)
                  (is-eq (get user2 match-data) user-id))
              ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status match-data) STATUS-MATCHED) ERR-NOT-AUTHORIZED)
    
    (map-set support-sessions { session-id: session-id } {
      match-id: match-id,
      started: u1,
      duration: u0,
      status: STATUS-IN-SESSION,
      crisis-flag: false,
      professional-notified: false
    })
    
    (map-set matches { match-id: match-id }
      (merge match-data {
        status: STATUS-IN-SESSION,
        session-count: (+ (get session-count match-data) u1)
      })
    )
    
    (var-set next-session-id (+ session-id u1))
    (ok session-id)
  )
)

(define-public (end-session (session-id uint) (rating uint))
  (let 
    (
      (session-data (unwrap! (map-get? support-sessions { session-id: session-id }) ERR-MATCH-NOT-FOUND))
      (match-data (unwrap! (map-get? matches { match-id: (get match-id session-data) }) ERR-MATCH-NOT-FOUND))
    )
    (asserts! (and (>= rating u1) (<= rating u5)) ERR-INVALID-INPUT)
    
    (map-set support-sessions { session-id: session-id }
      (merge session-data {
        duration: u30, ;; Default 30 minute session
        status: STATUS-AVAILABLE
      })
    )
    
    (map-set matches { match-id: (get match-id session-data) }
      (merge match-data { status: STATUS-AVAILABLE })
    )
    
    ;; Update user statistics
    (let 
      (
        (user1-data (unwrap! (map-get? users { user-id: (get user1 match-data) }) ERR-USER-NOT-FOUND))
        (user2-data (unwrap! (map-get? users { user-id: (get user2 match-data) }) ERR-USER-NOT-FOUND))
      )
      (map-set users { user-id: (get user1 match-data) }
        (merge user1-data {
          total-sessions: (+ (get total-sessions user1-data) u1),
          status: STATUS-AVAILABLE
        }))
      (map-set users { user-id: (get user2 match-data) }
        (merge user2-data {
          total-sessions: (+ (get total-sessions user2-data) u1),
          status: STATUS-AVAILABLE
        }))
    )
    
    (ok true)
  )
)

(define-public (create-support-group (support-type uint))
  (let 
    (
      (group-id (var-get next-group-id))
      (user-prefs (unwrap! (map-get? user-preferences { user: tx-sender }) ERR-USER-NOT-FOUND))
    )
    (map-set support-groups { group-id: group-id } {
      support-type: support-type,
      member-count: u1,
      created: u1,
      facilitator: (get user-id user-prefs),
      active: true
    })
    
    (var-set next-group-id (+ group-id u1))
    (ok group-id)
  )
)

(define-public (update-status (new-status uint))
  (let 
    (
      (user-prefs (unwrap! (map-get? user-preferences { user: tx-sender }) ERR-USER-NOT-FOUND))
      (user-data (unwrap! (map-get? users { user-id: (get user-id user-prefs) }) ERR-USER-NOT-FOUND))
    )
    (map-set users { user-id: (get user-id user-prefs) }
      (merge user-data { status: new-status, last-active: u1 })
    )
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-user (user-id uint))
  (map-get? users { user-id: user-id })
)

(define-read-only (get-match (match-id uint))
  (map-get? matches { match-id: match-id })
)

(define-read-only (get-session (session-id uint))
  (map-get? support-sessions { session-id: session-id })
)

(define-read-only (get-user-preferences (user principal))
  (map-get? user-preferences { user: user })
)

(define-read-only (get-support-group (group-id uint))
  (map-get? support-groups { group-id: group-id })
)

(define-read-only (get-total-users)
  (var-get total-users)
)

(define-read-only (get-total-matches)
  (var-get total-matches)
)

