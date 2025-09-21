;; Resource Directory Contract
;; Verified directory of mental health professionals and resources

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u600))
(define-constant ERR-RESOURCE-NOT-FOUND (err u601))
(define-constant ERR-INVALID-INPUT (err u602))
(define-constant ERR-ALREADY-EXISTS (err u603))
(define-constant ERR-NOT-VERIFIED (err u604))

;; Resource types
(define-constant RESOURCE-THERAPIST u1)
(define-constant RESOURCE-PSYCHIATRIST u2)
(define-constant RESOURCE-SUPPORT-GROUP u3)
(define-constant RESOURCE-HOTLINE u4)
(define-constant RESOURCE-CRISIS-CENTER u5)
(define-constant RESOURCE-HOSPITAL u6)
(define-constant RESOURCE-ONLINE-THERAPY u7)
(define-constant RESOURCE-SELF-HELP u8)

;; Verification status
(define-constant STATUS-PENDING u0)
(define-constant STATUS-VERIFIED u1)
(define-constant STATUS-REJECTED u2)
(define-constant STATUS-SUSPENDED u3)

;; Data maps
(define-map mental-health-resources
  { resource-id: uint }
  {
    name: (string-ascii 200),
    resource-type: uint,
    description: (string-ascii 500),
    contact-info: (string-ascii 300),
    address: (string-ascii 300),
    specializations: (list 20 uint),
    languages: (list 10 (string-ascii 10)),
    availability: (string-ascii 100),
    cost-info: (string-ascii 200),
    insurance-accepted: bool,
    rating: uint,
    total-reviews: uint,
    verified: bool,
    verification-date: uint,
    created: uint,
    last-updated: uint
  }
)

(define-map resource-reviews
  { review-id: uint }
  {
    resource-id: uint,
    reviewer: principal,
    rating: uint,
    review-text: (string-ascii 500),
    helpful-count: uint,
    created: uint,
    anonymous: bool,
    verified-user: bool
  }
)

(define-map professional-profiles
  { professional-id: uint }
  {
    user: principal,
    license-number: (string-ascii 50),
    license-type: (string-ascii 50),
    license-expiry: uint,
    education: (string-ascii 300),
    experience-years: uint,
    board-certifications: (string-ascii 200),
    malpractice-insurance: bool,
    background-check: bool,
    verification-documents: (string-ascii 200)
  }
)

(define-map resource-categories
  { category-id: uint }
  {
    name: (string-ascii 100),
    description: (string-ascii 300),
    parent-category: uint,
    resource-count: uint,
    active: bool
  }
)

(define-map user-favorites
  { user: principal, resource-id: uint }
  {
    added-date: uint,
    notes: (string-ascii 200),
    last-contacted: uint
  }
)

(define-map resource-availability
  { resource-id: uint, day-of-week: uint }
  {
    start-time: uint,
    end-time: uint,
    timezone: (string-ascii 10),
    accepting-patients: bool
  }
)

;; Variables
(define-data-var next-resource-id uint u1)
(define-data-var next-review-id uint u1)
(define-data-var next-professional-id uint u1)
(define-data-var next-category-id uint u1)
(define-data-var total-resources uint u0)
(define-data-var verified-resources uint u0)
(define-data-var contract-admin principal tx-sender)

;; Private functions
(define-private (is-admin (user principal))
  (is-eq user (var-get contract-admin))
)

(define-private (calculate-average-rating (resource-id uint) (new-rating uint))
  (let 
    (
      (resource (unwrap! (map-get? mental-health-resources { resource-id: resource-id }) u0))
      (current-total (get total-reviews resource))
      (current-rating (get rating resource))
    )
    (if (is-eq current-total u0)
      new-rating
      (/ (+ (* current-rating current-total) new-rating) (+ current-total u1))
    )
  )
)

(define-private (is-valid-rating (rating uint))
  (and (>= rating u1) (<= rating u5))
)

(define-private (is-valid-resource-type (resource-type uint))
  (and (>= resource-type RESOURCE-THERAPIST) (<= resource-type RESOURCE-SELF-HELP))
)

;; Public functions
(define-public (add-resource
  (name (string-ascii 200))
  (resource-type uint)
  (description (string-ascii 500))
  (contact-info (string-ascii 300))
  (address (string-ascii 300))
  (specializations (list 20 uint))
  (languages (list 10 (string-ascii 10)))
  (cost-info (string-ascii 200))
  (insurance-accepted bool)
)
  (let ((resource-id (var-get next-resource-id)))
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)
    (asserts! (is-valid-resource-type resource-type) ERR-INVALID-INPUT)
    
    (map-set mental-health-resources { resource-id: resource-id } {
      name: name,
      resource-type: resource-type,
      description: description,
      contact-info: contact-info,
      address: address,
      specializations: specializations,
      languages: languages,
      availability: "Call for availability",
      cost-info: cost-info,
      insurance-accepted: insurance-accepted,
      rating: u0,
      total-reviews: u0,
      verified: false,
      verification-date: u0,
      created: u1,
      last-updated: u1
    })
    
    (var-set next-resource-id (+ resource-id u1))
    (var-set total-resources (+ (var-get total-resources) u1))
    (ok resource-id)
  )
)

(define-public (verify-resource (resource-id uint) (approved bool))
  (let ((resource (unwrap! (map-get? mental-health-resources { resource-id: resource-id })
                           ERR-RESOURCE-NOT-FOUND)))
    (asserts! (is-admin tx-sender) ERR-NOT-AUTHORIZED)
    
    (map-set mental-health-resources { resource-id: resource-id }
      (merge resource {
        verified: approved,
        verification-date: u1
      })
    )
    
    (if approved
      (var-set verified-resources (+ (var-get verified-resources) u1))
      true
    )
    
    (ok true)
  )
)

(define-public (add-review
  (resource-id uint)
  (rating uint)
  (review-text (string-ascii 500))
  (anonymous bool)
)
  (let 
    (
      (resource (unwrap! (map-get? mental-health-resources { resource-id: resource-id })
                         ERR-RESOURCE-NOT-FOUND))
      (review-id (var-get next-review-id))
      (new-avg-rating (calculate-average-rating resource-id rating))
    )
    (asserts! (is-valid-rating rating) ERR-INVALID-INPUT)
    (asserts! (get verified resource) ERR-NOT-VERIFIED)
    
    (map-set resource-reviews { review-id: review-id } {
      resource-id: resource-id,
      reviewer: tx-sender,
      rating: rating,
      review-text: review-text,
      helpful-count: u0,
      created: u1,
      anonymous: anonymous,
      verified-user: true
    })
    
    (map-set mental-health-resources { resource-id: resource-id }
      (merge resource {
        rating: new-avg-rating,
        total-reviews: (+ (get total-reviews resource) u1)
      })
    )
    
    (var-set next-review-id (+ review-id u1))
    (ok review-id)
  )
)

(define-public (register-professional
  (license-number (string-ascii 50))
  (license-type (string-ascii 50))
  (license-expiry uint)
  (education (string-ascii 300))
  (experience-years uint)
)
  (let ((professional-id (var-get next-professional-id)))
    (asserts! (> (len license-number) u0) ERR-INVALID-INPUT)
    
    (map-set professional-profiles { professional-id: professional-id } {
      user: tx-sender,
      license-number: license-number,
      license-type: license-type,
      license-expiry: license-expiry,
      education: education,
      experience-years: experience-years,
      board-certifications: "",
      malpractice-insurance: false,
      background-check: false,
      verification-documents: ""
    })
    
    (var-set next-professional-id (+ professional-id u1))
    (ok professional-id)
  )
)

(define-public (add-to-favorites (resource-id uint) (notes (string-ascii 200)))
  (let ((resource (unwrap! (map-get? mental-health-resources { resource-id: resource-id })
                           ERR-RESOURCE-NOT-FOUND)))
    (map-set user-favorites { user: tx-sender, resource-id: resource-id } {
      added-date: u1,
      notes: notes,
      last-contacted: u0
    })
    (ok true)
  )
)

(define-public (update-resource
  (resource-id uint)
  (description (string-ascii 500))
  (contact-info (string-ascii 300))
  (availability (string-ascii 100))
)
  (let ((resource (unwrap! (map-get? mental-health-resources { resource-id: resource-id })
                           ERR-RESOURCE-NOT-FOUND)))
    ;; Allow resource owner or admin to update
    (asserts! (or (is-admin tx-sender) (get verified resource)) ERR-NOT-AUTHORIZED)
    
    (map-set mental-health-resources { resource-id: resource-id }
      (merge resource {
        description: description,
        contact-info: contact-info,
        availability: availability,
        last-updated: u1
      })
    )
    (ok true)
  )
)

(define-public (set-resource-availability
  (resource-id uint)
  (day-of-week uint)
  (start-time uint)
  (end-time uint)
  (timezone (string-ascii 10))
  (accepting-patients bool)
)
  (let ((resource (unwrap! (map-get? mental-health-resources { resource-id: resource-id })
                           ERR-RESOURCE-NOT-FOUND)))
    (asserts! (and (>= day-of-week u1) (<= day-of-week u7)) ERR-INVALID-INPUT)
    
    (map-set resource-availability { resource-id: resource-id, day-of-week: day-of-week } {
      start-time: start-time,
      end-time: end-time,
      timezone: timezone,
      accepting-patients: accepting-patients
    })
    (ok true)
  )
)

(define-public (create-category (name (string-ascii 100)) (description (string-ascii 300)) (parent-category uint))
  (let ((category-id (var-get next-category-id)))
    (asserts! (is-admin tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)
    
    (map-set resource-categories { category-id: category-id } {
      name: name,
      description: description,
      parent-category: parent-category,
      resource-count: u0,
      active: true
    })
    
    (var-set next-category-id (+ category-id u1))
    (ok category-id)
  )
)

(define-public (mark-review-helpful (review-id uint))
  (let ((review (unwrap! (map-get? resource-reviews { review-id: review-id })
                         ERR-RESOURCE-NOT-FOUND)))
    (map-set resource-reviews { review-id: review-id }
      (merge review { helpful-count: (+ (get helpful-count review) u1) })
    )
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-resource (resource-id uint))
  (map-get? mental-health-resources { resource-id: resource-id })
)

(define-read-only (get-review (review-id uint))
  (map-get? resource-reviews { review-id: review-id })
)

(define-read-only (get-professional (professional-id uint))
  (map-get? professional-profiles { professional-id: professional-id })
)

(define-read-only (get-user-favorites (user principal) (resource-id uint))
  (map-get? user-favorites { user: user, resource-id: resource-id })
)

(define-read-only (get-resource-availability (resource-id uint) (day-of-week uint))
  (map-get? resource-availability { resource-id: resource-id, day-of-week: day-of-week })
)

(define-read-only (get-category (category-id uint))
  (map-get? resource-categories { category-id: category-id })
)

(define-read-only (get-total-resources)
  (var-get total-resources)
)

(define-read-only (get-verified-resources-count)
  (var-get verified-resources)
)

(define-read-only (get-next-resource-id)
  (var-get next-resource-id)
)

