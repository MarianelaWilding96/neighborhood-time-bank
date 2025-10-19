;; service-matching.clar
;; A smart contract for matching community members with complementary needs and skills
;; Manages service requests, facilitates introductions, tracks service quality ratings
;; and maintains a reputation system for reliable community members

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-request-not-found (err u201))
(define-constant err-unauthorized (err u202))
(define-constant err-invalid-status (err u203))
(define-constant err-request-closed (err u204))
(define-constant err-already-matched (err u205))
(define-constant err-self-request (err u206))
(define-constant err-invalid-rating (err u207))
(define-constant err-provider-not-found (err u208))
(define-constant err-invalid-location (err u209))
(define-constant err-invalid-urgency (err u210))
(define-constant err-insufficient-reputation (err u211))
(define-constant err-duplicate-application (err u212))

;; Data variables
(define-data-var next-request-id uint u1)
(define-data-var next-application-id uint u1)
(define-data-var min-reputation-threshold uint u50)
(define-data-var max-active-requests-per-user uint u10)

;; Data maps
(define-map service-requests
  uint
  {
    requester: principal,
    service-type: (string-ascii 50),
    description: (string-ascii 300),
    location: (string-ascii 100),
    urgency-level: uint, ;; 1-5, 5 being most urgent
    estimated-hours: uint,
    max-rate-per-hour: uint,
    status: (string-ascii 20), ;; "open", "matched", "in-progress", "completed", "cancelled"
    matched-provider: (optional principal),
    created-at: uint,
    updated-at: uint,
    is-active: bool
  }
)

(define-map provider-applications
  uint
  {
    request-id: uint,
    provider: principal,
    proposed-rate: uint,
    estimated-completion: uint, ;; blocks
    message: (string-ascii 200),
    application-time: uint,
    is-selected: bool,
    is-withdrawn: bool
  }
)

(define-map provider-profiles
  principal
  {
    skills: (list 10 (string-ascii 50)),
    availability-hours: uint,
    hourly-rate: uint,
    location: (string-ascii 100),
    bio: (string-ascii 300),
    total-services: uint,
    average-rating: uint,
    total-earnings: uint,
    is-verified: bool,
    is-available: bool,
    joined-at: uint
  }
)

(define-map service-matches
  uint
  {
    request-id: uint,
    provider: principal,
    requester: principal,
    agreed-rate: uint,
    match-time: uint,
    completion-time: (optional uint),
    requester-rating: (optional uint),
    provider-rating: (optional uint),
    service-quality-score: (optional uint),
    is-completed: bool,
    is-disputed: bool
  }
)

(define-map reputation-scores
  principal
  {
    overall-score: uint,
    reliability-score: uint,
    quality-score: uint,
    communication-score: uint,
    total-interactions: uint,
    positive-feedback: uint,
    negative-feedback: uint,
    last-updated: uint
  }
)

(define-map user-statistics
  principal
  {
    requests-created: uint,
    requests-completed: uint,
    services-provided: uint,
    services-received: uint,
    total-spent: uint,
    total-earned: uint,
    cancellation-rate: uint,
    response-time: uint
  }
)

;; Private functions
(define-private (get-reputation-score (user principal))
  (default-to u100 
    (get overall-score (map-get? reputation-scores user))
  )
)

(define-private (update-reputation (user principal) (service-rating uint) (quality-score uint))
  (let ((current-rep (default-to 
    {overall-score: u100, reliability-score: u100, quality-score: u100, communication-score: u100, 
     total-interactions: u0, positive-feedback: u0, negative-feedback: u0, last-updated: stacks-block-height}
    (map-get? reputation-scores user))))
    (let ((total-interactions (+ (get total-interactions current-rep) u1))
          (positive (if (>= service-rating u4) (+ (get positive-feedback current-rep) u1) (get positive-feedback current-rep)))
          (negative (if (< service-rating u3) (+ (get negative-feedback current-rep) u1) (get negative-feedback current-rep)))
          (new-quality (/ (+ (* (get quality-score current-rep) (get total-interactions current-rep)) quality-score) total-interactions)))
      (map-set reputation-scores user
        {
          overall-score: (/ (+ (* service-rating u20) new-quality) u2),
          reliability-score: (get reliability-score current-rep),
          quality-score: new-quality,
          communication-score: (get communication-score current-rep),
          total-interactions: total-interactions,
          positive-feedback: positive,
          negative-feedback: negative,
          last-updated: stacks-block-height
        }
      )
    )
  )
)

(define-private (calculate-match-score (request-id uint) (provider principal))
  (let ((request (unwrap! (map-get? service-requests request-id) (err u0)))
        (provider-profile (unwrap! (map-get? provider-profiles provider) (err u0)))
        (reputation (get-reputation-score provider)))
    (let ((rate-compatibility (if (<= (get hourly-rate provider-profile) (get max-rate-per-hour request)) u30 u0))
          (skill-match u25) ;; Simplified - would check skill overlap in real implementation
          (reputation-bonus (/ reputation u5))
          (availability-bonus (if (get is-available provider-profile) u15 u0)))
      (ok (+ rate-compatibility skill-match reputation-bonus availability-bonus))
    )
  )
)

(define-private (update-user-stats (user principal) (stat-type (string-ascii 20)) (increment uint))
  (let ((current-stats (default-to
    {requests-created: u0, requests-completed: u0, services-provided: u0, services-received: u0,
     total-spent: u0, total-earned: u0, cancellation-rate: u0, response-time: u0}
    (map-get? user-statistics user))))
    (map-set user-statistics user
      (if (is-eq stat-type "request-created")
        (merge current-stats {requests-created: (+ (get requests-created current-stats) increment)})
        (if (is-eq stat-type "request-completed")
          (merge current-stats {requests-completed: (+ (get requests-completed current-stats) increment)})
          (if (is-eq stat-type "service-provided")
            (merge current-stats {services-provided: (+ (get services-provided current-stats) increment)})
            current-stats
          )
        )
      )
    )
  )
)

;; Public functions - Service request management
(define-public (create-service-request
  (service-type (string-ascii 50))
  (description (string-ascii 300))
  (location (string-ascii 100))
  (urgency-level uint)
  (estimated-hours uint)
  (max-rate-per-hour uint)
)
  (let ((request-id (var-get next-request-id)))
    (begin
      (asserts! (<= urgency-level u5) err-invalid-urgency)
      (asserts! (>= urgency-level u1) err-invalid-urgency)
      (asserts! (> estimated-hours u0) err-invalid-status)
      (asserts! (> max-rate-per-hour u0) err-invalid-status)
      
      (map-set service-requests request-id
        {
          requester: tx-sender,
          service-type: service-type,
          description: description,
          location: location,
          urgency-level: urgency-level,
          estimated-hours: estimated-hours,
          max-rate-per-hour: max-rate-per-hour,
          status: "open",
          matched-provider: none,
          created-at: stacks-block-height,
          updated-at: stacks-block-height,
          is-active: true
        }
      )
      
      (var-set next-request-id (+ request-id u1))
      (update-user-stats tx-sender "request-created" u1)
      
      (print {action: "request-created", request-id: request-id, requester: tx-sender, service-type: service-type})
      (ok request-id)
    )
  )
)

(define-public (apply-to-request
  (request-id uint)
  (proposed-rate uint)
  (estimated-completion uint)
  (message (string-ascii 200))
)
  (let ((request (unwrap! (map-get? service-requests request-id) err-request-not-found))
        (application-id (var-get next-application-id))
        (reputation (get-reputation-score tx-sender)))
    (begin
      (asserts! (get is-active request) err-request-closed)
      (asserts! (is-eq (get status request) "open") err-request-closed)
      (asserts! (not (is-eq tx-sender (get requester request))) err-self-request)
      (asserts! (>= reputation (var-get min-reputation-threshold)) err-insufficient-reputation)
      (asserts! (<= proposed-rate (get max-rate-per-hour request)) err-invalid-status)
      
      (map-set provider-applications application-id
        {
          request-id: request-id,
          provider: tx-sender,
          proposed-rate: proposed-rate,
          estimated-completion: estimated-completion,
          message: message,
          application-time: stacks-block-height,
          is-selected: false,
          is-withdrawn: false
        }
      )
      
      (var-set next-application-id (+ application-id u1))
      
      (print {action: "application-submitted", request-id: request-id, provider: tx-sender, application-id: application-id})
      (ok application-id)
    )
  )
)

(define-public (select-provider (request-id uint) (provider principal))
  (let ((request (unwrap! (map-get? service-requests request-id) err-request-not-found)))
    (begin
      (asserts! (is-eq tx-sender (get requester request)) err-unauthorized)
      (asserts! (is-eq (get status request) "open") err-request-closed)
      
      ;; Update request status
      (map-set service-requests request-id
        (merge request 
          {
            status: "matched",
            matched-provider: (some provider),
            updated-at: stacks-block-height
          }
        )
      )
      
      ;; Create service match record
      (let ((match-id request-id)) ;; Using request-id as match-id for simplicity
        (map-set service-matches match-id
          {
            request-id: request-id,
            provider: provider,
            requester: tx-sender,
            agreed-rate: (get max-rate-per-hour request), ;; Simplified
            match-time: stacks-block-height,
            completion-time: none,
            requester-rating: none,
            provider-rating: none,
            service-quality-score: none,
            is-completed: false,
            is-disputed: false
          }
        )
      )
      
      (print {action: "provider-selected", request-id: request-id, provider: provider})
      (ok true)
    )
  )
)

(define-public (complete-service-match (request-id uint))
  (let ((request (unwrap! (map-get? service-requests request-id) err-request-not-found))
        (service-match (unwrap! (map-get? service-matches request-id) err-request-not-found)))
    (begin
      (asserts! (or (is-eq tx-sender (get requester request)) 
                    (is-eq tx-sender (get provider service-match))) err-unauthorized)
      (asserts! (is-eq (get status request) "matched") err-invalid-status)
      
      ;; Update request status
      (map-set service-requests request-id
        (merge request {status: "completed", updated-at: stacks-block-height})
      )
      
      ;; Update service match
      (map-set service-matches request-id
        (merge service-match 
          {
            completion-time: (some stacks-block-height),
            is-completed: true
          }
        )
      )
      
      ;; Update user statistics
      (update-user-stats (get requester request) "request-completed" u1)
      (update-user-stats (get provider service-match) "service-provided" u1)
      
      (print {action: "service-completed", request-id: request-id})
      (ok true)
    )
  )
)

;; Provider profile management
(define-public (create-provider-profile
  (skills (list 10 (string-ascii 50)))
  (hourly-rate uint)
  (location (string-ascii 100))
  (bio (string-ascii 300))
)
  (begin
    (asserts! (> hourly-rate u0) err-invalid-status)
    
    (map-set provider-profiles tx-sender
      {
        skills: skills,
        availability-hours: u40, ;; Default 40 hours per week
        hourly-rate: hourly-rate,
        location: location,
        bio: bio,
        total-services: u0,
        average-rating: u0,
        total-earnings: u0,
        is-verified: false,
        is-available: true,
        joined-at: stacks-block-height
      }
    )
    
    ;; Initialize reputation
    (map-set reputation-scores tx-sender
      {
        overall-score: u100,
        reliability-score: u100,
        quality-score: u100,
        communication-score: u100,
        total-interactions: u0,
        positive-feedback: u0,
        negative-feedback: u0,
        last-updated: stacks-block-height
      }
    )
    
    (print {action: "provider-profile-created", provider: tx-sender})
    (ok true)
  )
)

(define-public (update-provider-availability (is-available bool))
  (let ((profile (unwrap! (map-get? provider-profiles tx-sender) err-provider-not-found)))
    (begin
      (map-set provider-profiles tx-sender
        (merge profile {is-available: is-available})
      )
      
      (print {action: "availability-updated", provider: tx-sender, available: is-available})
      (ok true)
    )
  )
)

;; Rating and reputation system
(define-public (rate-service-provider (request-id uint) (rating uint) (quality-score uint))
  (let ((request (unwrap! (map-get? service-requests request-id) err-request-not-found))
        (service-match (unwrap! (map-get? service-matches request-id) err-request-not-found)))
    (begin
      (asserts! (is-eq tx-sender (get requester request)) err-unauthorized)
      (asserts! (get is-completed service-match) err-invalid-status)
      (asserts! (<= rating u5) err-invalid-rating)
      (asserts! (>= rating u1) err-invalid-rating)
      (asserts! (<= quality-score u100) err-invalid-rating)
      
      ;; Update service match with rating
      (map-set service-matches request-id
        (merge service-match {requester-rating: (some rating), service-quality-score: (some quality-score)})
      )
      
      ;; Update provider reputation
      (update-reputation (get provider service-match) rating quality-score)
      
      (print {action: "service-rated", request-id: request-id, rating: rating, quality-score: quality-score})
      (ok true)
    )
  )
)

;; Administrative functions
(define-public (verify-provider (provider principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (let ((profile (unwrap! (map-get? provider-profiles provider) err-provider-not-found)))
      (map-set provider-profiles provider
        (merge profile {is-verified: true})
      )
    )
    (print {action: "provider-verified", provider: provider})
    (ok true)
  )
)

(define-public (set-reputation-threshold (new-threshold uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-threshold u100) err-invalid-rating)
    
    (var-set min-reputation-threshold new-threshold)
    (print {action: "reputation-threshold-updated", threshold: new-threshold})
    (ok true)
  )
)

;; Query and search functions
(define-read-only (get-service-request (request-id uint))
  (ok (map-get? service-requests request-id))
)

(define-read-only (get-provider-profile (provider principal))
  (ok (map-get? provider-profiles provider))
)

(define-read-only (get-service-match (request-id uint))
  (ok (map-get? service-matches request-id))
)

(define-read-only (get-user-reputation-score (user principal))
  (ok (map-get? reputation-scores user))
)

(define-read-only (get-user-statistics (user principal))
  (ok (map-get? user-statistics user))
)

(define-read-only (get-provider-application (application-id uint))
  (ok (map-get? provider-applications application-id))
)

(define-read-only (calculate-provider-match-score (request-id uint) (provider principal))
  (calculate-match-score request-id provider)
)

(define-read-only (get-min-reputation-threshold)
  (ok (var-get min-reputation-threshold))
)

(define-read-only (get-active-requests-count)
  (ok (- (var-get next-request-id) u1))
)

;; title: service-matching
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

