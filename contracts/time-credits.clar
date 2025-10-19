;; time-credits.clar
;; A smart contract for managing time credits in a community time bank system
;; Issues and manages time credits for services provided within the community
;; Tracks service exchanges, maintains balanced reciprocity, and handles transfers

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-insufficient-balance (err u101))
(define-constant err-invalid-amount (err u102))
(define-constant err-self-transfer (err u103))
(define-constant err-user-not-found (err u104))
(define-constant err-service-not-found (err u105))
(define-constant err-invalid-rating (err u106))
(define-constant err-unauthorized (err u107))
(define-constant err-service-already-completed (err u108))
(define-constant err-invalid-service-id (err u109))

;; Data variables
(define-data-var total-supply uint u0)
(define-data-var next-service-id uint u1)
(define-data-var platform-fee-rate uint u50) ;; 0.5% in basis points (50/10000)

;; Data maps
(define-map balances principal uint)
(define-map user-profiles 
  principal 
  {
    total-earned: uint,
    total-spent: uint,
    services-provided: uint,
    services-received: uint,
    reputation-score: uint,
    is-active: bool
  }
)

(define-map service-records
  uint
  {
    provider: principal,
    receiver: principal,
    amount: uint,
    service-type: (string-ascii 50),
    description: (string-ascii 200),
    completion-time: uint,
    rating: (optional uint),
    is-completed: bool,
    is-disputed: bool
  }
)

(define-map service-categories
  (string-ascii 50)
  {
    base-rate: uint,
    is-active: bool,
    total-services: uint
  }
)

(define-map pending-transfers
  uint
  {
    from: principal,
    to: principal,
    amount: uint,
    service-id: (optional uint),
    is-executed: bool
  }
)

;; Private functions
(define-private (get-balance-or-default (user principal))
  (default-to u0 (map-get? balances user))
)

(define-private (update-user-profile (user principal) (earned uint) (spent uint) (provided uint) (received uint))
  (let ((current-profile (default-to 
    {total-earned: u0, total-spent: u0, services-provided: u0, services-received: u0, reputation-score: u100, is-active: true}
    (map-get? user-profiles user))))
    (map-set user-profiles user
      {
        total-earned: (+ (get total-earned current-profile) earned),
        total-spent: (+ (get total-spent current-profile) spent),
        services-provided: (+ (get services-provided current-profile) provided),
        services-received: (+ (get services-received current-profile) received),
        reputation-score: (get reputation-score current-profile),
        is-active: true
      }
    )
  )
)

(define-private (calculate-reputation (total-ratings uint) (average-rating uint) (services-count uint))
  (if (is-eq total-ratings u0)
    u100
    (let ((rating-component (* average-rating u60))
          (volume-component (if (>= services-count u10) u40 (* services-count u4))))
      (+ rating-component volume-component)
    )
  )
)

(define-private (apply-platform-fee (amount uint))
  (let ((fee (/ (* amount (var-get platform-fee-rate)) u10000)))
    (- amount fee)
  )
)

;; Public functions - Core time credit operations
(define-public (register-user)
  (begin
    (map-set user-profiles tx-sender
      {
        total-earned: u0,
        total-spent: u0,
        services-provided: u0,
        services-received: u0,
        reputation-score: u100,
        is-active: true
      }
    )
    (ok true)
  )
)

(define-public (mint-credits (recipient principal) (amount uint) (service-id uint))
  (let ((current-balance (get-balance-or-default recipient))
        (new-balance (+ current-balance amount)))
    (begin
      (asserts! (> amount u0) err-invalid-amount)
      (map-set balances recipient new-balance)
      (var-set total-supply (+ (var-get total-supply) amount))
      (update-user-profile recipient amount u0 u0 u0)
      (print {action: "mint", recipient: recipient, amount: amount, service-id: service-id})
      (ok new-balance)
    )
  )
)

(define-public (transfer (to principal) (amount uint) (service-id (optional uint)))
  (let ((sender-balance (get-balance-or-default tx-sender))
        (recipient-balance (get-balance-or-default to))
        (net-amount (apply-platform-fee amount)))
    (begin
      (asserts! (not (is-eq tx-sender to)) err-self-transfer)
      (asserts! (> amount u0) err-invalid-amount)
      (asserts! (>= sender-balance amount) err-insufficient-balance)
      
      (map-set balances tx-sender (- sender-balance amount))
      (map-set balances to (+ recipient-balance net-amount))
      
      (update-user-profile tx-sender u0 amount u0 u0)
      (update-user-profile to u0 u0 u0 u0)
      
      (print {action: "transfer", from: tx-sender, to: to, amount: amount, net-amount: net-amount, service-id: service-id})
      (ok net-amount)
    )
  )
)

(define-public (burn-credits (amount uint) (reason (string-ascii 100)))
  (let ((current-balance (get-balance-or-default tx-sender)))
    (begin
      (asserts! (> amount u0) err-invalid-amount)
      (asserts! (>= current-balance amount) err-insufficient-balance)
      
      (map-set balances tx-sender (- current-balance amount))
      (var-set total-supply (- (var-get total-supply) amount))
      
      (print {action: "burn", user: tx-sender, amount: amount, reason: reason})
      (ok (- current-balance amount))
    )
  )
)

;; Service management functions
(define-public (create-service-record 
  (provider principal) 
  (receiver principal) 
  (amount uint) 
  (service-type (string-ascii 50)) 
  (description (string-ascii 200))
)
  (let ((service-id (var-get next-service-id)))
    (begin
      (asserts! (> amount u0) err-invalid-amount)
      (asserts! (not (is-eq provider receiver)) err-self-transfer)
      
      (map-set service-records service-id
        {
          provider: provider,
          receiver: receiver,
          amount: amount,
          service-type: service-type,
          description: description,
          completion-time: stacks-block-height,
          rating: none,
          is-completed: false,
          is-disputed: false
        }
      )
      
      (var-set next-service-id (+ service-id u1))
      (print {action: "service-created", service-id: service-id, provider: provider, receiver: receiver})
      (ok service-id)
    )
  )
)

(define-public (complete-service (service-id uint))
  (let ((service (unwrap! (map-get? service-records service-id) err-service-not-found)))
    (begin
      (asserts! (or (is-eq tx-sender (get provider service)) (is-eq tx-sender (get receiver service))) err-unauthorized)
      (asserts! (not (get is-completed service)) err-service-already-completed)
      
      ;; Update service record
      (map-set service-records service-id
        (merge service {is-completed: true, completion-time: stacks-block-height})
      )
      
      ;; Transfer credits from receiver to provider
      (unwrap! (transfer (get provider service) (get amount service) (some service-id)) err-insufficient-balance)
      
      ;; Update user profiles
      (update-user-profile (get provider service) u0 u0 u1 u0)
      (update-user-profile (get receiver service) u0 u0 u0 u1)
      
      (print {action: "service-completed", service-id: service-id})
      (ok true)
    )
  )
)

(define-public (rate-service (service-id uint) (rating uint))
  (let ((service (unwrap! (map-get? service-records service-id) err-service-not-found)))
    (begin
      (asserts! (is-eq tx-sender (get receiver service)) err-unauthorized)
      (asserts! (get is-completed service) err-unauthorized)
      (asserts! (<= rating u5) err-invalid-rating)
      (asserts! (>= rating u1) err-invalid-rating)
      
      (map-set service-records service-id
        (merge service {rating: (some rating)})
      )
      
      (print {action: "service-rated", service-id: service-id, rating: rating})
      (ok true)
    )
  )
)

;; Category management
(define-public (add-service-category (category (string-ascii 50)) (base-rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> base-rate u0) err-invalid-amount)
    
    (map-set service-categories category
      {
        base-rate: base-rate,
        is-active: true,
        total-services: u0
      }
    )
    
    (print {action: "category-added", category: category, base-rate: base-rate})
    (ok true)
  )
)

;; Administrative functions
(define-public (set-platform-fee-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-rate u1000) err-invalid-amount) ;; Max 10%
    
    (var-set platform-fee-rate new-rate)
    (print {action: "fee-rate-updated", new-rate: new-rate})
    (ok true)
  )
)

(define-public (pause-user (user principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (let ((profile (unwrap! (map-get? user-profiles user) err-user-not-found)))
      (map-set user-profiles user (merge profile {is-active: false}))
    )
    (print {action: "user-paused", user: user})
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-balance (user principal))
  (ok (get-balance-or-default user))
)

(define-read-only (get-total-supply)
  (ok (var-get total-supply))
)

(define-read-only (get-user-profile (user principal))
  (ok (map-get? user-profiles user))
)

(define-read-only (get-service-record (service-id uint))
  (ok (map-get? service-records service-id))
)

(define-read-only (get-service-category (category (string-ascii 50)))
  (ok (map-get? service-categories category))
)

(define-read-only (get-platform-fee-rate)
  (ok (var-get platform-fee-rate))
)

(define-read-only (calculate-service-cost (service-type (string-ascii 50)) (hours uint))
  (match (map-get? service-categories service-type)
    category-info (ok (* (get base-rate category-info) hours))
    err-invalid-service-id
  )
)

;; title: time-credits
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

