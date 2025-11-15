;; Disability Support Coordinator Contract
;; Manages service providers, assistive technology, accessibility assessments, and inclusion programs

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-insufficient-funds (err u105))
(define-constant err-not-available (err u106))

;; Data Variables
(define-data-var client-id-nonce uint u0)
(define-data-var provider-id-nonce uint u0)
(define-data-var service-id-nonce uint u0)
(define-data-var equipment-id-nonce uint u0)
(define-data-var assessment-id-nonce uint u0)
(define-data-var program-id-nonce uint u0)
(define-data-var resource-fund uint u0)

;; Data Maps

;; Service clients
(define-map clients
  { client-id: uint }
  {
    address: principal,
    name: (string-ascii 100),
    support-needs: (list 5 (string-ascii 50)),
    active: bool,
    registration-block: uint
  }
)

(define-map client-by-address
  { address: principal }
  { client-id: uint }
)

;; Service providers
(define-map providers
  { provider-id: uint }
  {
    address: principal,
    name: (string-ascii 100),
    specialization: (string-ascii 100),
    credentials: (string-ascii 200),
    services-provided: uint,
    rating: uint,
    reviews-count: uint,
    verified: bool,
    active: bool,
    registration-block: uint
  }
)

(define-map provider-by-address
  { address: principal }
  { provider-id: uint }
)

;; Service requests and delivery
(define-map services
  { service-id: uint }
  {
    client-id: uint,
    provider-id: uint,
    service-type: (string-ascii 100),
    description: (string-ascii 300),
    status: (string-ascii 20),
    request-block: uint,
    completion-block: uint
  }
)

;; Assistive technology equipment
(define-map equipment
  { equipment-id: uint }
  {
    name: (string-ascii 100),
    description: (string-ascii 300),
    equipment-type: (string-ascii 50),
    quantity-available: uint,
    assigned-to: uint,
    active: bool
  }
)

;; Accessibility assessments
(define-map assessments
  { assessment-id: uint }
  {
    client-id: uint,
    assessor-id: uint,
    location-type: (string-ascii 50),
    findings: (string-ascii 500),
    recommendations: (string-ascii 500),
    status: (string-ascii 20),
    assessment-block: uint
  }
)

;; Community inclusion programs
(define-map programs
  { program-id: uint }
  {
    name: (string-ascii 100),
    description: (string-ascii 300),
    program-type: (string-ascii 50),
    organizer-id: uint,
    participants: uint,
    max-participants: uint,
    start-block: uint,
    active: bool
  }
)

;; Program participation
(define-map program-participants
  { program-id: uint, client-id: uint }
  {
    joined-block: uint,
    attendance-count: uint
  }
)

;; Provider reviews
(define-map provider-reviews
  { provider-id: uint, client-id: uint }
  {
    rating: uint,
    feedback: (string-ascii 300),
    review-block: uint
  }
)

;; Advocacy resources
(define-map advocacy-resources
  { resource-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 300),
    resource-type: (string-ascii 50),
    author-id: uint,
    created-block: uint
  }
)

;; Read-only functions

(define-read-only (get-client (client-id uint))
  (map-get? clients { client-id: client-id })
)

(define-read-only (get-client-by-address (address principal))
  (match (map-get? client-by-address { address: address })
    entry (map-get? clients { client-id: (get client-id entry) })
    none
  )
)

(define-read-only (get-provider (provider-id uint))
  (map-get? providers { provider-id: provider-id })
)

(define-read-only (get-service (service-id uint))
  (map-get? services { service-id: service-id })
)

(define-read-only (get-equipment (equipment-id uint))
  (map-get? equipment { equipment-id: equipment-id })
)

(define-read-only (get-assessment (assessment-id uint))
  (map-get? assessments { assessment-id: assessment-id })
)

(define-read-only (get-program (program-id uint))
  (map-get? programs { program-id: program-id })
)

(define-read-only (get-resource-fund)
  (ok (var-get resource-fund))
)

;; Public functions

;; Register as a client
(define-public (register-client 
    (name (string-ascii 100)) 
    (support-needs (list 5 (string-ascii 50))))
  (let
    (
      (client-id (var-get client-id-nonce))
      (caller tx-sender)
    )
    (asserts! (is-none (map-get? client-by-address { address: caller })) err-already-exists)
    
    (map-set clients
      { client-id: client-id }
      {
        address: caller,
        name: name,
        support-needs: support-needs,
        active: true,
        registration-block: stacks-block-height
      }
    )
    
    (map-set client-by-address
      { address: caller }
      { client-id: client-id }
    )
    
    (var-set client-id-nonce (+ client-id u1))
    (ok client-id)
  )
)

;; Register as a service provider
(define-public (register-provider 
    (name (string-ascii 100)) 
    (specialization (string-ascii 100)) 
    (credentials (string-ascii 200)))
  (let
    (
      (provider-id (var-get provider-id-nonce))
      (caller tx-sender)
    )
    (asserts! (is-none (map-get? provider-by-address { address: caller })) err-already-exists)
    
    (map-set providers
      { provider-id: provider-id }
      {
        address: caller,
        name: name,
        specialization: specialization,
        credentials: credentials,
        services-provided: u0,
        rating: u0,
        reviews-count: u0,
        verified: false,
        active: true,
        registration-block: stacks-block-height
      }
    )
    
    (map-set provider-by-address
      { address: caller }
      { provider-id: provider-id }
    )
    
    (var-set provider-id-nonce (+ provider-id u1))
    (ok provider-id)
  )
)

;; Verify a provider
(define-public (verify-provider (provider-id uint))
  (let
    (
      (provider (unwrap! (map-get? providers { provider-id: provider-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set providers
      { provider-id: provider-id }
      (merge provider { verified: true })
    )
    
    (ok true)
  )
)

;; Request a service
(define-public (request-service 
    (provider-id uint) 
    (service-type (string-ascii 100)) 
    (description (string-ascii 300)))
  (let
    (
      (service-id (var-get service-id-nonce))
      (caller tx-sender)
      (client-lookup (unwrap! (map-get? client-by-address { address: caller }) err-not-found))
      (client-id (get client-id client-lookup))
      (provider (unwrap! (map-get? providers { provider-id: provider-id }) err-not-found))
    )
    (asserts! (get active provider) err-invalid-input)
    (asserts! (get verified provider) err-unauthorized)
    
    (map-set services
      { service-id: service-id }
      {
        client-id: client-id,
        provider-id: provider-id,
        service-type: service-type,
        description: description,
        status: "requested",
        request-block: stacks-block-height,
        completion-block: u0
      }
    )
    
    (var-set service-id-nonce (+ service-id u1))
    (ok service-id)
  )
)

;; Complete a service
(define-public (complete-service (service-id uint))
  (let
    (
      (caller tx-sender)
      (service (unwrap! (map-get? services { service-id: service-id }) err-not-found))
      (provider (unwrap! (map-get? providers { provider-id: (get provider-id service) }) err-not-found))
    )
    (asserts! (is-eq caller (get address provider)) err-unauthorized)
    (asserts! (is-eq (get status service) "requested") err-invalid-input)
    
    (map-set services
      { service-id: service-id }
      (merge service {
        status: "completed",
        completion-block: stacks-block-height
      })
    )
    
    (map-set providers
      { provider-id: (get provider-id service) }
      (merge provider { services-provided: (+ (get services-provided provider) u1) })
    )
    
    (ok true)
  )
)

;; Add equipment to inventory
(define-public (add-equipment 
    (name (string-ascii 100)) 
    (description (string-ascii 300)) 
    (equipment-type (string-ascii 50)) 
    (quantity uint))
  (let
    (
      (equipment-id (var-get equipment-id-nonce))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> quantity u0) err-invalid-input)
    
    (map-set equipment
      { equipment-id: equipment-id }
      {
        name: name,
        description: description,
        equipment-type: equipment-type,
        quantity-available: quantity,
        assigned-to: u0,
        active: true
      }
    )
    
    (var-set equipment-id-nonce (+ equipment-id u1))
    (ok equipment-id)
  )
)

;; Assign equipment to client
(define-public (assign-equipment (equipment-id uint) (client-id uint))
  (let
    (
      (equip (unwrap! (map-get? equipment { equipment-id: equipment-id }) err-not-found))
      (client (unwrap! (map-get? clients { client-id: client-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> (get quantity-available equip) u0) err-not-available)
    
    (map-set equipment
      { equipment-id: equipment-id }
      (merge equip {
        quantity-available: (- (get quantity-available equip) u1),
        assigned-to: client-id
      })
    )
    
    (ok true)
  )
)

;; Request accessibility assessment
(define-public (request-assessment 
    (assessor-id uint) 
    (location-type (string-ascii 50)))
  (let
    (
      (assessment-id (var-get assessment-id-nonce))
      (caller tx-sender)
      (client-lookup (unwrap! (map-get? client-by-address { address: caller }) err-not-found))
      (client-id (get client-id client-lookup))
      (assessor (unwrap! (map-get? providers { provider-id: assessor-id }) err-not-found))
    )
    (asserts! (get verified assessor) err-unauthorized)
    
    (map-set assessments
      { assessment-id: assessment-id }
      {
        client-id: client-id,
        assessor-id: assessor-id,
        location-type: location-type,
        findings: "",
        recommendations: "",
        status: "scheduled",
        assessment-block: stacks-block-height
      }
    )
    
    (var-set assessment-id-nonce (+ assessment-id u1))
    (ok assessment-id)
  )
)

;; Complete assessment
(define-public (complete-assessment 
    (assessment-id uint) 
    (findings (string-ascii 500)) 
    (recommendations (string-ascii 500)))
  (let
    (
      (caller tx-sender)
      (assessment (unwrap! (map-get? assessments { assessment-id: assessment-id }) err-not-found))
      (assessor (unwrap! (map-get? providers { provider-id: (get assessor-id assessment) }) err-not-found))
    )
    (asserts! (is-eq caller (get address assessor)) err-unauthorized)
    (asserts! (is-eq (get status assessment) "scheduled") err-invalid-input)
    
    (map-set assessments
      { assessment-id: assessment-id }
      (merge assessment {
        findings: findings,
        recommendations: recommendations,
        status: "completed"
      })
    )
    
    (ok true)
  )
)

;; Create inclusion program
(define-public (create-program 
    (name (string-ascii 100)) 
    (description (string-ascii 300)) 
    (program-type (string-ascii 50)) 
    (max-participants uint) 
    (start-block uint))
  (let
    (
      (program-id (var-get program-id-nonce))
      (caller tx-sender)
      (provider-lookup (unwrap! (map-get? provider-by-address { address: caller }) err-not-found))
      (provider-id (get provider-id provider-lookup))
    )
    (asserts! (> max-participants u0) err-invalid-input)
    
    (map-set programs
      { program-id: program-id }
      {
        name: name,
        description: description,
        program-type: program-type,
        organizer-id: provider-id,
        participants: u0,
        max-participants: max-participants,
        start-block: start-block,
        active: true
      }
    )
    
    (var-set program-id-nonce (+ program-id u1))
    (ok program-id)
  )
)

;; Join a program
(define-public (join-program (program-id uint))
  (let
    (
      (caller tx-sender)
      (client-lookup (unwrap! (map-get? client-by-address { address: caller }) err-not-found))
      (client-id (get client-id client-lookup))
      (program (unwrap! (map-get? programs { program-id: program-id }) err-not-found))
    )
    (asserts! (get active program) err-invalid-input)
    (asserts! (< (get participants program) (get max-participants program)) err-invalid-input)
    (asserts! (is-none (map-get? program-participants { program-id: program-id, client-id: client-id })) err-already-exists)
    
    (map-set program-participants
      { program-id: program-id, client-id: client-id }
      {
        joined-block: stacks-block-height,
        attendance-count: u0
      }
    )
    
    (map-set programs
      { program-id: program-id }
      (merge program { participants: (+ (get participants program) u1) })
    )
    
    (ok true)
  )
)

;; Review a provider
(define-public (review-provider 
    (provider-id uint) 
    (rating uint) 
    (feedback (string-ascii 300)))
  (let
    (
      (caller tx-sender)
      (client-lookup (unwrap! (map-get? client-by-address { address: caller }) err-not-found))
      (client-id (get client-id client-lookup))
      (provider (unwrap! (map-get? providers { provider-id: provider-id }) err-not-found))
    )
    (asserts! (<= rating u5) err-invalid-input)
    (asserts! (> rating u0) err-invalid-input)
    
    (map-set provider-reviews
      { provider-id: provider-id, client-id: client-id }
      {
        rating: rating,
        feedback: feedback,
        review-block: stacks-block-height
      }
    )
    
    (let
      (
        (new-reviews-count (+ (get reviews-count provider) u1))
        (new-rating (/ (+ (* (get rating provider) (get reviews-count provider)) rating) new-reviews-count))
      )
      (map-set providers
        { provider-id: provider-id }
        (merge provider {
          rating: new-rating,
          reviews-count: new-reviews-count
        })
      )
    )
    
    (ok true)
  )
)

;; Fund resource pool
(define-public (fund-resources (amount uint))
  (begin
    (asserts! (> amount u0) err-invalid-input)
    (var-set resource-fund (+ (var-get resource-fund) amount))
    (ok true)
  )
)

;; title: disability-support-coordinator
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

