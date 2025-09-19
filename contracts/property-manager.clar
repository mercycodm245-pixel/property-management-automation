(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))

(define-map properties 
  { property-id: uint }
  {
    owner: principal,
    tenant: (optional principal),
    monthly-rent: uint,
    deposit: uint,
    lease-start: (optional uint),
    lease-end: (optional uint),
    is-available: bool
  }
)

(define-map tenant-applications
  { property-id: uint, applicant: principal }
  {
    income: uint,
    credit-score: uint,
    application-date: uint,
    status: (string-ascii 20)
  }
)

(define-map maintenance-requests
  { request-id: uint }
  {
    property-id: uint,
    tenant: principal,
    description: (string-ascii 500),
    priority: (string-ascii 10),
    status: (string-ascii 20),
    cost: (optional uint),
    created-at: uint
  }
)

(define-data-var property-counter uint u0)
(define-data-var request-counter uint u0)

(define-read-only (get-property (property-id uint))
  (map-get? properties { property-id: property-id })
)

(define-read-only (get-tenant-application (property-id uint) (applicant principal))
  (map-get? tenant-applications { property-id: property-id, applicant: applicant })
)

(define-read-only (get-maintenance-request (request-id uint))
  (map-get? maintenance-requests { request-id: request-id })
)

(define-public (register-property (monthly-rent uint) (deposit uint))
  (let 
    (
      (property-id (+ (var-get property-counter) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set properties
      { property-id: property-id }
      {
        owner: tx-sender,
        tenant: none,
        monthly-rent: monthly-rent,
        deposit: deposit,
        lease-start: none,
        lease-end: none,
        is-available: true
      }
    )
    (var-set property-counter property-id)
    (ok property-id)
  )
)

(define-public (submit-application (property-id uint) (income uint) (credit-score uint))
  (let
    (
      (property (unwrap! (get-property property-id) err-not-found))
    )
    (asserts! (get is-available property) err-not-found)
    (asserts! (is-none (map-get? tenant-applications { property-id: property-id, applicant: tx-sender })) err-already-exists)
    (map-set tenant-applications
      { property-id: property-id, applicant: tx-sender }
      {
        income: income,
        credit-score: credit-score,
        application-date: stacks-block-height,
        status: "pending"
      }
    )
    (ok true)
  )
)

(define-public (approve-tenant (property-id uint) (tenant principal) (lease-months uint))
  (let
    (
      (property (unwrap! (get-property property-id) err-not-found))
      (application (unwrap! (get-tenant-application property-id tenant) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (get is-available property) err-not-found)
    (map-set properties
      { property-id: property-id }
      (merge property {
        tenant: (some tenant),
        lease-start: (some stacks-block-height),
        lease-end: (some (+ stacks-block-height (* lease-months u144))),
        is-available: false
      })
    )
    (map-set tenant-applications
      { property-id: property-id, applicant: tenant }
      (merge application { status: "approved" })
    )
    (ok true)
  )
)

(define-public (submit-maintenance-request (property-id uint) (description (string-ascii 500)) (priority (string-ascii 10)))
  (let
    (
      (property (unwrap! (get-property property-id) err-not-found))
      (request-id (+ (var-get request-counter) u1))
    )
    (asserts! (is-eq (some tx-sender) (get tenant property)) err-unauthorized)
    (map-set maintenance-requests
      { request-id: request-id }
      {
        property-id: property-id,
        tenant: tx-sender,
        description: description,
        priority: priority,
        status: "open",
        cost: none,
        created-at: stacks-block-height
      }
    )
    (var-set request-counter request-id)
    (ok request-id)
  )
)

(define-public (update-maintenance-status (request-id uint) (new-status (string-ascii 20)) (cost (optional uint)))
  (let
    (
      (request (unwrap! (get-maintenance-request request-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set maintenance-requests
      { request-id: request-id }
      (merge request {
        status: new-status,
        cost: cost
      })
    )
    (ok true)
  )
)
