;; title: non_profit_grant_allocation
;; version: 1.0.0
;; summary: Smart contract for Non-Profit Grant Allocation

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INSUFFICIENT-FUNDS (err u402))
(define-constant ERR-INVALID-AMOUNT (err u403))
(define-constant ERR-ALREADY-EXISTS (err u405))
(define-constant ERR-GRANT-CLOSED (err u406))
(define-constant ERR-INVALID-STATUS (err u407))

(define-data-var total-grants uint u0)
(define-data-var total-allocated uint u0)
(define-data-var contract-balance uint u0)

(define-map organizations
  { org-id: uint }
  {
    name: (string-ascii 256),
    owner: principal,
    created-at: uint,
    status: (string-ascii 32),
    total-received: uint
  }
)

(define-map grants
  { grant-id: uint }
  {
    org-id: uint,
    amount: uint,
    purpose: (string-ascii 512),
    status: (string-ascii 32),
    created-at: uint,
    deadline: uint,
    allocated-at: uint
  }
)

(define-map grant-applications
  { application-id: uint }
  {
    grant-id: uint,
    org-id: uint,
    applicant: principal,
    application-text: (string-ascii 1024),
    status: (string-ascii 32),
    applied-at: uint,
    approved-at: uint
  }
)

(define-map organization-index
  { owner: principal }
  { org-id: uint }
)

(define-read-only (get-organization (org-id uint))
  (map-get? organizations { org-id: org-id })
)

(define-read-only (get-grant (grant-id uint))
  (map-get? grants { grant-id: grant-id })
)

(define-read-only (get-grant-application (application-id uint))
  (map-get? grant-applications { application-id: application-id })
)

(define-read-only (get-contract-balance)
  (var-get contract-balance)
)

(define-read-only (get-total-allocated)
  (var-get total-allocated)
)

(define-read-only (get-organization-by-owner (owner principal))
  (match (map-get? organization-index { owner: owner })
    org-entry (map-get? organizations { org-id: (get org-id org-entry) })
    none
  )
)

(define-read-only (get-org-id-by-owner (owner principal))
  (match (map-get? organization-index { owner: owner })
    org-entry (some (get org-id org-entry))
    none
  )
)

(define-public (register-organization (name (string-ascii 256)))
  (let ((org-id (var-get total-grants)))
    (asserts! (is-none (map-get? organization-index { owner: tx-sender })) ERR-ALREADY-EXISTS)
    (asserts! (> (len name) u0) ERR-INVALID-AMOUNT)
    
    (map-set organizations
      { org-id: org-id }
      {
        name: name,
        owner: tx-sender,
        created-at: burn-block-height,
        status: "active",
        total-received: u0
      }
    )
    
    (map-set organization-index
      { owner: tx-sender }
      { org-id: org-id }
    )
    
    (ok org-id)
  )
)

(define-public (create-grant (org-id uint) (amount uint) (purpose (string-ascii 512)) (deadline uint))
  (let ((org (map-get? organizations { org-id: org-id })))
    (asserts! (is-some org) ERR-NOT-FOUND)
    (asserts! (is-eq (get owner (unwrap! org ERR-NOT-FOUND)) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (> deadline burn-block-height) ERR-INVALID-AMOUNT)
    
    (let ((grant-id (var-get total-grants)))
      (map-set grants
        { grant-id: grant-id }
        {
          org-id: org-id,
          amount: amount,
          purpose: purpose,
          status: "open",
          created-at: burn-block-height,
          deadline: deadline,
          allocated-at: u0
        }
      )
      
      (var-set total-grants (+ grant-id u1))
      (ok grant-id)
    )
  )
)

(define-public (apply-for-grant (grant-id uint) (application-text (string-ascii 1024)))
  (let (
    (grant (map-get? grants { grant-id: grant-id }))
    (applicant-org-id-opt (get-org-id-by-owner tx-sender))
  )
    (asserts! (is-some grant) ERR-NOT-FOUND)
    (asserts! (is-some applicant-org-id-opt) ERR-NOT-FOUND)
    
    (let ((grant-data (unwrap! grant ERR-NOT-FOUND))
          (applicant-org-id (unwrap! applicant-org-id-opt ERR-NOT-FOUND)))
      (asserts! (is-eq (get status grant-data) "open") ERR-GRANT-CLOSED)
      (asserts! (< burn-block-height (get deadline grant-data)) ERR-GRANT-CLOSED)
      
      (let ((application-id (var-get total-allocated)))
        (map-set grant-applications
          { application-id: application-id }
          {
            grant-id: grant-id,
            org-id: applicant-org-id,
            applicant: tx-sender,
            application-text: application-text,
            status: "pending",
            applied-at: burn-block-height,
            approved-at: u0
          }
        )
        
        (var-set total-allocated (+ application-id u1))
        (ok application-id)
      )
    )
  )
)

(define-public (approve-application (application-id uint) (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    
    (let ((application (map-get? grant-applications { application-id: application-id })))
      (asserts! (is-some application) ERR-NOT-FOUND)
      
      (let ((app-data (unwrap! application ERR-NOT-FOUND)))
        (asserts! (is-eq (get status app-data) "pending") ERR-INVALID-STATUS)
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)
        
        (let ((grant (map-get? grants { grant-id: (get grant-id app-data) })))
          (asserts! (is-some grant) ERR-NOT-FOUND)
          
          (let ((grant-data (unwrap! grant ERR-NOT-FOUND)))
            (asserts! (<= amount (get amount grant-data)) ERR-INSUFFICIENT-FUNDS)
            
            (map-set grant-applications
              { application-id: application-id }
              (merge app-data { status: "approved", approved-at: burn-block-height })
            )
            
            (let ((org (map-get? organizations { org-id: (get org-id app-data) })))
              (match org
                org-data
                (begin
                  (map-set organizations
                    { org-id: (get org-id app-data) }
                    (merge org-data { total-received: (+ (get total-received org-data) amount) })
                  )
                  (ok amount)
                )
                (ok amount)
              )
            )
          )
        )
      )
    )
  )
)

(define-public (close-grant (grant-id uint))
  (let ((grant (map-get? grants { grant-id: grant-id })))
    (asserts! (is-some grant) ERR-NOT-FOUND)
    (let ((grant-data (unwrap! grant ERR-NOT-FOUND)))
      (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
      (asserts! (is-eq (get status grant-data) "open") ERR-GRANT-CLOSED)
      (map-set grants
        { grant-id: grant-id }
        (merge grant-data { status: "closed", allocated-at: burn-block-height })
      )
      (ok grant-id)
    )
  )
)
