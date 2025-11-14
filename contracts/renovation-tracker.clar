;; title: renovation-tracker
;; version: 1.0.0
;; summary: Tokenized real estate renovation tracking with milestone-based payments
;; description: Property owners create renovation projects with milestones; contractors submit proof and receive STX payments upon verification.

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_INVALID_PARAMS (err u102))
(define-constant ERR_ALREADY_EXISTS (err u103))
(define-constant ERR_INSUFFICIENT_FUNDS (err u104))
(define-constant ERR_MILESTONE_NOT_PENDING (err u105))
(define-constant ERR_MILESTONE_ALREADY_PAID (err u106))
(define-constant ERR_PROJECT_INACTIVE (err u107))
(define-constant ERR_CONTRACTOR_MISMATCH (err u108))
(define-constant ERR_INVALID_MILESTONE_INDEX (err u109))
(define-constant ERR_PROOF_EMPTY (err u110))
(define-constant ERR_TRANSFER_FAILED (err u111))
(define-constant ERR_DISPUTE_ALREADY_ACTIVE (err u112))
(define-constant ERR_NO_ACTIVE_DISPUTE (err u113))

(define-constant STATUS_PENDING u0)
(define-constant STATUS_PROOF_SUBMITTED u1)
(define-constant STATUS_VERIFIED u2)
(define-constant STATUS_REJECTED u3)
(define-constant STATUS_PAID u4)

(define-constant PROJECT_STATUS_ACTIVE u1)
(define-constant PROJECT_STATUS_COMPLETED u2)
(define-constant PROJECT_STATUS_CANCELLED u3)

;; data vars
(define-data-var project-counter uint u0)
(define-data-var milestone-global-counter uint u0)

;; data maps
(define-map projects
  { project-id: uint }
  {
    owner: principal,
    contractor: principal,
    property-address: (string-ascii 256),
    total-budget: uint,
    escrow-balance: uint,
    milestone-count: uint,
    paid-count: uint,
    status: uint,
    created-at: uint,
    dispute-active: bool,
    dispute-reason: (string-ascii 512)
  }
)

(define-map milestones
  { project-id: uint, milestone-index: uint }
  {
    description: (string-ascii 256),
    payment-amount: uint,
    status: uint,
    proof-hash: (optional (string-ascii 128)),
    proof-url: (optional (string-ascii 512)),
    submitted-at: (optional uint),
    verified-at: (optional uint),
    paid-at: (optional uint)
  }
)

(define-map project-metadata
  { project-id: uint }
  {
    renovation-type: (string-ascii 64),
    estimated-duration-days: uint,
    start-date: uint,
    notes: (string-ascii 1024)
  }
)

(define-map contractor-stats
  { contractor: principal }
  {
    total-projects: uint,
    completed-projects: uint,
    total-earned: uint,
    active-projects: uint
  }
)

(define-map owner-stats
  { owner: principal }
  {
    total-projects-created: uint,
    total-spent: uint,
    active-projects: uint
  }
)

;; private functions
(define-private (update-contractor-stats-on-create (contractor principal))
  (let
    (
      (current-stats (default-to
        { total-projects: u0, completed-projects: u0, total-earned: u0, active-projects: u0 }
        (map-get? contractor-stats { contractor: contractor })
      ))
    )
    (map-set contractor-stats
      { contractor: contractor }
      (merge current-stats {
        total-projects: (+ (get total-projects current-stats) u1),
        active-projects: (+ (get active-projects current-stats) u1)
      })
    )
  )
)

(define-private (update-owner-stats-on-create (owner principal))
  (let
    (
      (current-stats (default-to
        { total-projects-created: u0, total-spent: u0, active-projects: u0 }
        (map-get? owner-stats { owner: owner })
      ))
    )
    (map-set owner-stats
      { owner: owner }
      (merge current-stats {
        total-projects-created: (+ (get total-projects-created current-stats) u1),
        active-projects: (+ (get active-projects current-stats) u1)
      })
    )
  )
)

(define-private (decrement-active-projects-owner (owner principal))
  (let
    (
      (current-stats (unwrap! (map-get? owner-stats { owner: owner }) ERR_NOT_FOUND))
    )
    (map-set owner-stats
      { owner: owner }
      (merge current-stats {
        active-projects: (if (> (get active-projects current-stats) u0)
          (- (get active-projects current-stats) u1)
          u0
        )
      })
    )
    (ok true)
  )
)

(define-private (decrement-active-projects-contractor (contractor principal))
  (let
    (
      (current-stats (unwrap! (map-get? contractor-stats { contractor: contractor }) ERR_NOT_FOUND))
    )
    (map-set contractor-stats
      { contractor: contractor }
      (merge current-stats {
        active-projects: (if (> (get active-projects current-stats) u0)
          (- (get active-projects current-stats) u1)
          u0
        )
      })
    )
    (ok true)
  )
)

;; public functions
(define-public (create-project
    (contractor principal)
    (property-address (string-ascii 256))
    (total-budget uint)
    (milestone-descriptions (list 20 (string-ascii 256)))
    (milestone-payments (list 20 uint))
    (renovation-type (string-ascii 64))
    (estimated-duration-days uint)
    (notes (string-ascii 1024))
  )
  (let
    (
      (new-project-id (+ (var-get project-counter) u1))
      (milestone-count (len milestone-descriptions))
      (payment-count (len milestone-payments))
      (total-milestone-payments (fold + milestone-payments u0))
    )
    (asserts! (> milestone-count u0) ERR_INVALID_PARAMS)
    (asserts! (is-eq milestone-count payment-count) ERR_INVALID_PARAMS)
    (asserts! (is-eq total-budget total-milestone-payments) ERR_INVALID_PARAMS)
    (asserts! (> total-budget u0) ERR_INVALID_PARAMS)
    (asserts! (not (is-eq contractor tx-sender)) ERR_INVALID_PARAMS)
    
    (map-set projects
      { project-id: new-project-id }
      {
        owner: tx-sender,
        contractor: contractor,
        property-address: property-address,
        total-budget: total-budget,
        escrow-balance: u0,
        milestone-count: milestone-count,
        paid-count: u0,
        status: PROJECT_STATUS_ACTIVE,
        created-at: burn-block-height,
        dispute-active: false,
        dispute-reason: ""
      }
    )
    
    (map-set project-metadata
      { project-id: new-project-id }
      {
        renovation-type: renovation-type,
        estimated-duration-days: estimated-duration-days,
        start-date: burn-block-height,
        notes: notes
      }
    )
    
    (var-set project-counter new-project-id)
    (begin
      (unwrap-panic (as-max-len? milestone-descriptions u20))
      (unwrap-panic (as-max-len? milestone-payments u20))
      (map store-single-milestone 
        (list 
          { idx: u0, pid: new-project-id, desc: (unwrap-panic (element-at milestone-descriptions u0)), pay: (unwrap-panic (element-at milestone-payments u0)) }
          { idx: u1, pid: new-project-id, desc: (default-to "" (element-at milestone-descriptions u1)), pay: (default-to u0 (element-at milestone-payments u1)) }
          { idx: u2, pid: new-project-id, desc: (default-to "" (element-at milestone-descriptions u2)), pay: (default-to u0 (element-at milestone-payments u2)) }
          { idx: u3, pid: new-project-id, desc: (default-to "" (element-at milestone-descriptions u3)), pay: (default-to u0 (element-at milestone-payments u3)) }
          { idx: u4, pid: new-project-id, desc: (default-to "" (element-at milestone-descriptions u4)), pay: (default-to u0 (element-at milestone-payments u4)) }
          { idx: u5, pid: new-project-id, desc: (default-to "" (element-at milestone-descriptions u5)), pay: (default-to u0 (element-at milestone-payments u5)) }
          { idx: u6, pid: new-project-id, desc: (default-to "" (element-at milestone-descriptions u6)), pay: (default-to u0 (element-at milestone-payments u6)) }
          { idx: u7, pid: new-project-id, desc: (default-to "" (element-at milestone-descriptions u7)), pay: (default-to u0 (element-at milestone-payments u7)) }
          { idx: u8, pid: new-project-id, desc: (default-to "" (element-at milestone-descriptions u8)), pay: (default-to u0 (element-at milestone-payments u8)) }
          { idx: u9, pid: new-project-id, desc: (default-to "" (element-at milestone-descriptions u9)), pay: (default-to u0 (element-at milestone-payments u9)) }
          { idx: u10, pid: new-project-id, desc: (default-to "" (element-at milestone-descriptions u10)), pay: (default-to u0 (element-at milestone-payments u10)) }
          { idx: u11, pid: new-project-id, desc: (default-to "" (element-at milestone-descriptions u11)), pay: (default-to u0 (element-at milestone-payments u11)) }
          { idx: u12, pid: new-project-id, desc: (default-to "" (element-at milestone-descriptions u12)), pay: (default-to u0 (element-at milestone-payments u12)) }
          { idx: u13, pid: new-project-id, desc: (default-to "" (element-at milestone-descriptions u13)), pay: (default-to u0 (element-at milestone-payments u13)) }
          { idx: u14, pid: new-project-id, desc: (default-to "" (element-at milestone-descriptions u14)), pay: (default-to u0 (element-at milestone-payments u14)) }
          { idx: u15, pid: new-project-id, desc: (default-to "" (element-at milestone-descriptions u15)), pay: (default-to u0 (element-at milestone-payments u15)) }
          { idx: u16, pid: new-project-id, desc: (default-to "" (element-at milestone-descriptions u16)), pay: (default-to u0 (element-at milestone-payments u16)) }
          { idx: u17, pid: new-project-id, desc: (default-to "" (element-at milestone-descriptions u17)), pay: (default-to u0 (element-at milestone-payments u17)) }
          { idx: u18, pid: new-project-id, desc: (default-to "" (element-at milestone-descriptions u18)), pay: (default-to u0 (element-at milestone-payments u18)) }
          { idx: u19, pid: new-project-id, desc: (default-to "" (element-at milestone-descriptions u19)), pay: (default-to u0 (element-at milestone-payments u19)) }
        )
      )
    )
    (update-contractor-stats-on-create contractor)
    (update-owner-stats-on-create tx-sender)
    (ok new-project-id)
  )
)

(define-private (store-single-milestone (data { idx: uint, pid: uint, desc: (string-ascii 256), pay: uint }))
  (if (and (< (get idx data) u20) (> (len (get desc data)) u0))
    (map-set milestones
      { project-id: (get pid data), milestone-index: (get idx data) }
      {
        description: (get desc data),
        payment-amount: (get pay data),
        status: STATUS_PENDING,
        proof-hash: none,
        proof-url: none,
        submitted-at: none,
        verified-at: none,
        paid-at: none
      }
    )
    false
  )
)

(define-public (deposit-funds (project-id uint) (amount uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) ERR_NOT_FOUND))
    )
    (asserts! (is-eq (get owner project) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status project) PROJECT_STATUS_ACTIVE) ERR_PROJECT_INACTIVE)
    (asserts! (> amount u0) ERR_INVALID_PARAMS)
    
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    (map-set projects
      { project-id: project-id }
      (merge project { escrow-balance: (+ (get escrow-balance project) amount) })
    )
    (ok true)
  )
)

(define-public (submit-milestone-proof
    (project-id uint)
    (milestone-index uint)
    (proof-hash (string-ascii 128))
    (proof-url (string-ascii 512))
  )
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) ERR_NOT_FOUND))
      (milestone (unwrap! (map-get? milestones { project-id: project-id, milestone-index: milestone-index }) ERR_INVALID_MILESTONE_INDEX))
    )
    (asserts! (is-eq (get contractor project) tx-sender) ERR_CONTRACTOR_MISMATCH)
    (asserts! (is-eq (get status project) PROJECT_STATUS_ACTIVE) ERR_PROJECT_INACTIVE)
    (asserts! (< milestone-index (get milestone-count project)) ERR_INVALID_MILESTONE_INDEX)
    (asserts! (is-eq (get status milestone) STATUS_PENDING) ERR_MILESTONE_NOT_PENDING)
    (asserts! (> (len proof-hash) u0) ERR_PROOF_EMPTY)
    
    (map-set milestones
      { project-id: project-id, milestone-index: milestone-index }
      (merge milestone {
        status: STATUS_PROOF_SUBMITTED,
        proof-hash: (some proof-hash),
        proof-url: (some proof-url),
        submitted-at: (some burn-block-height)
      })
    )
    (ok true)
  )
)

(define-public (verify-and-release-payment (project-id uint) (milestone-index uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) ERR_NOT_FOUND))
      (milestone (unwrap! (map-get? milestones { project-id: project-id, milestone-index: milestone-index }) ERR_INVALID_MILESTONE_INDEX))
      (payment-amount (get payment-amount milestone))
    )
    (asserts! (is-eq (get owner project) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status project) PROJECT_STATUS_ACTIVE) ERR_PROJECT_INACTIVE)
    (asserts! (< milestone-index (get milestone-count project)) ERR_INVALID_MILESTONE_INDEX)
    (asserts! (is-eq (get status milestone) STATUS_PROOF_SUBMITTED) ERR_MILESTONE_NOT_PENDING)
    (asserts! (>= (get escrow-balance project) payment-amount) ERR_INSUFFICIENT_FUNDS)
    
    (try! (as-contract (stx-transfer? payment-amount tx-sender (get contractor project))))
    
    (map-set milestones
      { project-id: project-id, milestone-index: milestone-index }
      (merge milestone {
        status: STATUS_PAID,
        verified-at: (some burn-block-height),
        paid-at: (some burn-block-height)
      })
    )
    
    (let
      (
        (new-paid-count (+ (get paid-count project) u1))
        (new-escrow (- (get escrow-balance project) payment-amount))
        (new-status (if (is-eq new-paid-count (get milestone-count project))
          PROJECT_STATUS_COMPLETED
          PROJECT_STATUS_ACTIVE
        ))
      )
      (map-set projects
        { project-id: project-id }
        (merge project {
          escrow-balance: new-escrow,
          paid-count: new-paid-count,
          status: new-status
        })
      )
      
      (if (is-eq new-status PROJECT_STATUS_COMPLETED)
        (begin
          (unwrap! (mark-project-completed project-id) ERR_UNAUTHORIZED)
          (ok true)
        )
        (ok true)
      )
    )
  )
)

(define-private (mark-project-completed (project-id uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) ERR_NOT_FOUND))
      (contractor (get contractor project))
      (owner (get owner project))
      (current-contractor-stats (unwrap! (map-get? contractor-stats { contractor: contractor }) ERR_NOT_FOUND))
      (current-owner-stats (unwrap! (map-get? owner-stats { owner: owner }) ERR_NOT_FOUND))
    )
    (map-set contractor-stats
      { contractor: contractor }
      (merge current-contractor-stats {
        completed-projects: (+ (get completed-projects current-contractor-stats) u1),
        total-earned: (+ (get total-earned current-contractor-stats) (get total-budget project))
      })
    )
    
    (map-set owner-stats
      { owner: owner }
      (merge current-owner-stats {
        total-spent: (+ (get total-spent current-owner-stats) (get total-budget project))
      })
    )
    
    (unwrap! (decrement-active-projects-owner owner) ERR_UNAUTHORIZED)
    (unwrap! (decrement-active-projects-contractor contractor) ERR_UNAUTHORIZED)
    (ok true)
  )
)

(define-public (reject-milestone-proof (project-id uint) (milestone-index uint) (rejection-reason (string-ascii 256)))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) ERR_NOT_FOUND))
      (milestone (unwrap! (map-get? milestones { project-id: project-id, milestone-index: milestone-index }) ERR_INVALID_MILESTONE_INDEX))
    )
    (asserts! (is-eq (get owner project) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status project) PROJECT_STATUS_ACTIVE) ERR_PROJECT_INACTIVE)
    (asserts! (is-eq (get status milestone) STATUS_PROOF_SUBMITTED) ERR_MILESTONE_NOT_PENDING)
    
    (map-set milestones
      { project-id: project-id, milestone-index: milestone-index }
      (merge milestone { status: STATUS_REJECTED })
    )
    (ok true)
  )
)

(define-public (resubmit-milestone-proof
    (project-id uint)
    (milestone-index uint)
    (proof-hash (string-ascii 128))
    (proof-url (string-ascii 512))
  )
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) ERR_NOT_FOUND))
      (milestone (unwrap! (map-get? milestones { project-id: project-id, milestone-index: milestone-index }) ERR_INVALID_MILESTONE_INDEX))
    )
    (asserts! (is-eq (get contractor project) tx-sender) ERR_CONTRACTOR_MISMATCH)
    (asserts! (is-eq (get status project) PROJECT_STATUS_ACTIVE) ERR_PROJECT_INACTIVE)
    (asserts! (is-eq (get status milestone) STATUS_REJECTED) ERR_MILESTONE_NOT_PENDING)
    (asserts! (> (len proof-hash) u0) ERR_PROOF_EMPTY)
    
    (map-set milestones
      { project-id: project-id, milestone-index: milestone-index }
      (merge milestone {
        status: STATUS_PROOF_SUBMITTED,
        proof-hash: (some proof-hash),
        proof-url: (some proof-url),
        submitted-at: (some burn-block-height)
      })
    )
    (ok true)
  )
)

(define-public (open-dispute (project-id uint) (dispute-reason (string-ascii 512)))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) ERR_NOT_FOUND))
    )
    (asserts! (is-eq (get owner project) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status project) PROJECT_STATUS_ACTIVE) ERR_PROJECT_INACTIVE)
    (asserts! (not (get dispute-active project)) ERR_DISPUTE_ALREADY_ACTIVE)
    
    (map-set projects
      { project-id: project-id }
      (merge project {
        dispute-active: true,
        dispute-reason: dispute-reason
      })
    )
    (ok true)
  )
)

(define-public (close-dispute (project-id uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) ERR_NOT_FOUND))
    )
    (asserts! (is-eq (get owner project) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (get dispute-active project) ERR_NO_ACTIVE_DISPUTE)
    
    (map-set projects
      { project-id: project-id }
      (merge project {
        dispute-active: false,
        dispute-reason: ""
      })
    )
    (ok true)
  )
)

(define-public (cancel-project (project-id uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) ERR_NOT_FOUND))
      (refund-amount (get escrow-balance project))
    )
    (asserts! (is-eq (get owner project) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status project) PROJECT_STATUS_ACTIVE) ERR_PROJECT_INACTIVE)
    
    (if (> refund-amount u0)
      (try! (as-contract (stx-transfer? refund-amount tx-sender (get owner project))))
      true
    )
    
    (map-set projects
      { project-id: project-id }
      (merge project {
        status: PROJECT_STATUS_CANCELLED,
        escrow-balance: u0
      })
    )
    
    (unwrap! (decrement-active-projects-owner (get owner project)) ERR_UNAUTHORIZED)
    (unwrap! (decrement-active-projects-contractor (get contractor project)) ERR_UNAUTHORIZED)
    (ok true)
  )
)

;; read only functions
(define-read-only (get-project (project-id uint))
  (ok (map-get? projects { project-id: project-id }))
)

(define-read-only (get-milestone (project-id uint) (milestone-index uint))
  (ok (map-get? milestones { project-id: project-id, milestone-index: milestone-index }))
)

(define-read-only (get-project-metadata (project-id uint))
  (ok (map-get? project-metadata { project-id: project-id }))
)

(define-read-only (get-contractor-stats (contractor principal))
  (ok (map-get? contractor-stats { contractor: contractor }))
)

(define-read-only (get-owner-stats (owner principal))
  (ok (map-get? owner-stats { owner: owner }))
)

(define-read-only (get-project-counter)
  (ok (var-get project-counter))
)

(define-read-only (get-project-progress (project-id uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) ERR_NOT_FOUND))
    )
    (ok {
      paid-milestones: (get paid-count project),
      total-milestones: (get milestone-count project),
      escrow-balance: (get escrow-balance project),
      total-budget: (get total-budget project),
      status: (get status project)
    })
  )
)

(define-read-only (is-milestone-paid (project-id uint) (milestone-index uint))
  (let
    (
      (milestone (unwrap! (map-get? milestones { project-id: project-id, milestone-index: milestone-index }) ERR_INVALID_MILESTONE_INDEX))
    )
    (ok (is-eq (get status milestone) STATUS_PAID))
  )
)

(define-read-only (get-contract-balance)
  (ok (stx-get-balance (as-contract tx-sender)))
)

