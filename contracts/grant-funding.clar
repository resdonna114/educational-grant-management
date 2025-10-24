;; title: grant-funding
;; version: 1.0.0
;; summary: Educational grant funding platform
;; description: Manages grant application review, award tracking, budget monitoring, and reporting for educational grant programs

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-status (err u102))
(define-constant err-budget-exceeded (err u103))

(define-data-var application-nonce uint u0)

(define-map applications
  { application-id: uint }
  {
    applicant: principal,
    project-title: (string-ascii 100),
    requested-amount: uint,
    status: (string-ascii 20),
    submitted-at: uint,
    reviewed: bool
  }
)

(define-map grants
  { application-id: uint }
  {
    awarded-amount: uint,
    award-date: uint,
    spent-amount: uint,
    budget-status: (string-ascii 20)
  }
)

(define-map reviewers
  { reviewer: principal }
  { active: bool, applications-reviewed: uint }
)

(define-map expenditures
  { application-id: uint, expenditure-index: uint }
  {
    amount: uint,
    description: (string-ascii 100),
    timestamp: uint
  }
)

(define-public (submit-application (applicant principal) (title (string-ascii 100)) (amount uint))
  (let
    (
      (app-id (+ (var-get application-nonce) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set applications
      { application-id: app-id }
      {
        applicant: applicant,
        project-title: title,
        requested-amount: amount,
        status: "pending",
        submitted-at: stacks-block-height,
        reviewed: false
      }
    )
    (var-set application-nonce app-id)
    (ok app-id)
  )
)

(define-public (register-reviewer (reviewer principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set reviewers
      { reviewer: reviewer }
      { active: true, applications-reviewed: u0 }
    )
    (ok true)
  )
)

(define-public (review-application (app-id uint) (approved bool) (award-amount uint))
  (let
    (
      (app (unwrap! (map-get? applications { application-id: app-id }) err-not-found))
      (reviewer-data (unwrap! (map-get? reviewers { reviewer: tx-sender }) err-owner-only))
    )
    (asserts! (get active reviewer-data) err-owner-only)
    (map-set applications
      { application-id: app-id }
      (merge app {
        status: (if approved "approved" "rejected"),
        reviewed: true
      })
    )
    (if approved
      (map-set grants
        { application-id: app-id }
        {
          awarded-amount: award-amount,
          award-date: stacks-block-height,
          spent-amount: u0,
          budget-status: "active"
        }
      )
      true
    )
    (map-set reviewers
      { reviewer: tx-sender }
      (merge reviewer-data { applications-reviewed: (+ (get applications-reviewed reviewer-data) u1) })
    )
    (ok true)
  )
)

(define-public (record-expenditure (app-id uint) (exp-index uint) (amount uint) (description (string-ascii 100)))
  (let
    (
      (grant (unwrap! (map-get? grants { application-id: app-id }) err-not-found))
      (app (unwrap! (map-get? applications { application-id: app-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get applicant app)) err-owner-only)
    (asserts! (<= (+ (get spent-amount grant) amount) (get awarded-amount grant)) err-budget-exceeded)
    (map-set expenditures
      { application-id: app-id, expenditure-index: exp-index }
      {
        amount: amount,
        description: description,
        timestamp: stacks-block-height
      }
    )
    (map-set grants
      { application-id: app-id }
      (merge grant { spent-amount: (+ (get spent-amount grant) amount) })
    )
    (ok true)
  )
)

(define-public (update-budget-status (app-id uint) (new-status (string-ascii 20)))
  (let
    (
      (grant (unwrap! (map-get? grants { application-id: app-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set grants
      { application-id: app-id }
      (merge grant { budget-status: new-status })
    )
    (ok true)
  )
)

(define-read-only (get-application (app-id uint))
  (ok (map-get? applications { application-id: app-id }))
)

(define-read-only (get-grant (app-id uint))
  (ok (map-get? grants { application-id: app-id }))
)

(define-read-only (get-expenditure (app-id uint) (exp-index uint))
  (ok (map-get? expenditures { application-id: app-id, expenditure-index: exp-index }))
)

(define-read-only (get-reviewer (reviewer principal))
  (ok (map-get? reviewers { reviewer: reviewer }))
)
