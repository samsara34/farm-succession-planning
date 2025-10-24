(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-input (err u103))

(define-map estates
  { estate-id: uint }
  {
    farm-owner: principal,
    advisor: principal,
    estate-value: uint,
    status: (string-ascii 20),
    analysis-date: uint
  }
)

(define-map transition-plans
  { estate-id: uint, plan-id: uint }
  {
    successor: principal,
    transition-type: (string-ascii 50),
    timeline: uint,
    approval-status: (string-ascii 20)
  }
)

(define-map mediation-sessions
  { estate-id: uint, session-id: uint }
  {
    participants: (list 5 principal),
    session-date: uint,
    resolution-status: (string-ascii 30),
    notes: (string-ascii 200)
  }
)

(define-map legal-coordination
  { estate-id: uint, coordination-id: uint }
  {
    legal-advisor: principal,
    document-type: (string-ascii 50),
    filing-date: uint,
    completion-status: bool
  }
)

(define-data-var estate-counter uint u0)
(define-data-var plan-counter uint u0)
(define-data-var session-counter uint u0)
(define-data-var coordination-counter uint u0)

(define-public (create-estate-analysis (farm-owner principal) (estate-value uint))
  (let
    (
      (new-estate-id (+ (var-get estate-counter) u1))
    )
    (asserts! (> estate-value u0) err-invalid-input)
    (map-set estates
      { estate-id: new-estate-id }
      {
        farm-owner: farm-owner,
        advisor: tx-sender,
        estate-value: estate-value,
        status: "in-progress",
        analysis-date: burn-block-height
      }
    )
    (var-set estate-counter new-estate-id)
    (ok new-estate-id)
  )
)

(define-public (create-transition-plan (estate-id uint) (successor principal) (transition-type (string-ascii 50)) (timeline uint))
  (let
    (
      (estate (unwrap! (map-get? estates { estate-id: estate-id }) err-not-found))
      (new-plan-id (+ (var-get plan-counter) u1))
    )
    (asserts! (is-eq (get advisor estate) tx-sender) err-unauthorized)
    (asserts! (> (len transition-type) u0) err-invalid-input)
    (map-set transition-plans
      { estate-id: estate-id, plan-id: new-plan-id }
      {
        successor: successor,
        transition-type: transition-type,
        timeline: timeline,
        approval-status: "pending"
      }
    )
    (var-set plan-counter new-plan-id)
    (ok new-plan-id)
  )
)

(define-public (conduct-mediation (estate-id uint) (participants (list 5 principal)) (notes (string-ascii 200)))
  (let
    (
      (estate (unwrap! (map-get? estates { estate-id: estate-id }) err-not-found))
      (new-session-id (+ (var-get session-counter) u1))
    )
    (asserts! (is-eq (get advisor estate) tx-sender) err-unauthorized)
    (map-set mediation-sessions
      { estate-id: estate-id, session-id: new-session-id }
      {
        participants: participants,
        session-date: burn-block-height,
        resolution-status: "ongoing",
        notes: notes
      }
    )
    (var-set session-counter new-session-id)
    (ok new-session-id)
  )
)

(define-public (coordinate-legal (estate-id uint) (legal-advisor principal) (document-type (string-ascii 50)))
  (let
    (
      (estate (unwrap! (map-get? estates { estate-id: estate-id }) err-not-found))
      (new-coordination-id (+ (var-get coordination-counter) u1))
    )
    (asserts! (is-eq (get advisor estate) tx-sender) err-unauthorized)
    (asserts! (> (len document-type) u0) err-invalid-input)
    (map-set legal-coordination
      { estate-id: estate-id, coordination-id: new-coordination-id }
      {
        legal-advisor: legal-advisor,
        document-type: document-type,
        filing-date: burn-block-height,
        completion-status: false
      }
    )
    (var-set coordination-counter new-coordination-id)
    (ok new-coordination-id)
  )
)

(define-public (update-estate-status (estate-id uint) (new-status (string-ascii 20)))
  (let
    (
      (estate (unwrap! (map-get? estates { estate-id: estate-id }) err-not-found))
    )
    (asserts! (is-eq (get advisor estate) tx-sender) err-unauthorized)
    (map-set estates
      { estate-id: estate-id }
      (merge estate { status: new-status })
    )
    (ok true)
  )
)

(define-read-only (get-estate (estate-id uint))
  (ok (map-get? estates { estate-id: estate-id }))
)

(define-read-only (get-transition-plan (estate-id uint) (plan-id uint))
  (ok (map-get? transition-plans { estate-id: estate-id, plan-id: plan-id }))
)

(define-read-only (get-mediation-session (estate-id uint) (session-id uint))
  (ok (map-get? mediation-sessions { estate-id: estate-id, session-id: session-id }))
)

(define-read-only (get-legal-coordination (estate-id uint) (coordination-id uint))
  (ok (map-get? legal-coordination { estate-id: estate-id, coordination-id: coordination-id }))
)

(define-read-only (get-estate-count)
  (ok (var-get estate-counter))
)

