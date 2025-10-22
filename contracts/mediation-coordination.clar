;; Mediation Coordination Contract
;; Manages trained mediators, conflict resolution cases, healing circles, and accountability processes

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-not-certified (err u105))

;; Data Variables
(define-data-var mediator-count uint u0)
(define-data-var case-count uint u0)
(define-data-var circle-count uint u0)

;; Mediator status types
(define-constant status-pending u0)
(define-constant status-certified u1)
(define-constant status-suspended u2)
(define-constant status-revoked u3)

;; Case status types
(define-constant case-intake u0)
(define-constant case-assigned u1)
(define-constant case-mediation u2)
(define-constant case-healing-circle u3)
(define-constant case-accountability u4)
(define-constant case-completed u5)
(define-constant case-referred u6)

;; Data Maps
(define-map mediators
  principal
  {
    name: (string-ascii 100),
    certification-level: uint,
    status: uint,
    cases-handled: uint,
    specializations: (string-ascii 200),
    registered-at: uint
  }
)

(define-map resolution-cases
  uint
  {
    case-id: uint,
    parties-involved: uint,
    assigned-mediator: (optional principal),
    status: uint,
    case-type: (string-ascii 100),
    trauma-informed: bool,
    victim-supported: bool,
    created-at: uint,
    completed-at: (optional uint),
    outcome-description: (string-ascii 500)
  }
)

(define-map healing-circles
  uint
  {
    circle-id: uint,
    case-id: uint,
    facilitator: principal,
    participants: uint,
    scheduled-time: uint,
    completed: bool,
    outcome-summary: (string-ascii 500)
  }
)

(define-map accountability-plans
  uint
  {
    case-id: uint,
    responsible-party: principal,
    measures: (string-ascii 500),
    compliance-status: uint,
    check-in-frequency: uint,
    created-at: uint
  }
)

(define-map referral-records
  uint
  {
    case-id: uint,
    referral-type: (string-ascii 100),
    referred-to: (string-ascii 200),
    reason: (string-ascii 300),
    referred-at: uint
  }
)

;; Public Functions

;; Register a new mediator
(define-public (register-mediator (name (string-ascii 100)) (specializations (string-ascii 200)))
  (let
    (
      (mediator-principal tx-sender)
    )
    (asserts! (is-none (map-get? mediators mediator-principal)) err-already-exists)
    (map-set mediators mediator-principal
      {
        name: name,
        certification-level: u1,
        status: status-pending,
        cases-handled: u0,
        specializations: specializations,
        registered-at: stacks-block-height
      }
    )
    (ok true)
  )
)

;; Certify a mediator (owner only)
(define-public (certify-mediator (mediator principal) (level uint))
  (let
    (
      (mediator-data (unwrap! (map-get? mediators mediator) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set mediators mediator
      (merge mediator-data { certification-level: level, status: status-certified })
    )
    (ok true)
  )
)

;; Create a new conflict resolution case
(define-public (create-case (parties-count uint) (case-type (string-ascii 100)) (trauma-informed bool))
  (let
    (
      (new-case-id (+ (var-get case-count) u1))
    )
    (map-set resolution-cases new-case-id
      {
        case-id: new-case-id,
        parties-involved: parties-count,
        assigned-mediator: none,
        status: case-intake,
        case-type: case-type,
        trauma-informed: trauma-informed,
        victim-supported: false,
        created-at: stacks-block-height,
        completed-at: none,
        outcome-description: ""
      }
    )
    (var-set case-count new-case-id)
    (ok new-case-id)
  )
)

;; Assign a mediator to a case
(define-public (assign-mediator (case-id uint) (mediator principal))
  (let
    (
      (case-data (unwrap! (map-get? resolution-cases case-id) err-not-found))
      (mediator-data (unwrap! (map-get? mediators mediator) err-not-found))
    )
    (asserts! (is-eq (get status mediator-data) status-certified) err-not-certified)
    (map-set resolution-cases case-id
      (merge case-data { assigned-mediator: (some mediator), status: case-assigned })
    )
    (map-set mediators mediator
      (merge mediator-data { cases-handled: (+ (get cases-handled mediator-data) u1) })
    )
    (ok true)
  )
)

;; Update case status
(define-public (update-case-status (case-id uint) (new-status uint))
  (let
    (
      (case-data (unwrap! (map-get? resolution-cases case-id) err-not-found))
      (assigned-mediator (unwrap! (get assigned-mediator case-data) err-unauthorized))
    )
    (asserts! (or (is-eq tx-sender assigned-mediator) (is-eq tx-sender contract-owner)) err-unauthorized)
    (map-set resolution-cases case-id
      (merge case-data { status: new-status })
    )
    (ok true)
  )
)

;; Schedule a healing circle
(define-public (schedule-healing-circle (case-id uint) (participants-count uint) (scheduled-time uint))
  (let
    (
      (new-circle-id (+ (var-get circle-count) u1))
      (case-data (unwrap! (map-get? resolution-cases case-id) err-not-found))
      (assigned-mediator (unwrap! (get assigned-mediator case-data) err-unauthorized))
    )
    (asserts! (is-eq tx-sender assigned-mediator) err-unauthorized)
    (map-set healing-circles new-circle-id
      {
        circle-id: new-circle-id,
        case-id: case-id,
        facilitator: tx-sender,
        participants: participants-count,
        scheduled-time: scheduled-time,
        completed: false,
        outcome-summary: ""
      }
    )
    (var-set circle-count new-circle-id)
    (map-set resolution-cases case-id
      (merge case-data { status: case-healing-circle })
    )
    (ok new-circle-id)
  )
)

;; Complete a healing circle
(define-public (complete-healing-circle (circle-id uint) (outcome (string-ascii 500)))
  (let
    (
      (circle-data (unwrap! (map-get? healing-circles circle-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get facilitator circle-data)) err-unauthorized)
    (map-set healing-circles circle-id
      (merge circle-data { completed: true, outcome-summary: outcome })
    )
    (ok true)
  )
)

;; Create accountability plan
(define-public (create-accountability-plan (case-id uint) (responsible principal) (measures (string-ascii 500)) (check-in-freq uint))
  (let
    (
      (case-data (unwrap! (map-get? resolution-cases case-id) err-not-found))
      (assigned-mediator (unwrap! (get assigned-mediator case-data) err-unauthorized))
    )
    (asserts! (is-eq tx-sender assigned-mediator) err-unauthorized)
    (map-set accountability-plans case-id
      {
        case-id: case-id,
        responsible-party: responsible,
        measures: measures,
        compliance-status: u0,
        check-in-frequency: check-in-freq,
        created-at: stacks-block-height
      }
    )
    (map-set resolution-cases case-id
      (merge case-data { status: case-accountability })
    )
    (ok true)
  )
)

;; Update accountability compliance
(define-public (update-compliance-status (case-id uint) (new-status uint))
  (let
    (
      (plan-data (unwrap! (map-get? accountability-plans case-id) err-not-found))
      (case-data (unwrap! (map-get? resolution-cases case-id) err-not-found))
      (assigned-mediator (unwrap! (get assigned-mediator case-data) err-unauthorized))
    )
    (asserts! (is-eq tx-sender assigned-mediator) err-unauthorized)
    (map-set accountability-plans case-id
      (merge plan-data { compliance-status: new-status })
    )
    (ok true)
  )
)

;; Create referral to formal justice system or support services
(define-public (create-referral (case-id uint) (referral-type (string-ascii 100)) (referred-to (string-ascii 200)) (reason (string-ascii 300)))
  (let
    (
      (case-data (unwrap! (map-get? resolution-cases case-id) err-not-found))
      (assigned-mediator (unwrap! (get assigned-mediator case-data) err-unauthorized))
    )
    (asserts! (is-eq tx-sender assigned-mediator) err-unauthorized)
    (map-set referral-records case-id
      {
        case-id: case-id,
        referral-type: referral-type,
        referred-to: referred-to,
        reason: reason,
        referred-at: stacks-block-height
      }
    )
    (map-set resolution-cases case-id
      (merge case-data { status: case-referred })
    )
    (ok true)
  )
)

;; Enable victim support for a case
(define-public (enable-victim-support (case-id uint))
  (let
    (
      (case-data (unwrap! (map-get? resolution-cases case-id) err-not-found))
    )
    (map-set resolution-cases case-id
      (merge case-data { victim-supported: true })
    )
    (ok true)
  )
)

;; Complete a case
(define-public (complete-case (case-id uint) (outcome (string-ascii 500)))
  (let
    (
      (case-data (unwrap! (map-get? resolution-cases case-id) err-not-found))
      (assigned-mediator (unwrap! (get assigned-mediator case-data) err-unauthorized))
    )
    (asserts! (is-eq tx-sender assigned-mediator) err-unauthorized)
    (map-set resolution-cases case-id
      (merge case-data 
        { 
          status: case-completed, 
          completed-at: (some stacks-block-height),
          outcome-description: outcome
        }
      )
    )
    (ok true)
  )
)

;; Read-only functions

(define-read-only (get-mediator (mediator principal))
  (ok (map-get? mediators mediator))
)

(define-read-only (get-case (case-id uint))
  (ok (map-get? resolution-cases case-id))
)

(define-read-only (get-healing-circle (circle-id uint))
  (ok (map-get? healing-circles circle-id))
)

(define-read-only (get-accountability-plan (case-id uint))
  (ok (map-get? accountability-plans case-id))
)

(define-read-only (get-referral (case-id uint))
  (ok (map-get? referral-records case-id))
)

(define-read-only (get-mediator-count)
  (ok (var-get mediator-count))
)

(define-read-only (get-case-count)
  (ok (var-get case-count))
)

(define-read-only (get-circle-count)
  (ok (var-get circle-count))
)

;; title: mediation-coordination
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

