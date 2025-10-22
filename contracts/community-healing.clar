;; Community Healing Contract
;; Manages healing initiatives, prevention programs, education, and policy advocacy

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-unauthorized (err u202))
(define-constant err-already-exists (err u203))
(define-constant err-invalid-status (err u204))
(define-constant err-insufficient-funds (err u205))

;; Data Variables
(define-data-var initiative-count uint u0)
(define-data-var program-count uint u0)
(define-data-var participant-count uint u0)
(define-data-var policy-count uint u0)

;; Initiative status types
(define-constant initiative-planned u0)
(define-constant initiative-active u1)
(define-constant initiative-completed u2)
(define-constant initiative-suspended u3)

;; Program types
(define-constant program-education u0)
(define-constant program-training u1)
(define-constant program-prevention u2)
(define-constant program-support u3)

;; Data Maps
(define-map healing-initiatives
  uint
  {
    initiative-id: uint,
    name: (string-ascii 200),
    description: (string-ascii 500),
    coordinator: principal,
    status: uint,
    participants: uint,
    budget-allocated: uint,
    budget-spent: uint,
    started-at: uint,
    completed-at: (optional uint),
    impact-metrics: (string-ascii 300)
  }
)

(define-map education-programs
  uint
  {
    program-id: uint,
    program-type: uint,
    name: (string-ascii 200),
    curriculum: (string-ascii 500),
    facilitator: principal,
    duration-weeks: uint,
    enrolled-count: uint,
    completion-rate: uint,
    launched-at: uint,
    active: bool
  }
)

(define-map participant-records
  { participant: principal, program-id: uint }
  {
    enrolled-at: uint,
    completed: bool,
    attendance-rate: uint,
    feedback-score: uint,
    follow-up-needed: bool
  }
)

(define-map follow-up-support
  { participant: principal }
  {
    participant: principal,
    support-type: (string-ascii 200),
    sessions-attended: uint,
    last-session: uint,
    progress-notes: (string-ascii 500),
    active: bool
  }
)

(define-map policy-advocacy
  uint
  {
    policy-id: uint,
    title: (string-ascii 200),
    description: (string-ascii 500),
    advocated-by: principal,
    jurisdiction: (string-ascii 100),
    status: (string-ascii 100),
    supporters: uint,
    submitted-at: uint,
    outcome: (string-ascii 300)
  }
)

(define-map community-metrics
  uint
  {
    period: uint,
    conflicts-prevented: uint,
    participants-served: uint,
    programs-completed: uint,
    community-satisfaction: uint,
    recidivism-rate: uint,
    recorded-at: uint
  }
)

(define-map resource-allocation
  uint
  {
    initiative-id: uint,
    resource-type: (string-ascii 100),
    amount: uint,
    allocated-by: principal,
    allocated-at: uint,
    purpose: (string-ascii 300)
  }
)

;; Public Functions

;; Launch a new healing initiative
(define-public (launch-initiative (name (string-ascii 200)) (description (string-ascii 500)) (budget uint))
  (let
    (
      (new-initiative-id (+ (var-get initiative-count) u1))
    )
    (map-set healing-initiatives new-initiative-id
      {
        initiative-id: new-initiative-id,
        name: name,
        description: description,
        coordinator: tx-sender,
        status: initiative-planned,
        participants: u0,
        budget-allocated: budget,
        budget-spent: u0,
        started-at: stacks-block-height,
        completed-at: none,
        impact-metrics: ""
      }
    )
    (var-set initiative-count new-initiative-id)
    (ok new-initiative-id)
  )
)

;; Update initiative status
(define-public (update-initiative-status (initiative-id uint) (new-status uint))
  (let
    (
      (initiative-data (unwrap! (map-get? healing-initiatives initiative-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get coordinator initiative-data)) err-unauthorized)
    (map-set healing-initiatives initiative-id
      (merge initiative-data { status: new-status })
    )
    (ok true)
  )
)

;; Create an education program
(define-public (create-program (program-type uint) (name (string-ascii 200)) (curriculum (string-ascii 500)) (duration uint))
  (let
    (
      (new-program-id (+ (var-get program-count) u1))
    )
    (map-set education-programs new-program-id
      {
        program-id: new-program-id,
        program-type: program-type,
        name: name,
        curriculum: curriculum,
        facilitator: tx-sender,
        duration-weeks: duration,
        enrolled-count: u0,
        completion-rate: u0,
        launched-at: stacks-block-height,
        active: true
      }
    )
    (var-set program-count new-program-id)
    (ok new-program-id)
  )
)

;; Enroll participant in program
(define-public (enroll-participant (program-id uint))
  (let
    (
      (program-data (unwrap! (map-get? education-programs program-id) err-not-found))
      (participant tx-sender)
    )
    (asserts! (get active program-data) err-invalid-status)
    (asserts! (is-none (map-get? participant-records { participant: participant, program-id: program-id })) err-already-exists)
    (map-set participant-records { participant: participant, program-id: program-id }
      {
        enrolled-at: stacks-block-height,
        completed: false,
        attendance-rate: u0,
        feedback-score: u0,
        follow-up-needed: false
      }
    )
    (map-set education-programs program-id
      (merge program-data { enrolled-count: (+ (get enrolled-count program-data) u1) })
    )
    (var-set participant-count (+ (var-get participant-count) u1))
    (ok true)
  )
)

;; Complete program participation
(define-public (complete-program (program-id uint) (participant principal) (attendance uint) (feedback uint))
  (let
    (
      (program-data (unwrap! (map-get? education-programs program-id) err-not-found))
      (record-key { participant: participant, program-id: program-id })
      (participant-data (unwrap! (map-get? participant-records record-key) err-not-found))
    )
    (asserts! (is-eq tx-sender (get facilitator program-data)) err-unauthorized)
    (map-set participant-records record-key
      (merge participant-data 
        { 
          completed: true, 
          attendance-rate: attendance,
          feedback-score: feedback
        }
      )
    )
    (ok true)
  )
)

;; Flag participant for follow-up support
(define-public (flag-for-follow-up (program-id uint) (participant principal))
  (let
    (
      (program-data (unwrap! (map-get? education-programs program-id) err-not-found))
      (record-key { participant: participant, program-id: program-id })
      (participant-data (unwrap! (map-get? participant-records record-key) err-not-found))
    )
    (asserts! (is-eq tx-sender (get facilitator program-data)) err-unauthorized)
    (map-set participant-records record-key
      (merge participant-data { follow-up-needed: true })
    )
    (ok true)
  )
)

;; Provide follow-up support session
(define-public (provide-follow-up (participant principal) (support-type (string-ascii 200)) (notes (string-ascii 500)))
  (let
    (
      (existing-support (map-get? follow-up-support { participant: participant }))
    )
    (match existing-support
      support-data
      (map-set follow-up-support { participant: participant }
        (merge support-data 
          { 
            sessions-attended: (+ (get sessions-attended support-data) u1),
            last-session: stacks-block-height,
            progress-notes: notes
          }
        )
      )
      (map-set follow-up-support { participant: participant }
        {
          participant: participant,
          support-type: support-type,
          sessions-attended: u1,
          last-session: stacks-block-height,
          progress-notes: notes,
          active: true
        }
      )
    )
    (ok true)
  )
)

;; Submit policy advocacy proposal
(define-public (submit-policy-proposal (title (string-ascii 200)) (description (string-ascii 500)) (jurisdiction (string-ascii 100)))
  (let
    (
      (new-policy-id (+ (var-get policy-count) u1))
    )
    (map-set policy-advocacy new-policy-id
      {
        policy-id: new-policy-id,
        title: title,
        description: description,
        advocated-by: tx-sender,
        jurisdiction: jurisdiction,
        status: "proposed",
        supporters: u0,
        submitted-at: stacks-block-height,
        outcome: ""
      }
    )
    (var-set policy-count new-policy-id)
    (ok new-policy-id)
  )
)

;; Support a policy proposal
(define-public (support-policy (policy-id uint))
  (let
    (
      (policy-data (unwrap! (map-get? policy-advocacy policy-id) err-not-found))
    )
    (map-set policy-advocacy policy-id
      (merge policy-data { supporters: (+ (get supporters policy-data) u1) })
    )
    (ok true)
  )
)

;; Update policy status and outcome
(define-public (update-policy-outcome (policy-id uint) (new-status (string-ascii 100)) (outcome (string-ascii 300)))
  (let
    (
      (policy-data (unwrap! (map-get? policy-advocacy policy-id) err-not-found))
    )
    (asserts! (or (is-eq tx-sender (get advocated-by policy-data)) (is-eq tx-sender contract-owner)) err-unauthorized)
    (map-set policy-advocacy policy-id
      (merge policy-data { status: new-status, outcome: outcome })
    )
    (ok true)
  )
)

;; Record community impact metrics
(define-public (record-metrics (period uint) (conflicts-prevented uint) (participants-served uint) (programs-completed uint) (satisfaction uint) (recidivism uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set community-metrics period
      {
        period: period,
        conflicts-prevented: conflicts-prevented,
        participants-served: participants-served,
        programs-completed: programs-completed,
        community-satisfaction: satisfaction,
        recidivism-rate: recidivism,
        recorded-at: stacks-block-height
      }
    )
    (ok true)
  )
)

;; Allocate resources to initiative
(define-public (allocate-resources (initiative-id uint) (resource-type (string-ascii 100)) (amount uint) (purpose (string-ascii 300)))
  (let
    (
      (initiative-data (unwrap! (map-get? healing-initiatives initiative-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set resource-allocation initiative-id
      {
        initiative-id: initiative-id,
        resource-type: resource-type,
        amount: amount,
        allocated-by: tx-sender,
        allocated-at: stacks-block-height,
        purpose: purpose
      }
    )
    (ok true)
  )
)

;; Track initiative spending
(define-public (track-spending (initiative-id uint) (amount uint))
  (let
    (
      (initiative-data (unwrap! (map-get? healing-initiatives initiative-id) err-not-found))
      (new-spent (+ (get budget-spent initiative-data) amount))
    )
    (asserts! (is-eq tx-sender (get coordinator initiative-data)) err-unauthorized)
    (asserts! (<= new-spent (get budget-allocated initiative-data)) err-insufficient-funds)
    (map-set healing-initiatives initiative-id
      (merge initiative-data { budget-spent: new-spent })
    )
    (ok true)
  )
)

;; Complete initiative with impact report
(define-public (complete-initiative (initiative-id uint) (impact-metrics (string-ascii 300)))
  (let
    (
      (initiative-data (unwrap! (map-get? healing-initiatives initiative-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get coordinator initiative-data)) err-unauthorized)
    (map-set healing-initiatives initiative-id
      (merge initiative-data 
        { 
          status: initiative-completed,
          completed-at: (some stacks-block-height),
          impact-metrics: impact-metrics
        }
      )
    )
    (ok true)
  )
)

;; Deactivate a program
(define-public (deactivate-program (program-id uint))
  (let
    (
      (program-data (unwrap! (map-get? education-programs program-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get facilitator program-data)) err-unauthorized)
    (map-set education-programs program-id
      (merge program-data { active: false })
    )
    (ok true)
  )
)

;; Read-only functions

(define-read-only (get-initiative (initiative-id uint))
  (ok (map-get? healing-initiatives initiative-id))
)

(define-read-only (get-program (program-id uint))
  (ok (map-get? education-programs program-id))
)

(define-read-only (get-participant-record (participant principal) (program-id uint))
  (ok (map-get? participant-records { participant: participant, program-id: program-id }))
)

(define-read-only (get-follow-up-support (participant principal))
  (ok (map-get? follow-up-support { participant: participant }))
)

(define-read-only (get-policy (policy-id uint))
  (ok (map-get? policy-advocacy policy-id))
)

(define-read-only (get-metrics (period uint))
  (ok (map-get? community-metrics period))
)

(define-read-only (get-resource-allocation (initiative-id uint))
  (ok (map-get? resource-allocation initiative-id))
)

(define-read-only (get-initiative-count)
  (ok (var-get initiative-count))
)

(define-read-only (get-program-count)
  (ok (var-get program-count))
)

(define-read-only (get-participant-count)
  (ok (var-get participant-count))
)

(define-read-only (get-policy-count)
  (ok (var-get policy-count))
)

;; title: community-healing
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

