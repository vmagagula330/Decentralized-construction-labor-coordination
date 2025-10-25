;; Labor Scheduling Optimizer Contract
;; Tracks available workers, matches to project needs, manages scheduling,
;; coordinates safety training, processes payroll, and manages compliance

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-not-found (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-data (err u104))
(define-constant err-not-available (err u105))
(define-constant err-training-expired (err u106))
(define-constant err-shift-conflict (err u107))

;; Data Variables
(define-data-var worker-counter uint u0)
(define-data-var project-counter uint u0)
(define-data-var shift-counter uint u0)
(define-data-var training-counter uint u0)

;; Data Maps
(define-map workers
  { worker-id: uint }
  {
    worker-address: principal,
    name: (string-ascii 100),
    skills: (list 10 (string-ascii 50)),
    hourly-rate: uint,
    availability-status: (string-ascii 20),
    total-hours-worked: uint,
    total-earnings: uint,
    safety-certified: bool,
    certification-expiry: uint,
    registered-at: uint
  }
)

(define-map projects
  { project-id: uint }
  {
    contractor: principal,
    project-name: (string-ascii 100),
    location: (string-ascii 100),
    required-skills: (list 10 (string-ascii 50)),
    workers-needed: uint,
    workers-assigned: uint,
    hourly-budget: uint,
    start-date: uint,
    end-date: uint,
    status: (string-ascii 20)
  }
)

(define-map shifts
  { shift-id: uint }
  {
    project-id: uint,
    worker-id: uint,
    start-time: uint,
    end-time: uint,
    hours-worked: uint,
    hourly-rate: uint,
    total-payment: uint,
    status: (string-ascii 20),
    paid: bool
  }
)

(define-map safety-trainings
  { training-id: uint }
  {
    worker-id: uint,
    training-type: (string-ascii 50),
    completed-at: uint,
    expiry-date: uint,
    certified-by: principal,
    valid: bool
  }
)

(define-map worker-assignments
  { project-id: uint, worker-id: uint }
  {
    assigned-at: uint,
    active: bool,
    total-hours: uint
  }
)

;; Private Functions
(define-private (is-contract-owner)
  (is-eq tx-sender contract-owner)
)

;; Public Functions
(define-public (register-worker
  (name (string-ascii 100))
  (skills (list 10 (string-ascii 50)))
  (hourly-rate uint)
)
  (let
    (
      (worker-id (+ (var-get worker-counter) u1))
    )
    (asserts! (> hourly-rate u0) err-invalid-data)
    
    (map-set workers
      { worker-id: worker-id }
      {
        worker-address: tx-sender,
        name: name,
        skills: skills,
        hourly-rate: hourly-rate,
        availability-status: "available",
        total-hours-worked: u0,
        total-earnings: u0,
        safety-certified: false,
        certification-expiry: u0,
        registered-at: block-height
      }
    )
    
    (var-set worker-counter worker-id)
    (ok worker-id)
  )
)

(define-public (register-project
  (project-name (string-ascii 100))
  (location (string-ascii 100))
  (required-skills (list 10 (string-ascii 50)))
  (workers-needed uint)
  (hourly-budget uint)
  (start-date uint)
  (end-date uint)
)
  (let
    (
      (project-id (+ (var-get project-counter) u1))
    )
    (asserts! (> workers-needed u0) err-invalid-data)
    (asserts! (> hourly-budget u0) err-invalid-data)
    (asserts! (< start-date end-date) err-invalid-data)
    
    (map-set projects
      { project-id: project-id }
      {
        contractor: tx-sender,
        project-name: project-name,
        location: location,
        required-skills: required-skills,
        workers-needed: workers-needed,
        workers-assigned: u0,
        hourly-budget: hourly-budget,
        start-date: start-date,
        end-date: end-date,
        status: "open"
      }
    )
    
    (var-set project-counter project-id)
    (ok project-id)
  )
)

(define-public (assign-worker (project-id uint) (worker-id uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (worker (unwrap! (map-get? workers { worker-id: worker-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get contractor project)) err-not-authorized)
    (asserts! (is-eq (get availability-status worker) "available") err-not-available)
    (asserts! (< (get workers-assigned project) (get workers-needed project)) err-invalid-data)
    
    (map-set worker-assignments
      { project-id: project-id, worker-id: worker-id }
      {
        assigned-at: block-height,
        active: true,
        total-hours: u0
      }
    )
    
    (map-set workers
      { worker-id: worker-id }
      (merge worker { availability-status: "assigned" })
    )
    
    (map-set projects
      { project-id: project-id }
      (merge project {
        workers-assigned: (+ (get workers-assigned project) u1)
      })
    )
    
    (ok true)
  )
)

(define-public (record-shift
  (project-id uint)
  (worker-id uint)
  (start-time uint)
  (end-time uint)
  (hours-worked uint)
)
  (let
    (
      (shift-id (+ (var-get shift-counter) u1))
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (worker (unwrap! (map-get? workers { worker-id: worker-id }) err-not-found))
      (assignment (unwrap! (map-get? worker-assignments { project-id: project-id, worker-id: worker-id }) err-not-found))
      (total-payment (* hours-worked (get hourly-rate worker)))
    )
    (asserts! (get active assignment) err-not-authorized)
    (asserts! (< start-time end-time) err-invalid-data)
    (asserts! (> hours-worked u0) err-invalid-data)
    
    (map-set shifts
      { shift-id: shift-id }
      {
        project-id: project-id,
        worker-id: worker-id,
        start-time: start-time,
        end-time: end-time,
        hours-worked: hours-worked,
        hourly-rate: (get hourly-rate worker),
        total-payment: total-payment,
        status: "completed",
        paid: false
      }
    )
    
    (map-set worker-assignments
      { project-id: project-id, worker-id: worker-id }
      (merge assignment {
        total-hours: (+ (get total-hours assignment) hours-worked)
      })
    )
    
    (var-set shift-counter shift-id)
    (ok shift-id)
  )
)

(define-public (process-payroll (shift-id uint))
  (let
    (
      (shift (unwrap! (map-get? shifts { shift-id: shift-id }) err-not-found))
      (worker (unwrap! (map-get? workers { worker-id: (get worker-id shift) }) err-not-found))
      (project (unwrap! (map-get? projects { project-id: (get project-id shift) }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get contractor project)) err-not-authorized)
    (asserts! (not (get paid shift)) err-already-exists)
    
    (map-set shifts
      { shift-id: shift-id }
      (merge shift { paid: true })
    )
    
    (map-set workers
      { worker-id: (get worker-id shift) }
      (merge worker {
        total-hours-worked: (+ (get total-hours-worked worker) (get hours-worked shift)),
        total-earnings: (+ (get total-earnings worker) (get total-payment shift))
      })
    )
    
    (ok (get total-payment shift))
  )
)

(define-public (certify-safety-training
  (worker-id uint)
  (training-type (string-ascii 50))
  (expiry-date uint)
)
  (let
    (
      (training-id (+ (var-get training-counter) u1))
      (worker (unwrap! (map-get? workers { worker-id: worker-id }) err-not-found))
    )
    (asserts! (> expiry-date block-height) err-training-expired)
    
    (map-set safety-trainings
      { training-id: training-id }
      {
        worker-id: worker-id,
        training-type: training-type,
        completed-at: block-height,
        expiry-date: expiry-date,
        certified-by: tx-sender,
        valid: true
      }
    )
    
    (map-set workers
      { worker-id: worker-id }
      (merge worker {
        safety-certified: true,
        certification-expiry: expiry-date
      })
    )
    
    (var-set training-counter training-id)
    (ok training-id)
  )
)

(define-public (update-availability (worker-id uint) (status (string-ascii 20)))
  (let
    (
      (worker (unwrap! (map-get? workers { worker-id: worker-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get worker-address worker)) err-not-authorized)
    
    (ok (map-set workers
      { worker-id: worker-id }
      (merge worker { availability-status: status })
    ))
  )
)

;; Read-only Functions
(define-read-only (get-worker-details (worker-id uint))
  (map-get? workers { worker-id: worker-id })
)

(define-read-only (get-project-details (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-shift-details (shift-id uint))
  (map-get? shifts { shift-id: shift-id })
)

(define-read-only (get-training-record (training-id uint))
  (map-get? safety-trainings { training-id: training-id })
)

(define-read-only (get-assignment (project-id uint) (worker-id uint))
  (map-get? worker-assignments { project-id: project-id, worker-id: worker-id })
)

(define-read-only (get-counters)
  (ok {
    workers: (var-get worker-counter),
    projects: (var-get project-counter),
    shifts: (var-get shift-counter),
    trainings: (var-get training-counter)
  })
)


;; title: labor-scheduling-optimizer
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

