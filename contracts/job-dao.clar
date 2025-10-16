;; title: JobChain DAO - Job Matching Contract
;; version: 1.0.0
;; summary: Main contract for job posting, application, and completion management
;; description: Handles the complete lifecycle of jobs including posting, applications, worker selection, and payment escrow

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-JOB-NOT-FOUND (err u101))
(define-constant ERR-JOB-NOT-OPEN (err u102))
(define-constant ERR-ALREADY-APPLIED (err u103))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u104))
(define-constant ERR-JOB-NOT-IN-PROGRESS (err u105))
(define-constant ERR-NOT-SELECTED-WORKER (err u106))
(define-constant ERR-PAYMENT-FAILED (err u107))
(define-constant ERR-INVALID-STATUS (err u108))
(define-constant ERR-APPLICATION-NOT-FOUND (err u109))
(define-constant ERR-DEADLINE-PASSED (err u110))

;; Status constants
(define-constant STATUS-OPEN "open")
(define-constant STATUS-IN-PROGRESS "in-progress")
(define-constant STATUS-COMPLETED "completed")
(define-constant STATUS-DISPUTED "disputed")
(define-constant STATUS-CANCELLED "cancelled")

;; Configuration constants
(define-constant MIN-PAYMENT-AMOUNT u1000000) ;; 1 STX minimum
(define-constant APPLICATION-FEE u10000) ;; 0.01 STX application fee
(define-constant MAX-TITLE-LENGTH u100)
(define-constant MAX-DESCRIPTION-LENGTH u500)
(define-constant MAX-PROPOSAL-LENGTH u300)

;; Data variables
(define-data-var next-job-id uint u1)
(define-data-var next-application-id uint u1)
(define-data-var contract-owner principal tx-sender)
(define-data-var total-jobs-posted uint u0)
(define-data-var total-jobs-completed uint u0)
(define-data-var total-payments-processed uint u0)

;; Job data structure
(define-map jobs uint {
  employer: principal,
  title: (string-ascii 100),
  description: (string-ascii 500),
  payment-amount: uint,
  deadline: uint,
  status: (string-ascii 20),
  selected-worker: (optional principal),
  completion-time: (optional uint),
  creation-time: uint,
  application-count: uint
})

;; Application data structure
(define-map applications uint {
  job-id: uint,
  applicant: principal,
  proposal: (string-ascii 300),
  bid-amount: uint,
  application-time: uint,
  status: (string-ascii 20)
})

;; Job applications tracking
(define-map job-applications { job-id: uint, applicant: principal } bool)

;; Escrow balances
(define-map job-escrow uint uint)

;; User statistics
(define-map user-stats principal {
  jobs-posted: uint,
  jobs-completed-as-employer: uint,
  jobs-completed-as-worker: uint,
  total-earned: uint,
  total-spent: uint
})

;; Public function: Post a new job
(define-public (post-job (title (string-ascii 100)) (description (string-ascii 500)) (payment-amount uint) (deadline uint))
  (let (
    (job-id (var-get next-job-id))
    (current-time stacks-block-height)
  )
    (asserts! (>= payment-amount MIN-PAYMENT-AMOUNT) ERR-INSUFFICIENT-PAYMENT)
    (asserts! (> deadline current-time) ERR-DEADLINE-PASSED)
    (asserts! (<= (len title) MAX-TITLE-LENGTH) ERR-INVALID-STATUS)
    (asserts! (<= (len description) MAX-DESCRIPTION-LENGTH) ERR-INVALID-STATUS)
    
    ;; Transfer payment to escrow
    (try! (stx-transfer? payment-amount tx-sender (as-contract tx-sender)))
    
    ;; Create job record
    (map-set jobs job-id {
      employer: tx-sender,
      title: title,
      description: description,
      payment-amount: payment-amount,
      deadline: deadline,
      status: STATUS-OPEN,
      selected-worker: none,
      completion-time: none,
      creation-time: current-time,
      application-count: u0
    })
    
    ;; Set escrow balance
    (map-set job-escrow job-id payment-amount)
    
    ;; Update user statistics
    (update-user-job-stats tx-sender u1 u0 u0 u0 payment-amount)
    
    ;; Update global counters
    (var-set next-job-id (+ job-id u1))
    (var-set total-jobs-posted (+ (var-get total-jobs-posted) u1))
    
    (ok job-id)
  )
)

;; Public function: Apply to a job
(define-public (apply-to-job (job-id uint) (proposal (string-ascii 300)) (bid-amount uint))
  (let (
    (job (unwrap! (map-get? jobs job-id) ERR-JOB-NOT-FOUND))
    (application-id (var-get next-application-id))
    (current-time stacks-block-height)
    (application-key { job-id: job-id, applicant: tx-sender })
  )
    ;; Validate job status and deadline
    (asserts! (is-eq (get status job) STATUS-OPEN) ERR-JOB-NOT-OPEN)
    (asserts! (< current-time (get deadline job)) ERR-DEADLINE-PASSED)
    (asserts! (is-none (map-get? job-applications application-key)) ERR-ALREADY-APPLIED)
    (asserts! (<= (len proposal) MAX-PROPOSAL-LENGTH) ERR-INVALID-STATUS)
    (asserts! (<= bid-amount (get payment-amount job)) ERR-INSUFFICIENT-PAYMENT)
    
    ;; Charge application fee
    (try! (stx-transfer? APPLICATION-FEE tx-sender (var-get contract-owner)))
    
    ;; Create application record
    (map-set applications application-id {
      job-id: job-id,
      applicant: tx-sender,
      proposal: proposal,
      bid-amount: bid-amount,
      application-time: current-time,
      status: "pending"
    })
    
    ;; Mark user as applied
    (map-set job-applications application-key true)
    
    ;; Update job application count
    (map-set jobs job-id (merge job { application-count: (+ (get application-count job) u1) }))
    
    ;; Update counter
    (var-set next-application-id (+ application-id u1))
    
    (ok application-id)
  )
)

;; Public function: Select worker for job
(define-public (select-worker (job-id uint) (worker-address principal))
  (let (
    (job (unwrap! (map-get? jobs job-id) ERR-JOB-NOT-FOUND))
    (current-time stacks-block-height)
  )
    ;; Only employer can select worker
    (asserts! (is-eq tx-sender (get employer job)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status job) STATUS-OPEN) ERR-JOB-NOT-OPEN)
    (asserts! (< current-time (get deadline job)) ERR-DEADLINE-PASSED)
    
    ;; Verify worker applied to this job
    (asserts! (is-some (map-get? job-applications { job-id: job-id, applicant: worker-address })) ERR-APPLICATION-NOT-FOUND)
    
    ;; Update job status
    (map-set jobs job-id (merge job {
      status: STATUS-IN-PROGRESS,
      selected-worker: (some worker-address)
    }))
    
    (ok true)
  )
)

;; Public function: Complete job and release payment
(define-public (complete-job (job-id uint))
  (let (
    (job (unwrap! (map-get? jobs job-id) ERR-JOB-NOT-FOUND))
    (escrow-amount (unwrap! (map-get? job-escrow job-id) ERR-PAYMENT-FAILED))
    (worker (unwrap! (get selected-worker job) ERR-NOT-SELECTED-WORKER))
    (current-time stacks-block-height)
  )
    ;; Only employer can complete job
    (asserts! (is-eq tx-sender (get employer job)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status job) STATUS-IN-PROGRESS) ERR-JOB-NOT-IN-PROGRESS)
    
    ;; Release payment to worker
    (try! (as-contract (stx-transfer? escrow-amount tx-sender worker)))
    
    ;; Update job status
    (map-set jobs job-id (merge job {
      status: STATUS-COMPLETED,
      completion-time: (some current-time)
    }))
    
    ;; Clear escrow
    (map-delete job-escrow job-id)
    
    ;; Update statistics
    (update-user-job-stats (get employer job) u0 u1 u0 u0 u0)
    (update-user-job-stats worker u0 u0 u1 escrow-amount u0)
    
    ;; Update global counters
    (var-set total-jobs-completed (+ (var-get total-jobs-completed) u1))
    (var-set total-payments-processed (+ (var-get total-payments-processed) escrow-amount))
    
    (ok true)
  )
)

;; Public function: Cancel job (refund employer)
(define-public (cancel-job (job-id uint))
  (let (
    (job (unwrap! (map-get? jobs job-id) ERR-JOB-NOT-FOUND))
    (escrow-amount (unwrap! (map-get? job-escrow job-id) ERR-PAYMENT-FAILED))
  )
    ;; Only employer can cancel job
    (asserts! (is-eq tx-sender (get employer job)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status job) STATUS-OPEN) ERR-JOB-NOT-OPEN)
    
    ;; Refund payment to employer
    (try! (as-contract (stx-transfer? escrow-amount tx-sender (get employer job))))
    
    ;; Update job status
    (map-set jobs job-id (merge job { status: STATUS-CANCELLED }))
    
    ;; Clear escrow
    (map-delete job-escrow job-id)
    
    (ok true)
  )
)

;; Read-only function: Get job details
(define-read-only (get-job (job-id uint))
  (map-get? jobs job-id)
)

;; Read-only function: Get application details
(define-read-only (get-application (application-id uint))
  (map-get? applications application-id)
)

;; Read-only function: Check if user applied to job
(define-read-only (has-applied (job-id uint) (user principal))
  (is-some (map-get? job-applications { job-id: job-id, applicant: user }))
)

;; Read-only function: Get escrow amount for job
(define-read-only (get-job-escrow (job-id uint))
  (map-get? job-escrow job-id)
)

;; Read-only function: Get user statistics
(define-read-only (get-user-stats (user principal))
  (default-to {
    jobs-posted: u0,
    jobs-completed-as-employer: u0,
    jobs-completed-as-worker: u0,
    total-earned: u0,
    total-spent: u0
  } (map-get? user-stats user))
)

;; Read-only function: Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-jobs-posted: (var-get total-jobs-posted),
    total-jobs-completed: (var-get total-jobs-completed),
    total-payments-processed: (var-get total-payments-processed),
    next-job-id: (var-get next-job-id),
    next-application-id: (var-get next-application-id)
  }
)

;; Read-only function: Get next job ID for pagination
(define-read-only (get-next-job-id)
  (var-get next-job-id)
)

;; Private function: Update user statistics
(define-private (update-user-job-stats (user principal) (jobs-posted-delta uint) (jobs-completed-employer-delta uint) (jobs-completed-worker-delta uint) (earned-delta uint) (spent-delta uint))
  (let (
    (current-stats (get-user-stats user))
  )
    (map-set user-stats user {
      jobs-posted: (+ (get jobs-posted current-stats) jobs-posted-delta),
      jobs-completed-as-employer: (+ (get jobs-completed-as-employer current-stats) jobs-completed-employer-delta),
      jobs-completed-as-worker: (+ (get jobs-completed-as-worker current-stats) jobs-completed-worker-delta),
      total-earned: (+ (get total-earned current-stats) earned-delta),
      total-spent: (+ (get total-spent current-stats) spent-delta)
    })
  )
)
