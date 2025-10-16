;; title: JobChain DAO - Reputation System Contract
;; version: 1.0.0
;; summary: Comprehensive reputation tracking and verification system
;; description: Manages user reputation scores, ratings, verification status, and trust metrics for the JobChain DAO

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-USER-NOT-FOUND (err u201))
(define-constant ERR-INVALID-RATING (err u202))
(define-constant ERR-ALREADY-RATED (err u203))
(define-constant ERR-INSUFFICIENT-REPUTATION (err u204))
(define-constant ERR-VERIFICATION-FAILED (err u205))
(define-constant ERR-INVALID-SCORE (err u206))
(define-constant ERR-RATING-NOT-FOUND (err u207))
(define-constant ERR-SELF-RATING-NOT-ALLOWED (err u208))
(define-constant ERR-VERIFICATION-EXISTS (err u209))

;; Rating constants
(define-constant MIN-RATING u1)
(define-constant MAX-RATING u5)
(define-constant BASE-REPUTATION-SCORE u100)
(define-constant COMPLETION-BONUS u10)
(define-constant DISPUTE-PENALTY u20)
(define-constant VERIFICATION-BONUS u50)
(define-constant EXCELLENT-RATING-BONUS u5)
(define-constant POOR-RATING-PENALTY u5)

;; Verification requirements
(define-constant MIN-REPUTATION-FOR-HIGH_VALUE_JOBS u150)
(define-constant VERIFICATION-FEE u50000) ;; 0.05 STX
(define-constant MIN-JOBS_FOR_VERIFICATION u5)

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var next-rating-id uint u1)
(define-data-var total-users uint u0)
(define-data-var total-ratings uint u0)
(define-data-var total-verified-users uint u0)
(define-data-var verification-enabled bool true)

;; User reputation data structure
(define-map user-reputation principal {
  reputation-score: uint,
  total-jobs-completed: uint,
  total-jobs-as-employer: uint,
  total-jobs-as-worker: uint,
  average-rating: uint, ;; Multiplied by 100 for precision (e.g., 450 = 4.50 stars)
  total-ratings-received: uint,
  total-earnings: uint,
  total-spent: uint,
  is-verified: bool,
  verification-date: (optional uint),
  join-date: uint,
  last-activity: uint,
  dispute-count: uint,
  excellence-count: uint ;; Count of 5-star ratings
})

;; Individual ratings given by users
(define-map ratings uint {
  rating-id: uint,
  rater: principal,
  rated-user: principal,
  rating: uint,
  comment: (string-ascii 200),
  job-id: uint,
  rating-date: uint,
  rating-type: (string-ascii 20) ;; "employer" or "worker"
})

;; Track who rated whom to prevent duplicate ratings
(define-map user-ratings { rater: principal, rated: principal, job-id: uint } uint)

;; Verification requests and status
(define-map verification-requests principal {
  request-date: uint,
  status: (string-ascii 20), ;; "pending", "approved", "rejected"
  reviewer: (optional principal),
  review-date: (optional uint),
  verification-data: (string-ascii 300)
})

;; User badges and achievements
(define-map user-badges principal {
  reliable-worker: bool,
  trusted-employer: bool,
  top-rated: bool,
  veteran: bool,
  dispute-free: bool,
  high-earner: bool
})

;; Reputation milestones tracking
(define-map reputation-milestones principal {
  reached-200: bool,
  reached-500: bool,
  reached-1000: bool,
  first-verification: bool,
  first-hundred-jobs: bool
})

;; Public function: Initialize user reputation
(define-public (initialize-user-reputation)
  (let (
    (current-time stacks-block-height)
    (existing-user (map-get? user-reputation tx-sender))
  )
    (asserts! (is-none existing-user) ERR-NOT-AUTHORIZED)
    
    ;; Create initial reputation record
    (map-set user-reputation tx-sender {
      reputation-score: BASE-REPUTATION-SCORE,
      total-jobs-completed: u0,
      total-jobs-as-employer: u0,
      total-jobs-as-worker: u0,
      average-rating: u0,
      total-ratings-received: u0,
      total-earnings: u0,
      total-spent: u0,
      is-verified: false,
      verification-date: none,
      join-date: current-time,
      last-activity: current-time,
      dispute-count: u0,
      excellence-count: u0
    })
    
    ;; Initialize badges
    (map-set user-badges tx-sender {
      reliable-worker: false,
      trusted-employer: false,
      top-rated: false,
      veteran: false,
      dispute-free: false,
      high-earner: false
    })
    
    ;; Initialize milestones
    (map-set reputation-milestones tx-sender {
      reached-200: false,
      reached-500: false,
      reached-1000: false,
      first-verification: false,
      first-hundred-jobs: false
    })
    
    ;; Update global counter
    (var-set total-users (+ (var-get total-users) u1))
    
    (ok true)
  )
)

;; Public function: Submit job completion rating
(define-public (rate-user (rated-user principal) (rating uint) (comment (string-ascii 200)) (job-id uint) (rating-type (string-ascii 20)))
  (let (
    (rating-id (var-get next-rating-id))
    (current-time stacks-block-height)
    (rating-key { rater: tx-sender, rated: rated-user, job-id: job-id })
    (user-rep (unwrap! (map-get? user-reputation rated-user) ERR-USER-NOT-FOUND))
  )
    ;; Validate inputs
    (asserts! (not (is-eq tx-sender rated-user)) ERR-SELF-RATING-NOT-ALLOWED)
    (asserts! (and (>= rating MIN-RATING) (<= rating MAX-RATING)) ERR-INVALID-RATING)
    (asserts! (is-none (map-get? user-ratings rating-key)) ERR-ALREADY-RATED)
    (asserts! (or (is-eq rating-type "employer") (is-eq rating-type "worker")) ERR-INVALID-RATING)
    
    ;; Ensure rater has reputation initialized
    (unwrap! (map-get? user-reputation tx-sender) ERR-USER-NOT-FOUND)
    
    ;; Create rating record
    (map-set ratings rating-id {
      rating-id: rating-id,
      rater: tx-sender,
      rated-user: rated-user,
      rating: rating,
      comment: comment,
      job-id: job-id,
      rating-date: current-time,
      rating-type: rating-type
    })
    
    ;; Mark rating as given
    (map-set user-ratings rating-key rating-id)
    
    ;; Update user reputation
    (try! (update-user-reputation-score rated-user rating))
    
    ;; Update counters
    (var-set next-rating-id (+ rating-id u1))
    (var-set total-ratings (+ (var-get total-ratings) u1))
    
    (ok rating-id)
  )
)

;; Public function: Update job completion statistics
(define-public (update-job-completion (user principal) (job-type (string-ascii 20)) (earnings uint) (spending uint))
  (let (
    (user-rep (unwrap! (map-get? user-reputation user) ERR-USER-NOT-FOUND))
    (current-time stacks-block-height)
  )
    ;; Only contract owner can update job completion stats
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    
    ;; Update reputation record
    (map-set user-reputation user (merge user-rep {
      total-jobs-completed: (+ (get total-jobs-completed user-rep) u1),
      total-jobs-as-employer: (if (is-eq job-type "employer") (+ (get total-jobs-as-employer user-rep) u1) (get total-jobs-as-employer user-rep)),
      total-jobs-as-worker: (if (is-eq job-type "worker") (+ (get total-jobs-as-worker user-rep) u1) (get total-jobs-as-worker user-rep)),
      total-earnings: (+ (get total-earnings user-rep) earnings),
      total-spent: (+ (get total-spent user-rep) spending),
      last-activity: current-time,
      reputation-score: (+ (get reputation-score user-rep) COMPLETION-BONUS)
    }))
    
    ;; Update badges and milestones
    (try! (update-user-badges user))
    (try! (check-reputation-milestones user))
    
    (ok true)
  )
)

;; Public function: Request verification
(define-public (request-verification (verification-data (string-ascii 300)))
  (let (
    (current-time stacks-block-height)
    (user-rep (unwrap! (map-get? user-reputation tx-sender) ERR-USER-NOT-FOUND))
    (existing-request (map-get? verification-requests tx-sender))
  )
    ;; Check if verification is enabled
    (asserts! (var-get verification-enabled) ERR-VERIFICATION-FAILED)
    
    ;; Check minimum job requirement
    (asserts! (>= (get total-jobs-completed user-rep) MIN-JOBS_FOR_VERIFICATION) ERR-INSUFFICIENT-REPUTATION)
    
    ;; Check if already verified or has pending request
    (asserts! (not (get is-verified user-rep)) ERR-VERIFICATION-EXISTS)
    (asserts! (or (is-none existing-request) (not (is-eq (get status (unwrap-panic existing-request)) "pending"))) ERR-VERIFICATION-EXISTS)
    
    ;; Charge verification fee
    (try! (stx-transfer? VERIFICATION-FEE tx-sender (var-get contract-owner)))
    
    ;; Create verification request
    (map-set verification-requests tx-sender {
      request-date: current-time,
      status: "pending",
      reviewer: none,
      review-date: none,
      verification-data: verification-data
    })
    
    (ok true)
  )
)

;; Public function: Approve verification (admin only)
(define-public (approve-verification (user principal))
  (let (
    (current-time stacks-block-height)
    (user-rep (unwrap! (map-get? user-reputation user) ERR-USER-NOT-FOUND))
    (request (unwrap! (map-get? verification-requests user) ERR-VERIFICATION-FAILED))
  )
    ;; Only contract owner can approve verification
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status request) "pending") ERR-VERIFICATION-FAILED)
    
    ;; Update user reputation with verification
    (map-set user-reputation user (merge user-rep {
      is-verified: true,
      verification-date: (some current-time),
      reputation-score: (+ (get reputation-score user-rep) VERIFICATION-BONUS)
    }))
    
    ;; Update verification request
    (map-set verification-requests user (merge request {
      status: "approved",
      reviewer: (some tx-sender),
      review-date: (some current-time)
    }))
    
    ;; Update milestone
    (let (
      (milestones (default-to {
        reached-200: false,
        reached-500: false,
        reached-1000: false,
        first-verification: false,
        first-hundred-jobs: false
      } (map-get? reputation-milestones user)))
    )
      (map-set reputation-milestones user (merge milestones { first-verification: true }))
    )
    
    ;; Update global counter
    (var-set total-verified-users (+ (var-get total-verified-users) u1))
    
    (ok true)
  )
)

;; Public function: Report dispute
(define-public (report-dispute (user principal))
  (let (
    (user-rep (unwrap! (map-get? user-reputation user) ERR-USER-NOT-FOUND))
  )
    ;; Only contract owner can report disputes
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    
    ;; Update user reputation with dispute penalty
    (let (
      (new-score (if (>= (get reputation-score user-rep) DISPUTE-PENALTY)
                     (- (get reputation-score user-rep) DISPUTE-PENALTY)
                     u0))
    )
      (map-set user-reputation user (merge user-rep {
        reputation-score: new-score,
        dispute-count: (+ (get dispute-count user-rep) u1)
      }))
    )
    
    (ok true)
  )
)

;; Read-only function: Get user reputation
(define-read-only (get-user-reputation (user principal))
  (map-get? user-reputation user)
)

;; Read-only function: Get user badges
(define-read-only (get-user-badges (user principal))
  (map-get? user-badges user)
)

;; Read-only function: Get user milestones
(define-read-only (get-user-milestones (user principal))
  (map-get? reputation-milestones user)
)

;; Read-only function: Get rating details
(define-read-only (get-rating (rating-id uint))
  (map-get? ratings rating-id)
)

;; Read-only function: Check verification status
(define-read-only (get-verification-status (user principal))
  (map-get? verification-requests user)
)

;; Read-only function: Check if user meets reputation requirement
(define-read-only (meets-reputation-requirement (user principal) (min-score uint))
  (match (map-get? user-reputation user)
    user-rep (>= (get reputation-score user-rep) min-score)
    false
  )
)

;; Read-only function: Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-users: (var-get total-users),
    total-ratings: (var-get total-ratings),
    total-verified-users: (var-get total-verified-users),
    verification-enabled: (var-get verification-enabled),
    next-rating-id: (var-get next-rating-id)
  }
)

;; Read-only function: Calculate reputation tier
(define-read-only (get-reputation-tier (user principal))
  (match (map-get? user-reputation user)
    user-rep (let (
      (score (get reputation-score user-rep))
    )
      (if (>= score u1000) "platinum"
        (if (>= score u500) "gold"
          (if (>= score u300) "silver"
            (if (>= score u150) "bronze"
              "newcomer"
            )
          )
        )
      )
    )
    "unregistered"
  )
)

;; Private function: Update user reputation score based on rating
(define-private (update-user-reputation-score (user principal) (rating uint))
  (let (
    (user-rep (unwrap! (map-get? user-reputation user) ERR-USER-NOT-FOUND))
    (current-total-ratings (get total-ratings-received user-rep))
    (current-average (get average-rating user-rep))
    (new-total-ratings (+ current-total-ratings u1))
    (new-average (/ (+ (* current-average current-total-ratings) (* rating u100)) new-total-ratings))
    (score-bonus (if (is-eq rating u5) EXCELLENT-RATING-BONUS u0))
    (score-penalty (if (is-eq rating u1) POOR-RATING-PENALTY u0))
    (new-score (+ (- (get reputation-score user-rep) score-penalty) score-bonus))
    (excellence-bonus (if (is-eq rating u5) u1 u0))
  )
    (map-set user-reputation user (merge user-rep {
      average-rating: new-average,
      total-ratings-received: new-total-ratings,
      reputation-score: new-score,
      excellence-count: (+ (get excellence-count user-rep) excellence-bonus)
    }))
    
    (ok true)
  )
)

;; Private function: Update user badges
(define-private (update-user-badges (user principal))
  (let (
    (user-rep (unwrap! (map-get? user-reputation user) ERR-USER-NOT-FOUND))
    (current-badges (default-to {
      reliable-worker: false,
      trusted-employer: false,
      top-rated: false,
      veteran: false,
      dispute-free: false,
      high-earner: false
    } (map-get? user-badges user)))
  )
    (map-set user-badges user {
      reliable-worker: (and (>= (get total-jobs-as-worker user-rep) u10) (>= (get average-rating user-rep) u400)),
      trusted-employer: (and (>= (get total-jobs-as-employer user-rep) u10) (>= (get average-rating user-rep) u400)),
      top-rated: (and (>= (get total-ratings-received user-rep) u20) (>= (get average-rating user-rep) u450)),
      veteran: (>= (get total-jobs-completed user-rep) u50),
      dispute-free: (and (>= (get total-jobs-completed user-rep) u10) (is-eq (get dispute-count user-rep) u0)),
      high-earner: (>= (get total-earnings user-rep) u10000000000) ;; 10,000 STX
    })
    
    (ok true)
  )
)

;; Private function: Check and update reputation milestones
(define-private (check-reputation-milestones (user principal))
  (let (
    (user-rep (unwrap! (map-get? user-reputation user) ERR-USER-NOT-FOUND))
    (current-milestones (default-to {
      reached-200: false,
      reached-500: false,
      reached-1000: false,
      first-verification: false,
      first-hundred-jobs: false
    } (map-get? reputation-milestones user)))
    (score (get reputation-score user-rep))
    (jobs-completed (get total-jobs-completed user-rep))
  )
    (map-set reputation-milestones user {
      reached-200: (or (get reached-200 current-milestones) (>= score u200)),
      reached-500: (or (get reached-500 current-milestones) (>= score u500)),
      reached-1000: (or (get reached-1000 current-milestones) (>= score u1000)),
      first-verification: (get first-verification current-milestones),
      first-hundred-jobs: (or (get first-hundred-jobs current-milestones) (>= jobs-completed u100))
    })
    
    (ok true)
  )
)
