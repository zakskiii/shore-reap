;; Shore Reap - Decentralized Educational Impact Platform
;; A learn-to-earn-to-give platform with community validation and automated funding

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-progress (err u105))
(define-constant err-milestone-not-ready (err u106))
(define-constant err-already-validated (err u107))
(define-constant err-insufficient-stake (err u108))

;; Data Variables
(define-data-var platform-fee-percentage uint u5) ;; 5% platform fee
(define-data-var min-validator-stake uint u1000000) ;; 1 STX in micro-STX
(define-data-var total-learners uint u0)
(define-data-var total-programs uint u0)

;; Data Maps

;; Educational Programs
(define-map programs
  { program-id: uint }
  {
    creator: principal,
    title: (string-ascii 100),
    total-milestones: uint,
    funding-pool: uint,
    active: bool,
    success-count: uint,
    royalty-percentage: uint
  }
)

;; Learner Profiles
(define-map learners
  { learner: principal }
  {
    total-programs: uint,
    completed-programs: uint,
    reputation-score: uint,
    is-validator: bool,
    total-validations: uint
  }
)

;; Program Enrollments
(define-map enrollments
  { learner: principal, program-id: uint }
  {
    enrolled-at: uint,
    current-milestone: uint,
    progress-percentage: uint,
    total-funding: uint,
    released-funding: uint,
    completed: bool,
    validator-count: uint
  }
)

;; Milestone Tracking
(define-map milestones
  { learner: principal, program-id: uint, milestone-id: uint }
  {
    completed: bool,
    completed-at: uint,
    funding-amount: uint,
    validation-threshold: uint,
    current-validations: uint
  }
)

;; Validator Stakes
(define-map validator-stakes
  { validator: principal, learner: principal, program-id: uint }
  {
    stake-amount: uint,
    prediction: bool, ;; true = will succeed, false = will fail
    claimed: bool
  }
)

;; Content Creator Royalties
(define-map creator-earnings
  { creator: principal, program-id: uint }
  {
    total-earned: uint,
    withdrawable: uint
  }
)

;; Read-only functions

(define-read-only (get-program (program-id uint))
  (map-get? programs { program-id: program-id })
)

(define-read-only (get-learner-profile (learner principal))
  (map-get? learners { learner: learner })
)

(define-read-only (get-enrollment (learner principal) (program-id uint))
  (map-get? enrollments { learner: learner, program-id: program-id })
)

(define-read-only (get-milestone (learner principal) (program-id uint) (milestone-id uint))
  (map-get? milestones { learner: learner, program-id: program-id, milestone-id: milestone-id })
)

(define-read-only (get-validator-stake (validator principal) (learner principal) (program-id uint))
  (map-get? validator-stakes { validator: validator, learner: learner, program-id: program-id })
)

(define-read-only (get-creator-earnings (creator principal) (program-id uint))
  (map-get? creator-earnings { creator: creator, program-id: program-id })
)

(define-read-only (get-platform-stats)
  (ok {
    total-learners: (var-get total-learners),
    total-programs: (var-get total-programs),
    platform-fee: (var-get platform-fee-percentage)
  })
)

;; Public functions

;; Create a new educational program
(define-public (create-program (title (string-ascii 100)) (total-milestones uint) (royalty-percentage uint))
  (let
    (
      (program-id (+ (var-get total-programs) u1))
    )
    (asserts! (<= royalty-percentage u20) err-invalid-progress) ;; Max 20% royalty
    (try! (stx-transfer? u1000000 tx-sender (as-contract tx-sender))) ;; 1 STX creation fee
    
    (map-set programs
      { program-id: program-id }
      {
        creator: tx-sender,
        title: title,
        total-milestones: total-milestones,
        funding-pool: u0,
        active: true,
        success-count: u0,
        royalty-percentage: royalty-percentage
      }
    )
    
    (map-set creator-earnings
      { creator: tx-sender, program-id: program-id }
      {
        total-earned: u0,
        withdrawable: u0
      }
    )
    
    (var-set total-programs program-id)
    (ok program-id)
  )
)

;; Enroll in a program with funding
(define-public (enroll-in-program (program-id uint) (funding-amount uint))
  (let
    (
      (program (unwrap! (get-program program-id) err-not-found))
      (learner-profile (default-to 
        { total-programs: u0, completed-programs: u0, reputation-score: u0, is-validator: false, total-validations: u0 }
        (get-learner-profile tx-sender)))
    )
    (asserts! (get active program) err-not-found)
    (asserts! (is-none (get-enrollment tx-sender program-id)) err-already-exists)
    (asserts! (> funding-amount u0) err-insufficient-funds)
    
    ;; Transfer funding to contract
    (try! (stx-transfer? funding-amount tx-sender (as-contract tx-sender)))
    
    ;; Create enrollment
    (map-set enrollments
      { learner: tx-sender, program-id: program-id }
      {
        enrolled-at: block-height,
        current-milestone: u0,
        progress-percentage: u0,
        total-funding: funding-amount,
        released-funding: u0,
        completed: false,
        validator-count: u0
      }
    )
    
    ;; Update learner profile
    (map-set learners
      { learner: tx-sender }
      (merge learner-profile { total-programs: (+ (get total-programs learner-profile) u1) })
    )
    
    ;; Update program funding pool
    (map-set programs
      { program-id: program-id }
      (merge program { funding-pool: (+ (get funding-pool program) funding-amount) })
    )
    
    (if (is-eq (get total-programs learner-profile) u0)
      (var-set total-learners (+ (var-get total-learners) u1))
      true
    )
    
    (ok true)
  )
)

;; Update learning progress and complete milestone
(define-public (complete-milestone (program-id uint) (milestone-id uint) (progress-percentage uint))
  (let
    (
      (enrollment (unwrap! (get-enrollment tx-sender program-id) err-not-found))
      (program (unwrap! (get-program program-id) err-not-found))
      (milestone-funding (/ (get total-funding enrollment) (get total-milestones program)))
      (validation-threshold u3) ;; Need 3 validators
    )
    (asserts! (not (get completed enrollment)) err-already-validated)
    (asserts! (<= progress-percentage u100) err-invalid-progress)
    (asserts! (is-eq milestone-id (+ (get current-milestone enrollment) u1)) err-milestone-not-ready)
    
    ;; Update milestone
    (map-set milestones
      { learner: tx-sender, program-id: program-id, milestone-id: milestone-id }
      {
        completed: false,
        completed-at: block-height,
        funding-amount: milestone-funding,
        validation-threshold: validation-threshold,
        current-validations: u0
      }
    )
    
    ;; Update enrollment progress
    (map-set enrollments
      { learner: tx-sender, program-id: program-id }
      (merge enrollment {
        current-milestone: milestone-id,
        progress-percentage: progress-percentage
      })
    )
    
    (ok true)
  )
)

;; Validators stake on learner outcomes
(define-public (stake-on-learner (learner principal) (program-id uint) (prediction bool))
  (let
    (
      (enrollment (unwrap! (get-enrollment learner program-id) err-not-found))
      (validator-profile (default-to 
        { total-programs: u0, completed-programs: u0, reputation-score: u0, is-validator: false, total-validations: u0 }
        (get-learner-profile tx-sender)))
      (stake-amount (var-get min-validator-stake))
    )
    (asserts! (not (is-eq tx-sender learner)) err-unauthorized)
    (asserts! (is-none (get-validator-stake tx-sender learner program-id)) err-already-exists)
    
    ;; Transfer stake
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    
    ;; Record stake
    (map-set validator-stakes
      { validator: tx-sender, learner: learner, program-id: program-id }
      {
        stake-amount: stake-amount,
        prediction: prediction,
        claimed: false
      }
    )
    
    ;; Update validator profile
    (map-set learners
      { learner: tx-sender }
      (merge validator-profile {
        is-validator: true,
        total-validations: (+ (get total-validations validator-profile) u1)
      })
    )
    
    (ok true)
  )
)

;; Validate milestone completion
(define-public (validate-milestone (learner principal) (program-id uint) (milestone-id uint) (approved bool))
  (let
    (
      (milestone (unwrap! (get-milestone learner program-id milestone-id) err-not-found))
      (stake (unwrap! (get-validator-stake tx-sender learner program-id) err-unauthorized))
      (enrollment (unwrap! (get-enrollment learner program-id) err-not-found))
      (new-validations (+ (get current-validations milestone) u1))
    )
    (asserts! (not (get completed milestone)) err-already-validated)
    (asserts! approved err-unauthorized) ;; Simplified: only count approvals
    
    ;; Update milestone validation count
    (map-set milestones
      { learner: learner, program-id: program-id, milestone-id: milestone-id }
      (merge milestone { current-validations: new-validations })
    )
    
    ;; If threshold met, release funding
    (if (>= new-validations (get validation-threshold milestone))
      (begin
        (try! (release-milestone-funding learner program-id milestone-id))
        (ok true)
      )
      (ok false)
    )
  )
)

;; Release funding for completed milestone
(define-private (release-milestone-funding (learner principal) (program-id uint) (milestone-id uint))
  (let
    (
      (milestone (unwrap! (get-milestone learner program-id milestone-id) err-not-found))
      (enrollment (unwrap! (get-enrollment learner program-id) err-not-found))
      (program (unwrap! (get-program program-id) err-not-found))
      (funding-amount (get funding-amount milestone))
      (platform-fee (/ (* funding-amount (var-get platform-fee-percentage)) u100))
      (creator-royalty (/ (* funding-amount (get royalty-percentage program)) u100))
      (net-funding (- (- funding-amount platform-fee) creator-royalty))
    )
    ;; Transfer net funding to learner
    (try! (as-contract (stx-transfer? net-funding tx-sender learner)))
    
    ;; Update creator earnings
    (let
      (
        (creator-earning (default-to 
          { total-earned: u0, withdrawable: u0 }
          (get-creator-earnings (get creator program) program-id)))
      )
      (map-set creator-earnings
        { creator: (get creator program), program-id: program-id }
        {
          total-earned: (+ (get total-earned creator-earning) creator-royalty),
          withdrawable: (+ (get withdrawable creator-earning) creator-royalty)
        }
      )
    )
    
    ;; Update milestone as completed
    (map-set milestones
      { learner: learner, program-id: program-id, milestone-id: milestone-id }
      (merge milestone { completed: true })
    )
    
    ;; Update enrollment
    (map-set enrollments
      { learner: learner, program-id: program-id }
      (merge enrollment { released-funding: (+ (get released-funding enrollment) funding-amount) })
    )
    
    (ok true)
  )
)

;; Complete program and update reputation
(define-public (complete-program (program-id uint))
  (let
    (
      (enrollment (unwrap! (get-enrollment tx-sender program-id) err-not-found))
      (program (unwrap! (get-program program-id) err-not-found))
      (learner-profile (unwrap! (get-learner-profile tx-sender) err-not-found))
    )
    (asserts! (not (get completed enrollment)) err-already-validated)
    (asserts! (is-eq (get current-milestone enrollment) (get total-milestones program)) err-milestone-not-ready)
    (asserts! (is-eq (get progress-percentage enrollment) u100) err-invalid-progress)
    
    ;; Mark enrollment as completed
    (map-set enrollments
      { learner: tx-sender, program-id: program-id }
      (merge enrollment { completed: true })
    )
    
    ;; Update learner reputation
    (map-set learners
      { learner: tx-sender }
      (merge learner-profile {
        completed-programs: (+ (get completed-programs learner-profile) u1),
        reputation-score: (+ (get reputation-score learner-profile) u100)
      })
    )
    
    ;; Update program success count
    (map-set programs
      { program-id: program-id }
      (merge program { success-count: (+ (get success-count program) u1) })
    )
    
    (ok true)
  )
)

;; Withdraw creator royalties
(define-public (withdraw-creator-earnings (program-id uint))
  (let
    (
      (earnings (unwrap! (get-creator-earnings tx-sender program-id) err-not-found))
      (withdrawable (get withdrawable earnings))
    )
    (asserts! (> withdrawable u0) err-insufficient-funds)
    
    ;; Transfer earnings
    (try! (as-contract (stx-transfer? withdrawable tx-sender tx-sender)))
    
    ;; Reset withdrawable
    (map-set creator-earnings
      { creator: tx-sender, program-id: program-id }
      (merge earnings { withdrawable: u0 })
    )
    
    (ok withdrawable)
  )
)

;; Admin function to update platform fee
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u10) err-invalid-progress) ;; Max 10% fee
    (var-set platform-fee-percentage new-fee)
    (ok true)
  )
)