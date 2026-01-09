;; EcoLearn Platform - Tokenized Environmental Education System
;; A comprehensive blockchain-based learning platform that rewards environmental education

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-params (err u104))
(define-constant err-not-enrolled (err u105))
(define-constant err-already-completed (err u106))
(define-constant err-insufficient-score (err u107))
(define-constant err-module-locked (err u108))
(define-constant err-course-inactive (err u109))
(define-constant err-insufficient-balance (err u110))

;; Data Variables
(define-data-var course-counter uint u0)
(define-data-var module-counter uint u0)
(define-data-var quiz-counter uint u0)
(define-data-var badge-counter uint u0)
(define-data-var total-tokens-distributed uint u0)
(define-data-var platform-active bool true)

;; Data Maps

;; Course structure with all metadata
(define-map courses
  { course-id: uint }
  {
    instructor: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    difficulty: uint,
    module-count: uint,
    reward-per-module: uint,
    completion-bonus: uint,
    active: bool,
    created-at: uint,
    total-enrolled: uint,
    total-completed: uint
  }
)

;; Individual module details
(define-map modules
  { module-id: uint }
  {
    course-id: uint,
    title: (string-ascii 100),
    content-hash: (string-ascii 64),
    order-index: uint,
    reward-tokens: uint,
    required-score: uint,
    estimated-duration: uint
  }
)

;; Quiz structure for knowledge testing
(define-map quizzes
  { quiz-id: uint }
  {
    module-id: uint,
    course-id: uint,
    passing-score: uint,
    reward-tokens: uint,
    question-count: uint,
    active: bool
  }
)

;; Student enrollment tracking
(define-map enrollments
  { student: principal, course-id: uint }
  {
    enrolled-at: uint,
    completed: bool,
    completed-at: uint,
    modules-completed: uint,
    current-module: uint,
    total-score: uint,
    streak-days: uint,
    last-activity: uint
  }
)

;; Module completion records
(define-map module-completions
  { student: principal, module-id: uint }
  {
    completed-at: uint,
    score: uint,
    time-spent: uint,
    attempts: uint
  }
)

;; Quiz submission results
(define-map quiz-submissions
  { student: principal, quiz-id: uint }
  {
    score: uint,
    passed: bool,
    submitted-at: uint,
    attempts: uint,
    time-taken: uint
  }
)

;; Achievement badges
(define-map badges
  { badge-id: uint }
  {
    name: (string-ascii 50),
    description: (string-ascii 200),
    reward-tokens: uint,
    requirement-type: (string-ascii 20),
    requirement-value: uint
  }
)

;; Student badge unlocks
(define-map student-badges
  { student: principal, badge-id: uint }
  {
    unlocked-at: uint,
    tokens-claimed: bool
  }
)

;; Token balances for students
(define-map token-balances
  { student: principal }
  {
    balance: uint,
    total-earned: uint,
    total-spent: uint,
    last-claim: uint
  }
)

;; Instructor permissions
(define-map instructors
  { instructor: principal }
  {
    approved: bool,
    courses-created: uint,
    total-students: uint,
    joined-at: uint
  }
)

;; Student profile statistics
(define-map student-profiles
  { student: principal }
  {
    total-courses: uint,
    completed-courses: uint,
    total-modules: uint,
    total-quizzes: uint,
    average-score: uint,
    total-badges: uint,
    joined-at: uint,
    reputation-score: uint
  }
)

;; Read-only functions

(define-read-only (get-course (course-id uint))
  (map-get? courses { course-id: course-id })
)

(define-read-only (get-module (module-id uint))
  (map-get? modules { module-id: module-id })
)

(define-read-only (get-quiz (quiz-id uint))
  (map-get? quizzes { quiz-id: quiz-id })
)

(define-read-only (get-enrollment (student principal) (course-id uint))
  (map-get? enrollments { student: student, course-id: course-id })
)

(define-read-only (get-module-completion (student principal) (module-id uint))
  (map-get? module-completions { student: student, module-id: module-id })
)

(define-read-only (get-quiz-result (student principal) (quiz-id uint))
  (map-get? quiz-submissions { student: student, quiz-id: quiz-id })
)

(define-read-only (get-token-balance (student principal))
  (default-to 
    { balance: u0, total-earned: u0, total-spent: u0, last-claim: u0 }
    (map-get? token-balances { student: student })
  )
)

(define-read-only (get-student-profile (student principal))
  (map-get? student-profiles { student: student })
)

(define-read-only (get-badge (badge-id uint))
  (map-get? badges { badge-id: badge-id })
)

(define-read-only (has-badge (student principal) (badge-id uint))
  (is-some (map-get? student-badges { student: student, badge-id: badge-id }))
)

(define-read-only (get-platform-stats)
  {
    total-courses: (var-get course-counter),
    total-modules: (var-get module-counter),
    total-quizzes: (var-get quiz-counter),
    total-badges: (var-get badge-counter),
    tokens-distributed: (var-get total-tokens-distributed),
    platform-active: (var-get platform-active)
  }
)

;; Public functions

;; Register as an instructor
(define-public (register-instructor)
  (let
    (
      (caller tx-sender)
    )
    (asserts! (is-none (map-get? instructors { instructor: caller })) err-already-exists)
    (ok (map-set instructors
      { instructor: caller }
      {
        approved: true,
        courses-created: u0,
        total-students: u0,
        joined-at: stacks-block-height
      }
    ))
  )
)

;; Create a new course
(define-public (create-course 
    (title (string-ascii 100))
    (description (string-ascii 500))
    (difficulty uint)
    (module-count uint)
    (reward-per-module uint)
    (completion-bonus uint)
  )
  (let
    (
      (caller tx-sender)
      (new-course-id (+ (var-get course-counter) u1))
    )
    (asserts! (> module-count u0) err-invalid-params)
    (asserts! (> difficulty u0) err-invalid-params)
    (asserts! (<= difficulty u10) err-invalid-params)
    
    (map-set courses
      { course-id: new-course-id }
      {
        instructor: caller,
        title: title,
        description: description,
        difficulty: difficulty,
        module-count: module-count,
        reward-per-module: reward-per-module,
        completion-bonus: completion-bonus,
        active: true,
        created-at: stacks-block-height,
        total-enrolled: u0,
        total-completed: u0
      }
    )
    
    (var-set course-counter new-course-id)
    (ok new-course-id)
  )
)

;; Add a module to a course
(define-public (create-module
    (course-id uint)
    (title (string-ascii 100))
    (content-hash (string-ascii 64))
    (order-index uint)
    (reward-tokens uint)
    (required-score uint)
    (estimated-duration uint)
  )
  (let
    (
      (caller tx-sender)
      (new-module-id (+ (var-get module-counter) u1))
      (course-data (unwrap! (map-get? courses { course-id: course-id }) err-not-found))
    )
    (asserts! (is-eq caller (get instructor course-data)) err-unauthorized)
    (asserts! (> required-score u0) err-invalid-params)
    (asserts! (<= required-score u100) err-invalid-params)
    
    (map-set modules
      { module-id: new-module-id }
      {
        course-id: course-id,
        title: title,
        content-hash: content-hash,
        order-index: order-index,
        reward-tokens: reward-tokens,
        required-score: required-score,
        estimated-duration: estimated-duration
      }
    )
    
    (var-set module-counter new-module-id)
    (ok new-module-id)
  )
)

;; Create a quiz for a module
(define-public (create-quiz
    (module-id uint)
    (passing-score uint)
    (reward-tokens uint)
    (question-count uint)
  )
  (let
    (
      (caller tx-sender)
      (new-quiz-id (+ (var-get quiz-counter) u1))
      (module-data (unwrap! (map-get? modules { module-id: module-id }) err-not-found))
      (course-data (unwrap! (map-get? courses { course-id: (get course-id module-data) }) err-not-found))
    )
    (asserts! (is-eq caller (get instructor course-data)) err-unauthorized)
    (asserts! (> passing-score u0) err-invalid-params)
    (asserts! (<= passing-score u100) err-invalid-params)
    (asserts! (> question-count u0) err-invalid-params)
    
    (map-set quizzes
      { quiz-id: new-quiz-id }
      {
        module-id: module-id,
        course-id: (get course-id module-data),
        passing-score: passing-score,
        reward-tokens: reward-tokens,
        question-count: question-count,
        active: true
      }
    )
    
    (var-set quiz-counter new-quiz-id)
    (ok new-quiz-id)
  )
)

;; Student enrolls in a course
(define-public (enroll-in-course (course-id uint))
  (let
    (
      (caller tx-sender)
      (course-data (unwrap! (map-get? courses { course-id: course-id }) err-not-found))
    )
    (asserts! (get active course-data) err-course-inactive)
    (asserts! (is-none (map-get? enrollments { student: caller, course-id: course-id })) err-already-exists)
    
    ;; Create enrollment record
    (map-set enrollments
      { student: caller, course-id: course-id }
      {
        enrolled-at: stacks-block-height,
        completed: false,
        completed-at: u0,
        modules-completed: u0,
        current-module: u1,
        total-score: u0,
        streak-days: u0,
        last-activity: stacks-block-height
      }
    )
    
    ;; Update course enrollment count
    (map-set courses
      { course-id: course-id }
      (merge course-data { total-enrolled: (+ (get total-enrolled course-data) u1) })
    )
    
    ;; Initialize or update student profile
    (match (map-get? student-profiles { student: caller })
      profile (map-set student-profiles
        { student: caller }
        (merge profile { total-courses: (+ (get total-courses profile) u1) })
      )
      (map-set student-profiles
        { student: caller }
        {
          total-courses: u1,
          completed-courses: u0,
          total-modules: u0,
          total-quizzes: u0,
          average-score: u0,
          total-badges: u0,
          joined-at: stacks-block-height,
          reputation-score: u0
        }
      )
    )
    
    (ok true)
  )
)

;; Complete a module
(define-public (complete-module
    (module-id uint)
    (score uint)
    (time-spent uint)
  )
  (let
    (
      (caller tx-sender)
      (module-data (unwrap! (map-get? modules { module-id: module-id }) err-not-found))
      (course-id (get course-id module-data))
      (enrollment (unwrap! (map-get? enrollments { student: caller, course-id: course-id }) err-not-enrolled))
      (current-balance (get balance (get-token-balance caller)))
      (reward (get reward-tokens module-data))
    )
    (asserts! (<= score u100) err-invalid-params)
    (asserts! (>= score (get required-score module-data)) err-insufficient-score)
    (asserts! (is-none (map-get? module-completions { student: caller, module-id: module-id })) err-already-completed)
    
    ;; Record module completion
    (map-set module-completions
      { student: caller, module-id: module-id }
      {
        completed-at: stacks-block-height,
        score: score,
        time-spent: time-spent,
        attempts: u1
      }
    )
    
    ;; Update enrollment progress
    (map-set enrollments
      { student: caller, course-id: course-id }
      (merge enrollment {
        modules-completed: (+ (get modules-completed enrollment) u1),
        current-module: (+ (get current-module enrollment) u1),
        total-score: (+ (get total-score enrollment) score),
        last-activity: stacks-block-height
      })
    )
    
    ;; Award tokens
    (unwrap! (award-tokens caller reward) err-invalid-params)
    
    ;; Update student profile
    (match (map-get? student-profiles { student: caller })
      profile (map-set student-profiles
        { student: caller }
        (merge profile { 
          total-modules: (+ (get total-modules profile) u1),
          average-score: (/ (+ (* (get average-score profile) (get total-modules profile)) score) (+ (get total-modules profile) u1))
        })
      )
      true
    )
    
    (ok reward)
  )
)

;; Submit quiz answers
(define-public (submit-quiz
    (quiz-id uint)
    (score uint)
    (time-taken uint)
  )
  (let
    (
      (caller tx-sender)
      (quiz-data (unwrap! (map-get? quizzes { quiz-id: quiz-id }) err-not-found))
      (course-id (get course-id quiz-data))
      (enrollment (unwrap! (map-get? enrollments { student: caller, course-id: course-id }) err-not-enrolled))
      (passed (>= score (get passing-score quiz-data)))
      (reward (if passed (get reward-tokens quiz-data) u0))
    )
    (asserts! (get active quiz-data) err-course-inactive)
    (asserts! (<= score u100) err-invalid-params)
    
    ;; Record quiz submission
    (map-set quiz-submissions
      { student: caller, quiz-id: quiz-id }
      {
        score: score,
        passed: passed,
        submitted-at: stacks-block-height,
        attempts: u1,
        time-taken: time-taken
      }
    )
    
    ;; Award tokens if passed
    (if passed
      (begin
        (unwrap! (award-tokens caller reward) err-invalid-params)
        (match (map-get? student-profiles { student: caller })
          profile (map-set student-profiles
            { student: caller }
            (merge profile { total-quizzes: (+ (get total-quizzes profile) u1) })
          )
          true
        )
      )
      true
    )
    
    (ok { passed: passed, reward: reward })
  )
)

;; Award tokens to a student (internal helper)
(define-private (award-tokens (student principal) (amount uint))
  (begin
    (let
      (
        (current-balance (get-token-balance student))
      )
      (map-set token-balances
        { student: student }
        {
          balance: (+ (get balance current-balance) amount),
          total-earned: (+ (get total-earned current-balance) amount),
          total-spent: (get total-spent current-balance),
          last-claim: stacks-block-height
        }
      )
    )
    (var-set total-tokens-distributed (+ (var-get total-tokens-distributed) amount))
    (ok amount)
  )
)

;; Create achievement badge
(define-public (create-badge
    (name (string-ascii 50))
    (description (string-ascii 200))
    (reward-tokens uint)
    (requirement-type (string-ascii 20))
    (requirement-value uint)
  )
  (let
    (
      (caller tx-sender)
      (new-badge-id (+ (var-get badge-counter) u1))
    )
    (asserts! (is-eq caller contract-owner) err-owner-only)
    
    (map-set badges
      { badge-id: new-badge-id }
      {
        name: name,
        description: description,
        reward-tokens: reward-tokens,
        requirement-type: requirement-type,
        requirement-value: requirement-value
      }
    )
    
    (var-set badge-counter new-badge-id)
    (ok new-badge-id)
  )
)

;; Award badge to student
(define-public (award-badge-to-student (student principal) (badge-id uint))
  (let
    (
      (caller tx-sender)
      (badge-data (unwrap! (map-get? badges { badge-id: badge-id }) err-not-found))
    )
    (asserts! (is-eq caller contract-owner) err-owner-only)
    (asserts! (is-none (map-get? student-badges { student: student, badge-id: badge-id })) err-already-exists)
    
    (map-set student-badges
      { student: student, badge-id: badge-id }
      {
        unlocked-at: stacks-block-height,
        tokens-claimed: false
      }
    )
    
    ;; Award badge tokens
    (unwrap! (award-tokens student (get reward-tokens badge-data)) err-invalid-params)
    
    ;; Update student profile
    (match (map-get? student-profiles { student: student })
      profile (map-set student-profiles
        { student: student }
        (merge profile { 
          total-badges: (+ (get total-badges profile) u1),
          reputation-score: (+ (get reputation-score profile) u10)
        })
      )
      true
    )
    
    (ok true)
  )
)

;; Transfer tokens between students
(define-public (transfer-tokens (recipient principal) (amount uint))
  (let
    (
      (caller tx-sender)
      (sender-balance (get-token-balance caller))
      (recipient-balance (get-token-balance recipient))
    )
    (asserts! (>= (get balance sender-balance) amount) err-insufficient-balance)
    (asserts! (> amount u0) err-invalid-params)
    
    ;; Deduct from sender
    (map-set token-balances
      { student: caller }
      (merge sender-balance {
        balance: (- (get balance sender-balance) amount),
        total-spent: (+ (get total-spent sender-balance) amount)
      })
    )
    
    ;; Add to recipient
    (map-set token-balances
      { student: recipient }
      (merge recipient-balance {
        balance: (+ (get balance recipient-balance) amount),
        total-earned: (+ (get total-earned recipient-balance) amount)
      })
    )
    
    (ok true)
  )
)

;; Mark course as completed
(define-public (complete-course (course-id uint))
  (let
    (
      (caller tx-sender)
      (course-data (unwrap! (map-get? courses { course-id: course-id }) err-not-found))
      (enrollment (unwrap! (map-get? enrollments { student: caller, course-id: course-id }) err-not-enrolled))
      (completion-bonus (get completion-bonus course-data))
    )
    (asserts! (>= (get modules-completed enrollment) (get module-count course-data)) err-module-locked)
    (asserts! (not (get completed enrollment)) err-already-completed)
    
    ;; Mark as completed
    (map-set enrollments
      { student: caller, course-id: course-id }
      (merge enrollment {
        completed: true,
        completed-at: stacks-block-height
      })
    )
    
    ;; Update course stats
    (map-set courses
      { course-id: course-id }
      (merge course-data { total-completed: (+ (get total-completed course-data) u1) })
    )
    
    ;; Award completion bonus
    (unwrap! (award-tokens caller completion-bonus) err-invalid-params)
    
    ;; Update student profile
    (match (map-get? student-profiles { student: caller })
      profile (map-set student-profiles
        { student: caller }
        (merge profile { 
          completed-courses: (+ (get completed-courses profile) u1),
          reputation-score: (+ (get reputation-score profile) u50)
        })
      )
      true
    )
    
    (ok completion-bonus)
  )
)

;; Admin function to toggle platform status
(define-public (toggle-platform-status)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set platform-active (not (var-get platform-active)))
    (ok (var-get platform-active))
  )
)

