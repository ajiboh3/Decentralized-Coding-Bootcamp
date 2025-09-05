;; Decentralized Coding Bootcamp Contract
;; A community-driven programming education platform on Stacks

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-insufficient-payment (err u105))
(define-constant err-course-not-active (err u106))
(define-constant err-already-enrolled (err u107))

;; Data Variables
(define-data-var next-course-id uint u1)
(define-data-var next-assignment-id uint u1)
(define-data-var platform-fee uint u1000000) ;; 1 STX in microSTX

;; Course Status Types
(define-constant STATUS-DRAFT u0)
(define-constant STATUS-ACTIVE u1)
(define-constant STATUS-COMPLETED u2)
(define-constant STATUS-CANCELLED u3)

;; Data Maps
(define-map courses
  { course-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    instructor: principal,
    duration-weeks: uint,
    max-students: uint,
    current-students: uint,
    fee: uint,
    status: uint,
    created-at: uint
  }
)

(define-map course-enrollments
  { course-id: uint, student: principal }
  {
    enrolled-at: uint,
    progress: uint,
    completed: bool,
    final-grade: (optional uint)
  }
)

(define-map assignments
  { assignment-id: uint }
  {
    course-id: uint,
    title: (string-ascii 100),
    description: (string-ascii 300),
    due-date: uint,
    max-score: uint,
    created-at: uint
  }
)

(define-map submissions
  { assignment-id: uint, student: principal }
  {
    submission-hash: (string-ascii 64),
    submitted-at: uint,
    score: (optional uint),
    graded: bool,
    feedback: (optional (string-ascii 200))
  }
)

(define-map instructor-profiles
  { instructor: principal }
  {
    name: (string-ascii 50),
    bio: (string-ascii 300),
    expertise: (string-ascii 100),
    rating: uint,
    total-courses: uint,
    verified: bool
  }
)

(define-map student-achievements
  { student: principal }
  {
    courses-completed: uint,
    total-score: uint,
    badges: (list 10 uint),
    reputation: uint
  }
)

;; Read-only functions
(define-read-only (get-course (course-id uint))
  (map-get? courses { course-id: course-id })
)

(define-read-only (get-enrollment (course-id uint) (student principal))
  (map-get? course-enrollments { course-id: course-id, student: student })
)

(define-read-only (get-assignment (assignment-id uint))
  (map-get? assignments { assignment-id: assignment-id })
)

(define-read-only (get-submission (assignment-id uint) (student principal))
  (map-get? submissions { assignment-id: assignment-id, student: student })
)

(define-read-only (get-instructor-profile (instructor principal))
  (map-get? instructor-profiles { instructor: instructor })
)

(define-read-only (get-student-achievements (student principal))
  (map-get? student-achievements { student: student })
)

(define-read-only (get-platform-fee)
  (var-get platform-fee)
)

(define-read-only (get-next-course-id)
  (var-get next-course-id)
)

;; Public functions

;; Create instructor profile
(define-public (create-instructor-profile (name (string-ascii 50)) (bio (string-ascii 300)) (expertise (string-ascii 100)))
  (let ((instructor tx-sender))
    (asserts! (is-none (map-get? instructor-profiles { instructor: instructor })) err-already-exists)
    (ok (map-set instructor-profiles
      { instructor: instructor }
      {
        name: name,
        bio: bio,
        expertise: expertise,
        rating: u0,
        total-courses: u0,
        verified: false
      }
    ))
  )
)

;; Create a new course
(define-public (create-course 
  (title (string-ascii 100))
  (description (string-ascii 500))
  (duration-weeks uint)
  (max-students uint)
  (fee uint))
  (let (
    (course-id (var-get next-course-id))
    (instructor tx-sender)
  )
    (asserts! (is-some (map-get? instructor-profiles { instructor: instructor })) err-unauthorized)
    (map-set courses
      { course-id: course-id }
      {
        title: title,
        description: description,
        instructor: instructor,
        duration-weeks: duration-weeks,
        max-students: max-students,
        current-students: u0,
        fee: fee,
        status: STATUS-DRAFT,
        created-at: block-height
      }
    )
    (var-set next-course-id (+ course-id u1))
    (ok course-id)
  )
)

;; Activate a course
(define-public (activate-course (course-id uint))
  (let ((course (unwrap! (map-get? courses { course-id: course-id }) err-not-found)))
    (asserts! (is-eq (get instructor course) tx-sender) err-unauthorized)
    (asserts! (is-eq (get status course) STATUS-DRAFT) err-invalid-status)
    (ok (map-set courses
      { course-id: course-id }
      (merge course { status: STATUS-ACTIVE })
    ))
  )
)

;; Enroll in a course
(define-public (enroll-in-course (course-id uint))
  (let (
    (course (unwrap! (map-get? courses { course-id: course-id }) err-not-found))
    (student tx-sender)
  )
    (asserts! (is-eq (get status course) STATUS-ACTIVE) err-course-not-active)
    (asserts! (< (get current-students course) (get max-students course)) err-not-found)
    (asserts! (is-none (map-get? course-enrollments { course-id: course-id, student: student })) err-already-enrolled)
    
    ;; Transfer course fee to instructor
    (try! (stx-transfer? (get fee course) tx-sender (get instructor course)))
    
    ;; Transfer platform fee to contract owner
    (try! (stx-transfer? (var-get platform-fee) tx-sender contract-owner))
    
    ;; Create enrollment record
    (map-set course-enrollments
      { course-id: course-id, student: student }
      {
        enrolled-at: block-height,
        progress: u0,
        completed: false,
        final-grade: none
      }
    )
    
    ;; Update course student count
    (map-set courses
      { course-id: course-id }
      (merge course { current-students: (+ (get current-students course) u1) })
    )
    
    ;; Initialize student achievements if not exists
    (if (is-none (map-get? student-achievements { student: student }))
      (map-set student-achievements
        { student: student }
        {
          courses-completed: u0,
          total-score: u0,
          badges: (list),
          reputation: u0
        }
      )
      true
    )
    
    (ok true)
  )
)

;; Create assignment
(define-public (create-assignment 
  (course-id uint)
  (title (string-ascii 100))
  (description (string-ascii 300))
  (due-date uint)
  (max-score uint))
  (let (
    (assignment-id (var-get next-assignment-id))
    (course (unwrap! (map-get? courses { course-id: course-id }) err-not-found))
  )
    (asserts! (is-eq (get instructor course) tx-sender) err-unauthorized)
    (map-set assignments
      { assignment-id: assignment-id }
      {
        course-id: course-id,
        title: title,
        description: description,
        due-date: due-date,
        max-score: max-score,
        created-at: block-height
      }
    )
    (var-set next-assignment-id (+ assignment-id u1))
    (ok assignment-id)
  )
)

;; Submit assignment
(define-public (submit-assignment (assignment-id uint) (submission-hash (string-ascii 64)))
  (let (
    (assignment (unwrap! (map-get? assignments { assignment-id: assignment-id }) err-not-found))
    (student tx-sender)
  )
    (asserts! (is-some (map-get? course-enrollments { course-id: (get course-id assignment), student: student })) err-unauthorized)
    (asserts! (<= block-height (get due-date assignment)) err-invalid-status)
    
    (ok (map-set submissions
      { assignment-id: assignment-id, student: student }
      {
        submission-hash: submission-hash,
        submitted-at: block-height,
        score: none,
        graded: false,
        feedback: none
      }
    ))
  )
)

;; Grade assignment
(define-public (grade-assignment 
  (assignment-id uint)
  (student principal)
  (score uint)
  (feedback (string-ascii 200)))
  (let (
    (assignment (unwrap! (map-get? assignments { assignment-id: assignment-id }) err-not-found))
    (course (unwrap! (map-get? courses { course-id: (get course-id assignment) }) err-not-found))
    (submission (unwrap! (map-get? submissions { assignment-id: assignment-id, student: student }) err-not-found))
  )
    (asserts! (is-eq (get instructor course) tx-sender) err-unauthorized)
    (asserts! (<= score (get max-score assignment)) err-invalid-status)
    
    (ok (map-set submissions
      { assignment-id: assignment-id, student: student }
      (merge submission {
        score: (some score),
        graded: true,
        feedback: (some feedback)
      })
    ))
  )
)

;; Complete course (for students)
(define-public (complete-course (course-id uint) (final-grade uint))
  (let (
    (course (unwrap! (map-get? courses { course-id: course-id }) err-not-found))
    (student tx-sender)
    (enrollment (unwrap! (map-get? course-enrollments { course-id: course-id, student: student }) err-not-found))
    (achievements (unwrap! (map-get? student-achievements { student: student }) err-not-found))
  )
    (asserts! (is-eq (get instructor course) tx-sender) err-unauthorized)
    
    ;; Update enrollment
    (map-set course-enrollments
      { course-id: course-id, student: student }
      (merge enrollment {
        completed: true,
        final-grade: (some final-grade),
        progress: u100
      })
    )
    
    ;; Update student achievements
    (map-set student-achievements
      { student: student }
      (merge achievements {
        courses-completed: (+ (get courses-completed achievements) u1),
        total-score: (+ (get total-score achievements) final-grade),
        reputation: (+ (get reputation achievements) u10)
      })
    )
    
    (ok true)
  )
)

;; Admin functions
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (var-set platform-fee new-fee))
  )
)

(define-public (verify-instructor (instructor principal))
  (let ((profile (unwrap! (map-get? instructor-profiles { instructor: instructor }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set instructor-profiles
      { instructor: instructor }
      (merge profile { verified: true })
    ))
  )
)