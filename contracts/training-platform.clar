(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-enrolled (err u103))

(define-map courses
  { course-id: uint }
  {
    course-name: (string-ascii 100),
    course-type: (string-ascii 50),
    credits: uint,
    instructor: principal,
    active: bool
  }
)

(define-map enrollments
  { student: principal, course-id: uint }
  {
    enrollment-date: uint,
    completion-date: uint,
    status: (string-ascii 20),
    score: uint
  }
)

(define-map compliance-records
  { student: principal }
  {
    total-credits: uint,
    last-update: uint,
    compliance-status: (string-ascii 20)
  }
)

(define-data-var course-nonce uint u0)

(define-read-only (get-course (course-id uint))
  (map-get? courses { course-id: course-id })
)

(define-read-only (get-enrollment (student principal) (course-id uint))
  (map-get? enrollments { student: student, course-id: course-id })
)

(define-read-only (get-compliance-record (student principal))
  (map-get? compliance-records { student: student })
)

(define-public (create-course (course-name (string-ascii 100)) (course-type (string-ascii 50)) (credits uint) (instructor principal))
  (let
    (
      (new-id (+ (var-get course-nonce) u1))
    )
    (map-set courses
      { course-id: new-id }
      {
        course-name: course-name,
        course-type: course-type,
        credits: credits,
        instructor: instructor,
        active: true
      }
    )
    (var-set course-nonce new-id)
    (ok new-id)
  )
)

(define-public (enroll-student (course-id uint))
  (let
    (
      (course (unwrap! (map-get? courses { course-id: course-id }) err-not-found))
      (existing-enrollment (map-get? enrollments { student: tx-sender, course-id: course-id }))
    )
    (asserts! (is-none existing-enrollment) err-already-enrolled)
    (asserts! (get active course) err-unauthorized)
    (map-set enrollments
      { student: tx-sender, course-id: course-id }
      {
        enrollment-date: stacks-block-height,
        completion-date: u0,
        status: "enrolled",
        score: u0
      }
    )
    (ok true)
  )
)

(define-public (complete-course (student principal) (course-id uint) (score uint))
  (let
    (
      (enrollment (unwrap! (map-get? enrollments { student: student, course-id: course-id }) err-not-found))
      (course (unwrap! (map-get? courses { course-id: course-id }) err-not-found))
      (compliance (default-to { total-credits: u0, last-update: u0, compliance-status: "active" } (map-get? compliance-records { student: student })))
    )
    (asserts! (is-eq tx-sender (get instructor course)) err-unauthorized)
    (map-set enrollments
      { student: student, course-id: course-id }
      (merge enrollment { status: "completed", completion-date: stacks-block-height, score: score })
    )
    (map-set compliance-records
      { student: student }
      {
        total-credits: (+ (get total-credits compliance) (get credits course)),
        last-update: stacks-block-height,
        compliance-status: "active"
      }
    )
    (ok true)
  )
)

(define-public (update-compliance-status (student principal) (new-status (string-ascii 20)))
  (let
    (
      (compliance (unwrap! (map-get? compliance-records { student: student }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set compliance-records
      { student: student }
      (merge compliance { compliance-status: new-status })
    )
    (ok true)
  )
)

