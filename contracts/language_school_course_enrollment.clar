;; title: language_school_course_enrollment
;; version: 1.0.0
;; summary: Smart contract for Language School Course Enrollment

;; Error Constants
(define-constant ERR-NOT-FOUND (err u1))
(define-constant ERR-UNAUTHORIZED (err u2))
(define-constant ERR-ALREADY-ENROLLED (err u3))
(define-constant ERR-COURSE-FULL (err u4))
(define-constant ERR-INVALID-COURSE (err u5))
(define-constant ERR-INVALID-PRICE (err u6))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u7))
(define-constant ERR-COURSE-COMPLETED (err u8))

;; Data Structures
(define-map courses
  { course-id: uint }
  {
    title: (string-ascii 128),
    language: (string-ascii 32),
    level: (string-ascii 20),
    instructor: principal,
    max-students: uint,
    enrolled-count: uint,
    price: uint,
    start-block: uint,
    end-block: uint,
    is-active: bool
  }
)

(define-map enrollments
  { course-id: uint, student: principal }
  {
    enrollment-block: uint,
    completion-status: bool,
    progress-percentage: uint,
    payment-received: bool
  }
)

(define-map course-materials
  { course-id: uint, material-id: uint }
  {
    title: (string-ascii 128),
    url: (string-ascii 256),
    upload-block: uint
  }
)

(define-map instructor-courses
  { instructor: principal, course-id: uint }
  { created-block: uint }
)

(define-data-var next-course-id uint u0)
(define-data-var contract-owner principal tx-sender)
(define-data-var total-revenue uint u0)

;; Create a new course
(define-public (create-course (title (string-ascii 128)) (language (string-ascii 32)) (level (string-ascii 20)) (max-students uint) (price uint) (duration-blocks uint))
  (let ((course-id (var-get next-course-id)))
    (if (> price u0)
      (begin
        (map-set courses
          { course-id: course-id }
          {
            title: title,
            language: language,
            level: level,
            instructor: tx-sender,
            max-students: max-students,
            enrolled-count: u0,
            price: price,
            start-block: burn-block-height,
            end-block: (+ burn-block-height duration-blocks),
            is-active: true
          }
        )
        (map-set instructor-courses
          { instructor: tx-sender, course-id: course-id }
          { created-block: burn-block-height }
        )
        (var-set next-course-id (+ course-id u1))
        (ok course-id)
      )
      ERR-INVALID-PRICE
    )
  )
)

;; Enroll a student in a course
(define-public (enroll-course (course-id uint) (payment uint))
  (let ((course (map-get? courses { course-id: course-id })))
    (match course
      course-data
        (if (not (is-eq (map-get? enrollments { course-id: course-id, student: tx-sender }) none))
          ERR-ALREADY-ENROLLED
          (if (>= (get enrolled-count course-data) (get max-students course-data))
            ERR-COURSE-FULL
            (if (and (get is-active course-data) (< burn-block-height (get end-block course-data)))
              (if (>= payment (get price course-data))
                (begin
                  (map-set enrollments
                    { course-id: course-id, student: tx-sender }
                    {
                      enrollment-block: burn-block-height,
                      completion-status: false,
                      progress-percentage: u0,
                      payment-received: true
                    }
                  )
                  (map-set courses
                    { course-id: course-id }
                    (merge course-data { enrolled-count: (+ (get enrolled-count course-data) u1) })
                  )
                  (var-set total-revenue (+ (var-get total-revenue) payment))
                  (ok true)
                )
                ERR-INSUFFICIENT-PAYMENT
              )
              ERR-INVALID-COURSE
            )
          )
        )
      ERR-NOT-FOUND
    )
  )
)

;; Update student progress
(define-public (update-progress (course-id uint) (student principal) (progress uint))
  (let ((course (map-get? courses { course-id: course-id }))
        (enrollment (map-get? enrollments { course-id: course-id, student: student })))
    (if (not (is-eq (get instructor course) (some tx-sender)))
      ERR-UNAUTHORIZED
      (match enrollment
        enrollment-data
          (if (> progress u100)
            (ok false)
            (begin
              (map-set enrollments
                { course-id: course-id, student: student }
                (merge enrollment-data { progress-percentage: progress })
              )
              (ok true)
            )
          )
        ERR-NOT-FOUND
      )
    )
  )
)

;; Mark course completion
(define-public (complete-course (course-id uint))
  (let ((enrollment (map-get? enrollments { course-id: course-id, student: tx-sender })))
    (match enrollment
      enrollment-data
        (begin
          (map-set enrollments
            { course-id: course-id, student: tx-sender }
            (merge enrollment-data { completion-status: true, progress-percentage: u100 })
          )
          (ok true)
        )
      ERR-NOT-FOUND
    )
  )
)

;; Add course material
(define-public (add-material (course-id uint) (material-id uint) (title (string-ascii 128)) (url (string-ascii 256)))
  (let ((course (map-get? courses { course-id: course-id })))
    (match course
      course-data
        (if (not (is-eq (get instructor course-data) tx-sender))
          ERR-UNAUTHORIZED
          (begin
            (map-set course-materials
              { course-id: course-id, material-id: material-id }
              {
                title: title,
                url: url,
                upload-block: burn-block-height
              }
            )
            (ok true)
          )
        )
      ERR-NOT-FOUND
    )
  )
)

;; Read-only: Get course details
(define-read-only (get-course (course-id uint))
  (map-get? courses { course-id: course-id })
)

;; Read-only: Get enrollment status
(define-read-only (get-enrollment (course-id uint) (student principal))
  (map-get? enrollments { course-id: course-id, student: student })
)

;; Read-only: Check if student is enrolled
(define-read-only (is-enrolled (course-id uint) (student principal))
  (is-some (map-get? enrollments { course-id: course-id, student: student }))
)

;; Read-only: Get course materials
(define-read-only (get-material (course-id uint) (material-id uint))
  (map-get? course-materials { course-id: course-id, material-id: material-id })
)

;; Read-only: Get total revenue
(define-read-only (get-total-revenue)
  (ok (var-get total-revenue))
)

;; Read-only: Get next course ID
(define-read-only (get-next-course-id)
  (ok (var-get next-course-id))
)
