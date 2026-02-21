;; title: music_school_enrollment_registry
;; version: 1.0.0
;; summary: Smart contract for Music School Enrollment Registry

;; Error codes
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-ENROLLED u409)
(define-constant ERR-INACTIVE-COURSE u410)

;; Data structures
(define-map students
  { student-id: uint }
  {
    name: (string-ascii 100),
    email: (string-ascii 100),
    enrolled-courses: (list 20 uint),
    registration-date: uint,
    active: bool
  }
)

(define-map courses
  { course-id: uint }
  {
    title: (string-ascii 100),
    instructor: (string-ascii 100),
    max-students: uint,
    current-enrollment: uint,
    active: bool,
    created-at: uint
  }
)

(define-map enrollments
  { student-id: uint, course-id: uint }
  {
    enrolled-at: uint,
    completed: bool,
    grade: (string-ascii 2)
  }
)

(define-data-var next-student-id uint u1)
(define-data-var next-course-id uint u1)
(define-data-var school-admin principal tx-sender)

;; Register a new student
(define-public (register-student (name (string-ascii 100)) (email (string-ascii 100)))
  (let ((student-id (var-get next-student-id)))
    (map-set students
      { student-id: student-id }
      {
        name: name,
        email: email,
        enrolled-courses: (list),
        registration-date: burn-block-height,
        active: true
      }
    )
    (var-set next-student-id (+ student-id u1))
    (ok student-id)
  )
)

;; Create a new course
(define-public (create-course (title (string-ascii 100)) (instructor (string-ascii 100)) (max-students uint))
  (if (not (is-eq tx-sender (var-get school-admin)))
    (err ERR-UNAUTHORIZED)
    (let ((course-id (var-get next-course-id)))
      (map-set courses
        { course-id: course-id }
        {
          title: title,
          instructor: instructor,
          max-students: max-students,
          current-enrollment: u0,
          active: true,
          created-at: burn-block-height
        }
      )
      (var-set next-course-id (+ course-id u1))
      (ok course-id)
    )
  )
)

;; Enroll student in course
(define-public (enroll-in-course (student-id uint) (course-id uint))
  (let (
    (student (map-get? students { student-id: student-id }))
    (course (map-get? courses { course-id: course-id }))
  )
    (if (is-none student)
      (err ERR-NOT-FOUND)
      (if (is-none course)
        (err ERR-NOT-FOUND)
        (if (not (get active (unwrap-panic course)))
          (err ERR-INACTIVE-COURSE)
          (if (>= (get current-enrollment (unwrap-panic course)) (get max-students (unwrap-panic course)))
            (err ERR-INVALID-INPUT)
            (let ((enrollment-record (map-get? enrollments { student-id: student-id, course-id: course-id })))
              (if (is-some enrollment-record)
                (err ERR-ALREADY-ENROLLED)
                (begin
                  (map-set enrollments
                    { student-id: student-id, course-id: course-id }
                    { enrolled-at: burn-block-height, completed: false, grade: "" }
                  )
                  (map-set courses
                    { course-id: course-id }
                    (merge (unwrap-panic course) { current-enrollment: (+ (get current-enrollment (unwrap-panic course)) u1) })
                  )
                  (ok true)
                )
              )
            )
          )
        )
      )
    )
  )
)

;; Get student details
(define-read-only (get-student (student-id uint))
  (map-get? students { student-id: student-id })
)

;; Get course details
(define-read-only (get-course (course-id uint))
  (map-get? courses { course-id: course-id })
)

;; Get enrollment status
(define-read-only (get-enrollment-status (student-id uint) (course-id uint))
  (map-get? enrollments { student-id: student-id, course-id: course-id })
)

;; Deactivate student account
(define-public (deactivate-student (student-id uint))
  (let ((student (map-get? students { student-id: student-id })))
    (if (is-none student)
      (err ERR-NOT-FOUND)
      (begin
        (map-set students
          { student-id: student-id }
          (merge (unwrap-panic student) { active: false })
        )
        (ok true)
      )
    )
  )
)
