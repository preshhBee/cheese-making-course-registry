;; title: cheese_making_course_registry
;; version: 1.0.0
;; summary: Smart contract for Cheese Making Course Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-ENROLLED u409)
(define-constant ERR-INVALID-COURSE u400)
(define-constant ERR-COURSE-FULL u412)

(define-data-var next-course-id uint u1)
(define-data-var next-student-id uint u1)

(define-map courses
  { course-id: uint }
  {
    title: (string-ascii 100),
    instructor: principal,
    max-students: uint,
    enrolled-count: uint,
    price-in-stx: uint,
    created-at: uint,
    duration-weeks: uint
  }
)

(define-map enrollments
  { student-id: uint }
  {
    student: principal,
    course-id: uint,
    enrolled-at: uint,
    completed: bool
  }
)

(define-map student-courses
  { student: principal, course-id: uint }
  { enrolled: bool }
)

(define-read-only (get-course (course-id uint))
  (map-get? courses { course-id: course-id })
)

(define-read-only (is-enrolled (student principal) (course-id uint))
  (match (map-get? student-courses { student: student, course-id: course-id })
    enrollment (ok (get enrolled enrollment))
    (ok false)
  )
)

(define-read-only (get-course-availability (course-id uint))
  (match (map-get? courses { course-id: course-id })
    course
      (ok {
        available-slots: (- (get max-students course) (get enrolled-count course)),
        enrolled: (get enrolled-count course),
        max: (get max-students course)
      })
    (err ERR-NOT-FOUND)
  )
)

(define-public (create-course
  (title (string-ascii 100))
  (max-students uint)
  (price-in-stx uint)
  (duration-weeks uint)
)
  (let ((new-course-id (var-get next-course-id)))
    (map-set courses
      { course-id: new-course-id }
      {
        title: title,
        instructor: tx-sender,
        max-students: max-students,
        enrolled-count: u0,
        price-in-stx: price-in-stx,
        created-at: burn-block-height,
        duration-weeks: duration-weeks
      }
    )
    (var-set next-course-id (+ new-course-id u1))
    (ok new-course-id)
  )
)

(define-public (enroll-student (course-id uint))
  (let ((student-id (var-get next-student-id)))
    (match (map-get? courses { course-id: course-id })
      course
        (if (>= (get enrolled-count course) (get max-students course))
          (err ERR-COURSE-FULL)
          (begin
            (map-set student-courses
              { student: tx-sender, course-id: course-id }
              { enrolled: true }
            )
            (map-set enrollments
              { student-id: student-id }
              {
                student: tx-sender,
                course-id: course-id,
                enrolled-at: burn-block-height,
                completed: false
              }
            )
            (map-set courses
              { course-id: course-id }
              (merge course { enrolled-count: (+ (get enrolled-count course) u1) })
            )
            (var-set next-student-id (+ student-id u1))
            (ok student-id)
          )
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (mark-course-completed (student-id uint))
  (match (map-get? enrollments { student-id: student-id })
    enrollment
      (if (is-eq (get student enrollment) tx-sender)
        (begin
          (map-set enrollments
            { student-id: student-id }
            (merge enrollment { completed: true })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (update-course-price
  (course-id uint)
  (new-price uint)
)
  (match (map-get? courses { course-id: course-id })
    course
      (if (is-eq (get instructor course) tx-sender)
        (begin
          (map-set courses
            { course-id: course-id }
            (merge course { price-in-stx: new-price })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    (err ERR-NOT-FOUND)
  )
)
