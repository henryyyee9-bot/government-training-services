;; Government Training Services Smart Contract

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u101))
(define-constant ERR-COURSE-NOT-FOUND (err u102))
(define-constant ERR-ENROLLMENT-NOT-FOUND (err u103))
(define-constant ERR-CERTIFICATION-NOT-FOUND (err u104))
(define-constant ERR-ALREADY-ENROLLED (err u105))

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var next-course-id uint u1)
(define-data-var next-enrollment-id uint u1)
(define-data-var next-certification-id uint u1)

;; Course status constants
(define-constant STATUS-DEVELOPMENT "development")
(define-constant STATUS-ACTIVE "active")
(define-constant STATUS-INACTIVE "inactive")
(define-constant STATUS-ARCHIVED "archived")

;; Data structures
(define-map training-courses
    { course-id: uint }
    {
        course-title: (string-ascii 200),
        course-description: (string-ascii 500),
        instructor: principal,
        government-agency: (string-ascii 200),
        course-duration-hours: uint,
        max-participants: uint,
        current-enrolled: uint,
        compliance-requirements: (string-ascii 300),
        status: (string-ascii 20),
        created-date: uint,
        is-mandatory: bool
    }
)

(define-map course-enrollments
    { enrollment-id: uint }
    {
        course-id: uint,
        participant: principal,
        enrollment-date: uint,
        completion-date: (optional uint),
        progress-percentage: uint,
        attendance-hours: uint,
        final-score: (optional uint),
        is-completed: bool,
        certification-issued: bool
    }
)

(define-map certifications
    { certification-id: uint }
    {
        enrollment-id: uint,
        participant: principal,
        course-id: uint,
        certification-name: (string-ascii 200),
        issue-date: uint,
        expiration-date: uint,
        certification-hash: (string-ascii 100),
        issuing-authority: principal,
        is-valid: bool
    }
)

(define-map training-delivery
    { course-id: uint, session-id: uint }
    {
        session-date: uint,
        session-duration: uint,
        delivery-method: (string-ascii 50),
        location: (string-ascii 200),
        instructor: principal,
        actual-attendance: uint,
        session-notes: (string-ascii 400),
        is-completed: bool
    }
)

(define-map compliance-documentation
    { course-id: uint }
    {
        regulation-reference: (string-ascii 200),
        compliance-standard: (string-ascii 100),
        documentation-hash: (string-ascii 100),
        last-updated: uint,
        next-review-date: uint,
        compliance-officer: principal,
        is-current: bool
    }
)

(define-map participant-profiles
    { participant: principal }
    {
        employee-id: (string-ascii 50),
        department: (string-ascii 100),
        position: (string-ascii 100),
        agency: (string-ascii 200),
        required-training-hours: uint,
        completed-training-hours: uint,
        last-training-date: (optional uint)
    }
)

;; Public functions

;; Create new training course
(define-public (create-course (course-title (string-ascii 200)) (course-description (string-ascii 500))
                             (instructor principal) (government-agency (string-ascii 200))
                             (course-duration-hours uint) (max-participants uint)
                             (compliance-requirements (string-ascii 300)) (is-mandatory bool))
    (let ((course-id (var-get next-course-id)))
        (begin
            (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
            (map-set training-courses
                { course-id: course-id }
                {
                    course-title: course-title,
                    course-description: course-description,
                    instructor: instructor,
                    government-agency: government-agency,
                    course-duration-hours: course-duration-hours,
                    max-participants: max-participants,
                    current-enrolled: u0,
                    compliance-requirements: compliance-requirements,
                    status: STATUS-DEVELOPMENT,
                    created-date: stacks-block-height,
                    is-mandatory: is-mandatory
                }
            )
            (var-set next-course-id (+ course-id u1))
            (ok course-id)
        )
    )
)

;; Enroll participant in course
(define-public (enroll-participant (course-id uint) (participant principal))
    (let ((course-data (unwrap! (map-get? training-courses { course-id: course-id }) ERR-COURSE-NOT-FOUND))
          (enrollment-id (var-get next-enrollment-id)))
        (begin
            (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
            (asserts! (< (get current-enrolled course-data) (get max-participants course-data)) ERR-ALREADY-ENROLLED)
            (map-set course-enrollments
                { enrollment-id: enrollment-id }
                {
                    course-id: course-id,
                    participant: participant,
                    enrollment-date: stacks-block-height,
                    completion-date: none,
                    progress-percentage: u0,
                    attendance-hours: u0,
                    final-score: none,
                    is-completed: false,
                    certification-issued: false
                }
            )
            (map-set training-courses
                { course-id: course-id }
                (merge course-data { current-enrolled: (+ (get current-enrolled course-data) u1) })
            )
            (var-set next-enrollment-id (+ enrollment-id u1))
            (ok enrollment-id)
        )
    )
)

;; Update participant progress
(define-public (update-progress (enrollment-id uint) (progress-percentage uint)
                               (attendance-hours uint) (final-score (optional uint)))
    (let ((enrollment-data (unwrap! (map-get? course-enrollments { enrollment-id: enrollment-id }) ERR-ENROLLMENT-NOT-FOUND)))
        (begin
            (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
            (map-set course-enrollments
                { enrollment-id: enrollment-id }
                (merge enrollment-data {
                    progress-percentage: progress-percentage,
                    attendance-hours: attendance-hours,
                    final-score: final-score,
                    is-completed: (>= progress-percentage u100)
                })
            )
            (ok true)
        )
    )
)

;; Issue certification
(define-public (issue-certification (enrollment-id uint) (certification-name (string-ascii 200))
                                   (expiration-date uint) (certification-hash (string-ascii 100)))
    (let ((enrollment-data (unwrap! (map-get? course-enrollments { enrollment-id: enrollment-id }) ERR-ENROLLMENT-NOT-FOUND))
          (certification-id (var-get next-certification-id)))
        (begin
            (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
            (asserts! (get is-completed enrollment-data) ERR-NOT-AUTHORIZED)
            (map-set certifications
                { certification-id: certification-id }
                {
                    enrollment-id: enrollment-id,
                    participant: (get participant enrollment-data),
                    course-id: (get course-id enrollment-data),
                    certification-name: certification-name,
                    issue-date: stacks-block-height,
                    expiration-date: expiration-date,
                    certification-hash: certification-hash,
                    issuing-authority: tx-sender,
                    is-valid: true
                }
            )
            (map-set course-enrollments
                { enrollment-id: enrollment-id }
                (merge enrollment-data {
                    completion-date: (some stacks-block-height),
                    certification-issued: true
                })
            )
            (var-set next-certification-id (+ certification-id u1))
            (ok certification-id)
        )
    )
)

;; Schedule training delivery
(define-public (schedule-delivery (course-id uint) (session-id uint) (session-date uint)
                                 (session-duration uint) (delivery-method (string-ascii 50))
                                 (location (string-ascii 200)))
    (let ((course-data (unwrap! (map-get? training-courses { course-id: course-id }) ERR-COURSE-NOT-FOUND)))
        (begin
            (asserts! (or (is-eq tx-sender (get instructor course-data))
                         (is-eq tx-sender (var-get contract-owner))) ERR-NOT-AUTHORIZED)
            (map-set training-delivery
                { course-id: course-id, session-id: session-id }
                {
                    session-date: session-date,
                    session-duration: session-duration,
                    delivery-method: delivery-method,
                    location: location,
                    instructor: (get instructor course-data),
                    actual-attendance: u0,
                    session-notes: "",
                    is-completed: false
                }
            )
            (ok true)
        )
    )
)

;; Complete training delivery session
(define-public (complete-session (course-id uint) (session-id uint) (actual-attendance uint)
                                (session-notes (string-ascii 400)))
    (let ((course-data (unwrap! (map-get? training-courses { course-id: course-id }) ERR-COURSE-NOT-FOUND))
          (session-data (unwrap! (map-get? training-delivery { course-id: course-id, session-id: session-id }) ERR-COURSE-NOT-FOUND)))
        (begin
            (asserts! (is-eq tx-sender (get instructor session-data)) ERR-NOT-AUTHORIZED)
            (map-set training-delivery
                { course-id: course-id, session-id: session-id }
                (merge session-data {
                    actual-attendance: actual-attendance,
                    session-notes: session-notes,
                    is-completed: true
                })
            )
            (ok true)
        )
    )
)

;; Update compliance documentation
(define-public (update-compliance-docs (course-id uint) (regulation-reference (string-ascii 200))
                                      (compliance-standard (string-ascii 100)) (documentation-hash (string-ascii 100))
                                      (next-review-date uint))
    (let ((course-data (unwrap! (map-get? training-courses { course-id: course-id }) ERR-COURSE-NOT-FOUND)))
        (begin
            (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
            (map-set compliance-documentation
                { course-id: course-id }
                {
                    regulation-reference: regulation-reference,
                    compliance-standard: compliance-standard,
                    documentation-hash: documentation-hash,
                    last-updated: stacks-block-height,
                    next-review-date: next-review-date,
                    compliance-officer: tx-sender,
                    is-current: true
                }
            )
            (ok true)
        )
    )
)

;; Register participant profile
(define-public (register-participant (participant principal) (employee-id (string-ascii 50))
                                    (department (string-ascii 100)) (position (string-ascii 100))
                                    (agency (string-ascii 200)) (required-training-hours uint))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (map-set participant-profiles
            { participant: participant }
            {
                employee-id: employee-id,
                department: department,
                position: position,
                agency: agency,
                required-training-hours: required-training-hours,
                completed-training-hours: u0,
                last-training-date: none
            }
        )
        (ok true)
    )
)

;; Activate course
(define-public (activate-course (course-id uint))
    (let ((course-data (unwrap! (map-get? training-courses { course-id: course-id }) ERR-COURSE-NOT-FOUND)))
        (begin
            (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
            (map-set training-courses
                { course-id: course-id }
                (merge course-data { status: STATUS-ACTIVE })
            )
            (ok true)
        )
    )
)

;; Read-only functions

;; Get course details
(define-read-only (get-course (course-id uint))
    (map-get? training-courses { course-id: course-id })
)

;; Get enrollment details
(define-read-only (get-enrollment (enrollment-id uint))
    (map-get? course-enrollments { enrollment-id: enrollment-id })
)

;; Get certification details
(define-read-only (get-certification (certification-id uint))
    (map-get? certifications { certification-id: certification-id })
)

;; Get training delivery session
(define-read-only (get-delivery-session (course-id uint) (session-id uint))
    (map-get? training-delivery { course-id: course-id, session-id: session-id })
)

;; Get compliance documentation
(define-read-only (get-compliance-docs (course-id uint))
    (map-get? compliance-documentation { course-id: course-id })
)

;; Get participant profile
(define-read-only (get-participant-profile (participant principal))
    (map-get? participant-profiles { participant: participant })
)

;; Get contract owner
(define-read-only (get-contract-owner)
    (var-get contract-owner)
)


;; title: training-manager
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

