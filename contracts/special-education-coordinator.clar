;; Special Education Coordinator Contract
;; Develop IEPs, schedule therapy sessions, track accommodations, monitor progress, ensure IDEA compliance

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))

(define-data-var total-students uint u0)
(define-data-var total-ieps uint u0)
(define-data-var total-therapy-sessions uint u0)

(define-map students
    principal
    {
        student-name: (string-ascii 50),
        grade-level: uint,
        disability-category: (string-ascii 30),
        enrolled-at: uint,
        has-active-iep: bool
    }
)

(define-map ieps
    {student: principal, iep-id: uint}
    {
        created-at: uint,
        start-date: uint,
        end-date: uint,
        goals-count: uint,
        accommodations-count: uint,
        is-active: bool,
        last-review: uint
    }
)

(define-map student-iep-count principal uint)

(define-map accommodations
    {student: principal, accommodation-id: uint}
    {
        accommodation-type: (string-ascii 30),
        description: (string-ascii 100),
        implemented: bool,
        created-at: uint
    }
)

(define-map student-accommodation-count principal uint)

(define-map therapy-sessions
    {student: principal, session-id: uint}
    {
        therapy-type: (string-ascii 30),
        therapist: principal,
        scheduled-date: uint,
        duration: uint,
        completed: bool,
        notes: (string-ascii 100)
    }
)

(define-map student-session-count principal uint)

(define-map progress-reports
    {student: principal, report-id: uint}
    {
        reporting-period: (string-ascii 20),
        created-at: uint,
        goals-met: uint,
        goals-in-progress: uint,
        overall-progress: (string-ascii 20)
    }
)

(define-map student-report-count principal uint)

(define-map compliance-records
    principal
    {
        last-evaluation: uint,
        meetings-held: uint,
        idea-compliant: bool,
        next-review-due: uint
    }
)

;; Read-only functions
(define-read-only (get-student (student principal))
    (ok (map-get? students student))
)

(define-read-only (get-iep (student principal) (iep-id uint))
    (ok (map-get? ieps {student: student, iep-id: iep-id}))
)

(define-read-only (get-accommodation (student principal) (accommodation-id uint))
    (ok (map-get? accommodations {student: student, accommodation-id: accommodation-id}))
)

(define-read-only (get-therapy-session (student principal) (session-id uint))
    (ok (map-get? therapy-sessions {student: student, session-id: session-id}))
)

(define-read-only (get-progress-report (student principal) (report-id uint))
    (ok (map-get? progress-reports {student: student, report-id: report-id}))
)

(define-read-only (get-compliance-record (student principal))
    (ok (map-get? compliance-records student))
)

(define-read-only (get-total-students)
    (ok (var-get total-students))
)

;; Public functions
(define-public (register-student
    (student principal)
    (student-name (string-ascii 50))
    (grade-level uint)
    (disability-category (string-ascii 30))
    )
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-none (map-get? students student)) err-already-exists)
        (map-set students student
            {
                student-name: student-name,
                grade-level: grade-level,
                disability-category: disability-category,
                enrolled-at: stacks-block-height,
                has-active-iep: false
            }
        )
        (map-set student-iep-count student u0)
        (map-set student-accommodation-count student u0)
        (map-set student-session-count student u0)
        (map-set student-report-count student u0)
        (map-set compliance-records student
            {
                last-evaluation: stacks-block-height,
                meetings-held: u0,
                idea-compliant: true,
                next-review-due: (+ stacks-block-height u365)
            }
        )
        (var-set total-students (+ (var-get total-students) u1))
        (ok true)
    )
)

(define-public (create-iep
    (student principal)
    (start-date uint)
    (end-date uint)
    (goals-count uint)
    (accommodations-count uint)
    )
    (let
        (
            (student-data (unwrap! (map-get? students student) err-not-found))
            (iep-count (default-to u0 (map-get? student-iep-count student)))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set ieps
            {student: student, iep-id: iep-count}
            {
                created-at: stacks-block-height,
                start-date: start-date,
                end-date: end-date,
                goals-count: goals-count,
                accommodations-count: accommodations-count,
                is-active: true,
                last-review: stacks-block-height
            }
        )
        (map-set students student
            (merge student-data {has-active-iep: true})
        )
        (map-set student-iep-count student (+ iep-count u1))
        (var-set total-ieps (+ (var-get total-ieps) u1))
        (ok iep-count)
    )
)

(define-public (add-accommodation
    (student principal)
    (accommodation-type (string-ascii 30))
    (description (string-ascii 100))
    )
    (let
        (
            (accommodation-count (default-to u0 (map-get? student-accommodation-count student)))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-some (map-get? students student)) err-not-found)
        (map-set accommodations
            {student: student, accommodation-id: accommodation-count}
            {
                accommodation-type: accommodation-type,
                description: description,
                implemented: false,
                created-at: stacks-block-height
            }
        )
        (map-set student-accommodation-count student (+ accommodation-count u1))
        (ok accommodation-count)
    )
)

(define-public (schedule-therapy-session
    (student principal)
    (therapy-type (string-ascii 30))
    (therapist principal)
    (scheduled-date uint)
    (duration uint)
    )
    (let
        (
            (session-count (default-to u0 (map-get? student-session-count student)))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-some (map-get? students student)) err-not-found)
        (map-set therapy-sessions
            {student: student, session-id: session-count}
            {
                therapy-type: therapy-type,
                therapist: therapist,
                scheduled-date: scheduled-date,
                duration: duration,
                completed: false,
                notes: ""
            }
        )
        (map-set student-session-count student (+ session-count u1))
        (var-set total-therapy-sessions (+ (var-get total-therapy-sessions) u1))
        (ok session-count)
    )
)

(define-public (complete-therapy-session
    (student principal)
    (session-id uint)
    (notes (string-ascii 100))
    )
    (let
        (
            (session-data (unwrap! (map-get? therapy-sessions {student: student, session-id: session-id}) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set therapy-sessions
            {student: student, session-id: session-id}
            (merge session-data {
                completed: true,
                notes: notes
            })
        )
        (ok true)
    )
)

(define-public (create-progress-report
    (student principal)
    (reporting-period (string-ascii 20))
    (goals-met uint)
    (goals-in-progress uint)
    (overall-progress (string-ascii 20))
    )
    (let
        (
            (report-count (default-to u0 (map-get? student-report-count student)))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-some (map-get? students student)) err-not-found)
        (map-set progress-reports
            {student: student, report-id: report-count}
            {
                reporting-period: reporting-period,
                created-at: stacks-block-height,
                goals-met: goals-met,
                goals-in-progress: goals-in-progress,
                overall-progress: overall-progress
            }
        )
        (map-set student-report-count student (+ report-count u1))
        (ok report-count)
    )
)

(define-public (update-compliance-status
    (student principal)
    (meetings-held uint)
    (idea-compliant bool)
    )
    (let
        (
            (compliance-data (unwrap! (map-get? compliance-records student) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set compliance-records student
            (merge compliance-data {
                last-evaluation: stacks-block-height,
                meetings-held: meetings-held,
                idea-compliant: idea-compliant,
                next-review-due: (+ stacks-block-height u365)
            })
        )
        (ok true)
    )
)

