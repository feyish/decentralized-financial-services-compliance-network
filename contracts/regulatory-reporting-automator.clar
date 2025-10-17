;; Regulatory Reporting Automator
;; Automate financial regulatory reporting and compliance documentation,
;; generate required reports, track submission deadlines, ensure accuracy,
;; and maintain regulatory compliance

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INVALID-DATA (err u102))
(define-constant ERR-ALREADY-EXISTS (err u103))
(define-constant ERR-DEADLINE-PASSED (err u104))
(define-constant ERR-REPORT-SUBMITTED (err u105))
(define-constant MAX-DEADLINE-EXTENSION u30) ;; days
(define-constant MIN-REPORT-SIZE u10)
(define-constant MAX-REPORT-SIZE u10000)

;; Data Variables
(define-data-var report-counter uint u0)
(define-data-var total-reports-submitted uint u0)
(define-data-var compliance-score uint u100)
(define-data-var last-audit-date uint u0)
(define-data-var system-enabled bool true)

;; Data Maps
(define-map regulatory-reports
    { report-id: uint }
    {
        reporter: principal,
        report-type: (string-ascii 50),
        content-hash: (buff 32),
        submission-deadline: uint,
        submission-date: (optional uint),
        status: (string-ascii 20),
        compliance-level: uint,
        audit-required: bool,
        created-at: uint,
        updated-at: uint
    }
)

(define-map compliance-rules
    { rule-id: uint }
    {
        rule-name: (string-ascii 100),
        description: (string-ascii 500),
        mandatory: bool,
        penalty-score: uint,
        effective-date: uint,
        expiry-date: (optional uint),
        created-by: principal
    }
)

(define-map reporter-profiles
    { reporter: principal }
    {
        name: (string-ascii 100),
        organization: (string-ascii 100),
        compliance-rating: uint,
        total-reports: uint,
        successful-reports: uint,
        registration-date: uint,
        last-activity: uint,
        is-active: bool
    }
)

(define-map deadline-extensions
    { report-id: uint }
    {
        original-deadline: uint,
        extended-deadline: uint,
        extension-reason: (string-ascii 200),
        granted-by: principal,
        granted-at: uint
    }
)

(define-map audit-trails
    { audit-id: uint }
    {
        report-id: uint,
        auditor: principal,
        audit-result: (string-ascii 20),
        findings: (string-ascii 1000),
        recommendations: (string-ascii 1000),
        audit-date: uint,
        follow-up-required: bool
    }
)

;; Public Functions

;; Register a new reporter
(define-public (register-reporter (name (string-ascii 100)) (organization (string-ascii 100)))
    (let (
        (reporter tx-sender)
        (current-time burn-block-height)
    )
        (asserts! (var-get system-enabled) ERR-UNAUTHORIZED)
        (asserts! (is-none (map-get? reporter-profiles { reporter: reporter })) ERR-ALREADY-EXISTS)
        (asserts! (> (len name) u0) ERR-INVALID-DATA)
        (asserts! (> (len organization) u0) ERR-INVALID-DATA)
        
        (map-set reporter-profiles { reporter: reporter } {
            name: name,
            organization: organization,
            compliance-rating: u100,
            total-reports: u0,
            successful-reports: u0,
            registration-date: current-time,
            last-activity: current-time,
            is-active: true
        })
        (ok reporter)
    )
)

;; Create a new regulatory report
(define-public (create-report 
    (report-type (string-ascii 50))
    (content-hash (buff 32))
    (deadline-days uint)
    (compliance-level uint)
    (audit-required bool)
)
    (let (
        (reporter tx-sender)
        (report-id (+ (var-get report-counter) u1))
        (current-time burn-block-height)
        (deadline (+ current-time (* deadline-days u86400))) ;; days to seconds
        (reporter-profile (unwrap! (map-get? reporter-profiles { reporter: reporter }) ERR-UNAUTHORIZED))
    )
        (asserts! (var-get system-enabled) ERR-UNAUTHORIZED)
        (asserts! (get is-active reporter-profile) ERR-UNAUTHORIZED)
        (asserts! (> (len report-type) u0) ERR-INVALID-DATA)
        (asserts! (and (>= compliance-level u1) (<= compliance-level u100)) ERR-INVALID-DATA)
        (asserts! (> deadline-days u0) ERR-INVALID-DATA)
        
        (map-set regulatory-reports { report-id: report-id } {
            reporter: reporter,
            report-type: report-type,
            content-hash: content-hash,
            submission-deadline: deadline,
            submission-date: none,
            status: "pending",
            compliance-level: compliance-level,
            audit-required: audit-required,
            created-at: current-time,
            updated-at: current-time
        })
        
        ;; Update counters and reporter profile
        (var-set report-counter report-id)
        (map-set reporter-profiles { reporter: reporter }
            (merge reporter-profile {
                total-reports: (+ (get total-reports reporter-profile) u1),
                last-activity: current-time
            })
        )
        (ok report-id)
    )
)

;; Submit a completed report
(define-public (submit-report (report-id uint))
    (let (
        (reporter tx-sender)
        (current-time burn-block-height)
        (report (unwrap! (map-get? regulatory-reports { report-id: report-id }) ERR-NOT-FOUND))
        (reporter-profile (unwrap! (map-get? reporter-profiles { reporter: reporter }) ERR-UNAUTHORIZED))
    )
        (asserts! (var-get system-enabled) ERR-UNAUTHORIZED)
        (asserts! (is-eq (get reporter report) reporter) ERR-UNAUTHORIZED)
        (asserts! (is-eq (get status report) "pending") ERR-REPORT-SUBMITTED)
        (asserts! (<= current-time (get submission-deadline report)) ERR-DEADLINE-PASSED)
        
        ;; Update report status
        (map-set regulatory-reports { report-id: report-id }
            (merge report {
                submission-date: (some current-time),
                status: "submitted",
                updated-at: current-time
            })
        )
        
        ;; Update statistics
        (var-set total-reports-submitted (+ (var-get total-reports-submitted) u1))
        (map-set reporter-profiles { reporter: reporter }
            (merge reporter-profile {
                successful-reports: (+ (get successful-reports reporter-profile) u1),
                last-activity: current-time
            })
        )
        
        (ok true)
    )
)

;; Request deadline extension
(define-public (request-deadline-extension 
    (report-id uint)
    (extension-days uint)
    (reason (string-ascii 200))
)
    (let (
        (reporter tx-sender)
        (current-time burn-block-height)
        (report (unwrap! (map-get? regulatory-reports { report-id: report-id }) ERR-NOT-FOUND))
        (new-deadline (+ (get submission-deadline report) (* extension-days u86400)))
    )
        (asserts! (var-get system-enabled) ERR-UNAUTHORIZED)
        (asserts! (is-eq (get reporter report) reporter) ERR-UNAUTHORIZED)
        (asserts! (is-eq (get status report) "pending") ERR-REPORT-SUBMITTED)
        (asserts! (<= extension-days MAX-DEADLINE-EXTENSION) ERR-INVALID-DATA)
        (asserts! (> (len reason) u0) ERR-INVALID-DATA)
        (asserts! (is-none (map-get? deadline-extensions { report-id: report-id })) ERR-ALREADY-EXISTS)
        
        ;; Grant extension (simplified approval process)
        (map-set deadline-extensions { report-id: report-id } {
            original-deadline: (get submission-deadline report),
            extended-deadline: new-deadline,
            extension-reason: reason,
            granted-by: CONTRACT-OWNER,
            granted-at: current-time
        })
        
        ;; Update report deadline
        (map-set regulatory-reports { report-id: report-id }
            (merge report {
                submission-deadline: new-deadline,
                updated-at: current-time
            })
        )
        
        (ok new-deadline)
    )
)

;; Create compliance rule
(define-public (create-compliance-rule
    (rule-name (string-ascii 100))
    (description (string-ascii 500))
    (mandatory bool)
    (penalty-score uint)
    (effective-days uint)
    (expiry-days (optional uint))
)
    (let (
        (rule-id (+ (var-get report-counter) u1))
        (current-time burn-block-height)
        (effective-date (+ current-time (* effective-days u86400)))
        (expiry-date (match expiry-days
            some-days (some (+ current-time (* some-days u86400)))
            none
        ))
    )
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
        (asserts! (var-get system-enabled) ERR-UNAUTHORIZED)
        (asserts! (> (len rule-name) u0) ERR-INVALID-DATA)
        (asserts! (> (len description) u0) ERR-INVALID-DATA)
        (asserts! (<= penalty-score u100) ERR-INVALID-DATA)
        
        (map-set compliance-rules { rule-id: rule-id } {
            rule-name: rule-name,
            description: description,
            mandatory: mandatory,
            penalty-score: penalty-score,
            effective-date: effective-date,
            expiry-date: expiry-date,
            created-by: tx-sender
        })
        
        (ok rule-id)
    )
)

;; Admin function to toggle system status
(define-public (toggle-system-status)
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
        (var-set system-enabled (not (var-get system-enabled)))
        (ok (var-get system-enabled))
    )
)

;; Read-only Functions

;; Get report details
(define-read-only (get-report (report-id uint))
    (map-get? regulatory-reports { report-id: report-id })
)

;; Get reporter profile
(define-read-only (get-reporter-profile (reporter principal))
    (map-get? reporter-profiles { reporter: reporter })
)

;; Get compliance rule
(define-read-only (get-compliance-rule (rule-id uint))
    (map-get? compliance-rules { rule-id: rule-id })
)

;; Get deadline extension details
(define-read-only (get-deadline-extension (report-id uint))
    (map-get? deadline-extensions { report-id: report-id })
)

;; Get system statistics
(define-read-only (get-system-stats)
    {
        total-reports: (var-get report-counter),
        submitted-reports: (var-get total-reports-submitted),
        compliance-score: (var-get compliance-score),
        last-audit-date: (var-get last-audit-date),
        system-enabled: (var-get system-enabled)
    }
)

;; Check if report is overdue
(define-read-only (is-report-overdue (report-id uint))
    (match (map-get? regulatory-reports { report-id: report-id })
        some-report (let (
            (current-time burn-block-height)
            (deadline (get submission-deadline some-report))
            (status (get status some-report))
        )
            (and (is-eq status "pending") (> current-time deadline))
        )
        false
    )
)

;; Calculate reporter compliance rating
(define-read-only (calculate-compliance-rating (reporter principal))
    (match (map-get? reporter-profiles { reporter: reporter })
        some-profile (let (
            (total (get total-reports some-profile))
            (successful (get successful-reports some-profile))
        )
            (if (is-eq total u0)
                u100
                (/ (* successful u100) total)
            )
        )
        u0
    )
)

;; Private Functions

;; Update compliance score based on successful submissions
(define-private (update-compliance-score)
    (let (
        (total (var-get report-counter))
        (submitted (var-get total-reports-submitted))
    )
        (if (> total u0)
            (var-set compliance-score (/ (* submitted u100) total))
            (var-set compliance-score u100)
        )
    )
)

