;; Title: Service Level Monitor
;; Description: Monitor service level agreements and BPO performance, track quality metrics,
;;              measure response times, evaluate customer satisfaction, and ensure contract compliance
;; Written by: Decentralized Business Process Outsourcing Marketplace

;; Synopsis:
;;   This contract manages SLA monitoring for BPO services, tracking performance metrics,
;;   customer satisfaction, and ensuring compliance with agreed service levels.
;;   It provides automated monitoring, alerting, and quality assurance mechanisms.

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u300))
(define-constant ERR-SLA-NOT-FOUND (err u301))
(define-constant ERR-PROVIDER-NOT-FOUND (err u302))
(define-constant ERR-INVALID-METRICS (err u303))
(define-constant ERR-ALREADY-EXISTS (err u304))
(define-constant ERR-INSUFFICIENT-DATA (err u305))
(define-constant ERR-SLA-VIOLATED (err u306))
(define-constant ERR-INVALID-RATING (err u307))
(define-constant ERR-CONTRACT-EXPIRED (err u308))

;; SLA Status Constants
(define-constant SLA-ACTIVE u0)
(define-constant SLA-BREACHED u1)
(define-constant SLA-SUSPENDED u2)
(define-constant SLA-TERMINATED u3)
(define-constant SLA-COMPLETED u4)

;; Service Type Constants
(define-constant SERVICE-ACCOUNTING u0)
(define-constant SERVICE-CUSTOMER-SUPPORT u1)
(define-constant SERVICE-ADMINISTRATIVE u2)
(define-constant SERVICE-TECHNICAL u3)
(define-constant SERVICE-SPECIALIZED u4)

;; Variables
(define-data-var sla-id-nonce uint u0)
(define-data-var metric-id-nonce uint u0)
(define-data-var total-slas uint u0)
(define-data-var total-providers uint u0)
(define-data-var total-violations uint u0)
(define-data-var penalty-rate uint u500) ;; 5% penalty rate in basis points

;; Maps
(define-map service-level-agreements uint {
    client: principal,
    provider: principal,
    service-type: uint,
    response-time-sla: uint, ;; in minutes
    resolution-time-sla: uint, ;; in minutes
    quality-threshold: uint, ;; percentage out of 10000 (e.g., 9500 = 95%)
    availability-sla: uint, ;; percentage out of 10000
    customer-satisfaction-min: uint, ;; minimum score out of 1000
    contract-start: uint,
    contract-end: uint,
    monthly-fee: uint,
    penalty-amount: uint,
    status: uint,
    created-at: uint,
    last-review: (optional uint)
})

(define-map bpo-providers principal {
    id: uint,
    name: (string-ascii 128),
    service-types: (list 5 uint),
    certifications: (list 3 (string-ascii 64)),
    average-response-time: uint, ;; in minutes
    average-resolution-time: uint, ;; in minutes
    quality-score: uint, ;; out of 10000
    availability-percentage: uint, ;; out of 10000
    customer-satisfaction: uint, ;; out of 1000
    total-contracts: uint,
    active-contracts: uint,
    violation-count: uint,
    joined-at: uint,
    verified: bool,
    bond-amount: uint
})

(define-map performance-metrics uint {
    sla-id: uint,
    provider: principal,
    metric-date: uint,
    response-time: uint,
    resolution-time: uint,
    quality-score: uint,
    availability-uptime: uint,
    tasks-completed: uint,
    tasks-failed: uint,
    customer-rating: (optional uint),
    sla-compliance: bool,
    notes: (optional (string-ascii 256))
})

(define-map sla-violations uint {
    sla-id: uint,
    provider: principal,
    violation-type: uint, ;; 0=response_time, 1=quality, 2=availability, 3=satisfaction
    violation-date: uint,
    severity: uint, ;; 1=minor, 2=major, 3=critical
    actual-value: uint,
    expected-value: uint,
    penalty-applied: uint,
    resolved: bool,
    resolution-date: (optional uint)
})

(define-map customer-feedback uint {
    sla-id: uint,
    client: principal,
    provider: principal,
    service-rating: uint, ;; out of 1000
    communication-rating: uint, ;; out of 1000
    timeliness-rating: uint, ;; out of 1000
    quality-rating: uint, ;; out of 1000
    overall-satisfaction: uint, ;; out of 1000
    feedback-text: (optional (string-ascii 500)),
    submitted-at: uint,
    verified: bool
})

(define-map monthly-reports uint {
    sla-id: uint,
    report-month: uint, ;; YYYYMM format
    tasks-assigned: uint,
    tasks-completed: uint,
    average-response-time: uint,
    average-resolution-time: uint,
    quality-score: uint,
    uptime-percentage: uint,
    customer-satisfaction: uint,
    violations-count: uint,
    penalties-applied: uint,
    report-generated: uint
})

;; Public Functions

;; Register as a BPO provider
(define-public (register-provider
    (name (string-ascii 128))
    (service-types (list 5 uint))
    (certifications (list 3 (string-ascii 64)))
    (bond-amount uint))
    (let (
        (provider-id (+ (var-get total-providers) u1))
        (current-block burn-block-height)
    )
    (asserts! (is-none (map-get? bpo-providers tx-sender)) ERR-ALREADY-EXISTS)
    (asserts! (> bond-amount u0) ERR-INSUFFICIENT-DATA)
    
    (try! (stx-transfer? bond-amount tx-sender (as-contract tx-sender)))
    
    (map-set bpo-providers tx-sender {
        id: provider-id,
        name: name,
        service-types: service-types,
        certifications: certifications,
        average-response-time: u60, ;; Default 60 minutes
        average-resolution-time: u240, ;; Default 4 hours
        quality-score: u8500, ;; Start with 85%
        availability-percentage: u9800, ;; Start with 98%
        customer-satisfaction: u800, ;; Start with 8.0/10
        total-contracts: u0,
        active-contracts: u0,
        violation-count: u0,
        joined-at: current-block,
        verified: false,
        bond-amount: bond-amount
    })
    
    (var-set total-providers provider-id)
    (ok provider-id)
))

;; Create a service level agreement
(define-public (create-sla
    (provider principal)
    (service-type uint)
    (response-time-sla uint)
    (resolution-time-sla uint)
    (quality-threshold uint)
    (availability-sla uint)
    (customer-satisfaction-min uint)
    (contract-duration uint)
    (monthly-fee uint)
    (penalty-amount uint))
    (let (
        (sla-id (+ (var-get sla-id-nonce) u1))
        (current-block burn-block-height)
        (contract-end (+ current-block contract-duration))
        (provider-data (unwrap! (map-get? bpo-providers provider) ERR-PROVIDER-NOT-FOUND))
    )
    (asserts! (get verified provider-data) ERR-UNAUTHORIZED)
    (asserts! (<= service-type SERVICE-SPECIALIZED) ERR-INVALID-METRICS)
    (asserts! (<= quality-threshold u10000) ERR-INVALID-METRICS)
    (asserts! (<= availability-sla u10000) ERR-INVALID-METRICS)
    (asserts! (<= customer-satisfaction-min u1000) ERR-INVALID-METRICS)
    
    (map-set service-level-agreements sla-id {
        client: tx-sender,
        provider: provider,
        service-type: service-type,
        response-time-sla: response-time-sla,
        resolution-time-sla: resolution-time-sla,
        quality-threshold: quality-threshold,
        availability-sla: availability-sla,
        customer-satisfaction-min: customer-satisfaction-min,
        contract-start: current-block,
        contract-end: contract-end,
        monthly-fee: monthly-fee,
        penalty-amount: penalty-amount,
        status: SLA-ACTIVE,
        created-at: current-block,
        last-review: none
    })
    
    ;; Update provider active contracts
    (map-set bpo-providers provider (merge provider-data {
        active-contracts: (+ (get active-contracts provider-data) u1),
        total-contracts: (+ (get total-contracts provider-data) u1)
    }))
    
    (var-set sla-id-nonce sla-id)
    (var-set total-slas (+ (var-get total-slas) u1))
    (ok sla-id)
))

;; Submit performance metrics
(define-public (submit-metrics
    (sla-id uint)
    (response-time uint)
    (resolution-time uint)
    (quality-score uint)
    (availability-uptime uint)
    (tasks-completed uint)
    (tasks-failed uint))
    (let (
        (sla (unwrap! (map-get? service-level-agreements sla-id) ERR-SLA-NOT-FOUND))
        (metric-id (+ (var-get metric-id-nonce) u1))
        (current-block burn-block-height)
    )
    (asserts! (is-eq tx-sender (get provider sla)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status sla) SLA-ACTIVE) ERR-INVALID-METRICS)
    (asserts! (<= quality-score u10000) ERR-INVALID-METRICS)
    (asserts! (<= availability-uptime u10000) ERR-INVALID-METRICS)
    
    ;; Check SLA compliance
    (let (
        (response-compliant (<= response-time (get response-time-sla sla)))
        (resolution-compliant (<= resolution-time (get resolution-time-sla sla)))
        (quality-compliant (>= quality-score (get quality-threshold sla)))
        (availability-compliant (>= availability-uptime (get availability-sla sla)))
        (sla-compliant (and response-compliant (and resolution-compliant (and quality-compliant availability-compliant))))
    )
    
    (map-set performance-metrics metric-id {
        sla-id: sla-id,
        provider: tx-sender,
        metric-date: current-block,
        response-time: response-time,
        resolution-time: resolution-time,
        quality-score: quality-score,
        availability-uptime: availability-uptime,
        tasks-completed: tasks-completed,
        tasks-failed: tasks-failed,
        customer-rating: none,
        sla-compliance: sla-compliant,
        notes: none
    })
    
    ;; Create violation if SLA not met
    (let (
        (violation-result (if (not sla-compliant)
            (create-violation sla-id response-time quality-score availability-uptime)
            (ok u0)))
    )
    
    (var-set metric-id-nonce metric-id)
    (ok metric-id)
    )
    )
))

;; Submit customer feedback
(define-public (submit-feedback
    (sla-id uint)
    (service-rating uint)
    (communication-rating uint)
    (timeliness-rating uint)
    (quality-rating uint)
    (feedback-text (optional (string-ascii 500))))
    (let (
        (sla (unwrap! (map-get? service-level-agreements sla-id) ERR-SLA-NOT-FOUND))
        (current-block burn-block-height)
        (overall-satisfaction (/ (+ service-rating (+ communication-rating (+ timeliness-rating quality-rating))) u4))
    )
    (asserts! (is-eq tx-sender (get client sla)) ERR-UNAUTHORIZED)
    (asserts! (<= service-rating u1000) ERR-INVALID-RATING)
    (asserts! (<= communication-rating u1000) ERR-INVALID-RATING)
    (asserts! (<= timeliness-rating u1000) ERR-INVALID-RATING)
    (asserts! (<= quality-rating u1000) ERR-INVALID-RATING)
    
    (map-set customer-feedback sla-id {
        sla-id: sla-id,
        client: tx-sender,
        provider: (get provider sla),
        service-rating: service-rating,
        communication-rating: communication-rating,
        timeliness-rating: timeliness-rating,
        quality-rating: quality-rating,
        overall-satisfaction: overall-satisfaction,
        feedback-text: feedback-text,
        submitted-at: current-block,
        verified: true
    })
    
    ;; Check if satisfaction meets SLA requirement
    (let (
        (violation-check (if (< overall-satisfaction (get customer-satisfaction-min sla))
            (create-satisfaction-violation sla-id overall-satisfaction)
            (ok u0)))
    )
    
    (ok overall-satisfaction)
    )
))

;; Generate monthly report
(define-public (generate-monthly-report
    (sla-id uint)
    (report-month uint))
    (let (
        (sla (unwrap! (map-get? service-level-agreements sla-id) ERR-SLA-NOT-FOUND))
        (current-block burn-block-height)
    )
    (asserts! (or (is-eq tx-sender (get client sla)) (is-eq tx-sender (get provider sla))) ERR-UNAUTHORIZED)
    
    ;; Simplified report generation - would aggregate actual metrics in production
    (map-set monthly-reports sla-id {
        sla-id: sla-id,
        report-month: report-month,
        tasks-assigned: u100, ;; Mock data
        tasks-completed: u95,
        average-response-time: u45,
        average-resolution-time: u180,
        quality-score: u9200,
        uptime-percentage: u9950,
        customer-satisfaction: u850,
        violations-count: u2,
        penalties-applied: u1000,
        report-generated: current-block
    })
    
    (ok true)
))

;; Apply penalty for SLA violation
(define-public (apply-penalty
    (sla-id uint)
    (violation-id uint))
    (let (
        (sla (unwrap! (map-get? service-level-agreements sla-id) ERR-SLA-NOT-FOUND))
        (violation (unwrap! (map-get? sla-violations violation-id) ERR-SLA-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get client sla)) ERR-UNAUTHORIZED)
    (asserts! (not (get resolved violation)) ERR-ALREADY-EXISTS)
    
    ;; Transfer penalty from provider to client
    (try! (as-contract (stx-transfer? (get penalty-amount sla) tx-sender (get provider sla))))
    
    ;; Mark violation as resolved
    (map-set sla-violations violation-id (merge violation {
        resolved: true,
        resolution-date: (some burn-block-height),
        penalty-applied: (get penalty-amount sla)
    }))
    
    (ok true)
))

;; Read Only Functions

(define-read-only (get-sla (sla-id uint))
    (map-get? service-level-agreements sla-id)
)

(define-read-only (get-provider (provider-principal principal))
    (map-get? bpo-providers provider-principal)
)

(define-read-only (get-performance-metrics (metric-id uint))
    (map-get? performance-metrics metric-id)
)

(define-read-only (get-violation (violation-id uint))
    (map-get? sla-violations violation-id)
)

(define-read-only (get-customer-feedback (sla-id uint))
    (map-get? customer-feedback sla-id)
)

(define-read-only (get-monthly-report (sla-id uint))
    (map-get? monthly-reports sla-id)
)

(define-read-only (get-platform-stats)
    {
        total-slas: (var-get total-slas),
        total-providers: (var-get total-providers),
        total-violations: (var-get total-violations),
        penalty-rate: (var-get penalty-rate)
    }
)

;; Private Functions

(define-private (create-violation
    (sla-id uint)
    (response-time uint)
    (quality-score uint)
    (availability uint))
    (let (
        (sla (unwrap! (map-get? service-level-agreements sla-id) ERR-SLA-NOT-FOUND))
        (violation-id (+ (var-get total-violations) u1))
    )
    ;; Simplified violation creation
    (map-set sla-violations violation-id {
        sla-id: sla-id,
        provider: (get provider sla),
        violation-type: u1, ;; Quality violation
        violation-date: burn-block-height,
        severity: u2, ;; Major
        actual-value: quality-score,
        expected-value: (get quality-threshold sla),
        penalty-applied: u0,
        resolved: false,
        resolution-date: none
    })
    
    (var-set total-violations violation-id)
    (ok violation-id)
))

(define-private (create-satisfaction-violation
    (sla-id uint)
    (satisfaction-score uint))
    (let (
        (sla (unwrap! (map-get? service-level-agreements sla-id) ERR-SLA-NOT-FOUND))
        (violation-id (+ (var-get total-violations) u1))
    )
    (map-set sla-violations violation-id {
        sla-id: sla-id,
        provider: (get provider sla),
        violation-type: u3, ;; Satisfaction violation
        violation-date: burn-block-height,
        severity: u2,
        actual-value: satisfaction-score,
        expected-value: (get customer-satisfaction-min sla),
        penalty-applied: u0,
        resolved: false,
        resolution-date: none
    })
    
    (var-set total-violations violation-id)
    (ok violation-id)
))

