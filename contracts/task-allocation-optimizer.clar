;; Title: Task Allocation Optimizer
;; Description: Optimize task allocation and workflow distribution among BPO providers,
;;              balance workloads, match skills with requirements, coordinate handoffs, and maximize efficiency
;; Written by: Decentralized Business Process Outsourcing Marketplace

;; Synopsis:
;;   This contract manages optimal task distribution among BPO providers based on skills,
;;   availability, performance history, and workload capacity. It ensures efficient
;;   resource utilization and maintains service quality through intelligent allocation.

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u400))
(define-constant ERR-TASK-NOT-FOUND (err u401))
(define-constant ERR-PROVIDER-NOT-FOUND (err u402))
(define-constant ERR-INVALID-ASSIGNMENT (err u403))
(define-constant ERR-CAPACITY-EXCEEDED (err u404))
(define-constant ERR-SKILL-MISMATCH (err u405))
(define-constant ERR-TASK-COMPLETED (err u406))
(define-constant ERR-INSUFFICIENT-RESOURCES (err u407))
(define-constant ERR-DEADLINE-PASSED (err u408))

;; Task Status Constants
(define-constant TASK-PENDING u0)
(define-constant TASK-ASSIGNED u1)
(define-constant TASK-IN-PROGRESS u2)
(define-constant TASK-COMPLETED u3)
(define-constant TASK-FAILED u4)
(define-constant TASK-REASSIGNED u5)

;; Priority Constants
(define-constant PRIORITY-LOW u1)
(define-constant PRIORITY-MEDIUM u2)
(define-constant PRIORITY-HIGH u3)
(define-constant PRIORITY-URGENT u4)

;; Skill Category Constants
(define-constant SKILL-ACCOUNTING u0)
(define-constant SKILL-CUSTOMER-SERVICE u1)
(define-constant SKILL-DATA-ENTRY u2)
(define-constant SKILL-TECHNICAL-SUPPORT u3)
(define-constant SKILL-CONTENT-CREATION u4)
(define-constant SKILL-RESEARCH u5)
(define-constant SKILL-ADMINISTRATIVE u6)
(define-constant SKILL-SPECIALIZED u7)

;; Variables
(define-data-var task-id-nonce uint u0)
(define-data-var assignment-id-nonce uint u0)
(define-data-var total-tasks uint u0)
(define-data-var total-assignments uint u0)
(define-data-var load-balancing-threshold uint u80) ;; 80% capacity threshold

;; Maps
(define-map tasks uint {
    client: principal,
    title: (string-ascii 128),
    description: (string-ascii 500),
    required-skills: (list 5 uint),
    complexity-level: uint, ;; 1-10 scale
    estimated-hours: uint,
    priority: uint,
    deadline: uint,
    budget: uint,
    status: uint,
    created-at: uint,
    assigned-provider: (optional principal),
    assignment-date: (optional uint),
    completion-date: (optional uint),
    quality-score: (optional uint)
})

(define-map provider-profiles principal {
    id: uint,
    name: (string-ascii 128),
    skills: (list 8 {
        skill-type: uint,
        proficiency-level: uint, ;; 1-10 scale
        experience-years: uint,
        certifications: (list 2 (string-ascii 32))
    }),
    hourly-rate: uint,
    availability-hours: uint, ;; hours per week
    current-workload: uint, ;; current assigned hours
    capacity-utilization: uint, ;; percentage out of 10000
    performance-score: uint, ;; out of 10000
    completion-rate: uint, ;; percentage out of 10000
    average-quality: uint, ;; out of 10000
    response-time: uint, ;; average in minutes
    active: bool,
    timezone: (string-ascii 16),
    languages: (list 3 (string-ascii 16))
})

(define-map task-assignments uint {
    task-id: uint,
    provider: principal,
    client: principal,
    assigned-at: uint,
    estimated-completion: uint,
    actual-start: (optional uint),
    actual-completion: (optional uint),
    hours-logged: uint,
    progress-percentage: uint,
    quality-checkpoints: (list 5 {
        checkpoint-date: uint,
        quality-score: uint,
        feedback: (optional (string-ascii 256))
    }),
    status: uint,
    handoff-required: bool,
    handoff-provider: (optional principal)
})

(define-map workload-distribution uint {
    provider: principal,
    date: uint, ;; YYYYMMDD format
    allocated-hours: uint,
    completed-hours: uint,
    pending-tasks: uint,
    in-progress-tasks: uint,
    completed-tasks: uint,
    efficiency-score: uint, ;; out of 10000
    utilization-rate: uint ;; out of 10000
})

(define-map skill-demand-forecast uint {
    skill-type: uint,
    forecast-date: uint,
    demand-hours: uint,
    available-capacity: uint,
    shortage-hours: uint,
    recommended-providers: uint,
    market-rate: uint,
    trend-direction: uint ;; 0=down, 1=stable, 2=up
})

(define-map provider-collaborations uint {
    primary-provider: principal,
    secondary-provider: principal,
    collaboration-type: uint, ;; 0=handoff, 1=parallel, 2=review
    task-id: uint,
    started-at: uint,
    coordination-notes: (optional (string-ascii 256)),
    success-rate: uint, ;; out of 10000
    efficiency-gain: uint ;; percentage improvement
})

;; Public Functions

;; Register provider profile with skills
(define-public (register-provider-profile
    (name (string-ascii 128))
    (skills (list 8 {
        skill-type: uint,
        proficiency-level: uint,
        experience-years: uint,
        certifications: (list 2 (string-ascii 32))
    }))
    (hourly-rate uint)
    (availability-hours uint)
    (timezone (string-ascii 16))
    (languages (list 3 (string-ascii 16))))
    (let (
        (provider-id (+ (var-get total-assignments) u1))
        (current-block burn-block-height)
    )
    (asserts! (is-none (map-get? provider-profiles tx-sender)) ERR-UNAUTHORIZED)
    (asserts! (> hourly-rate u0) ERR-INVALID-ASSIGNMENT)
    (asserts! (> availability-hours u0) ERR-INVALID-ASSIGNMENT)
    
    (map-set provider-profiles tx-sender {
        id: provider-id,
        name: name,
        skills: skills,
        hourly-rate: hourly-rate,
        availability-hours: availability-hours,
        current-workload: u0,
        capacity-utilization: u0,
        performance-score: u8000, ;; Start with 80%
        completion-rate: u9000, ;; Start with 90%
        average-quality: u8500, ;; Start with 85%
        response-time: u30, ;; Start with 30 minutes
        active: true,
        timezone: timezone,
        languages: languages
    })
    
    (ok provider-id)
))

;; Create a new task for allocation
(define-public (create-task
    (title (string-ascii 128))
    (description (string-ascii 500))
    (required-skills (list 5 uint))
    (complexity-level uint)
    (estimated-hours uint)
    (priority uint)
    (deadline uint)
    (budget uint))
    (let (
        (task-id (+ (var-get task-id-nonce) u1))
        (current-block burn-block-height)
    )
    (asserts! (> estimated-hours u0) ERR-INVALID-ASSIGNMENT)
    (asserts! (<= priority PRIORITY-URGENT) ERR-INVALID-ASSIGNMENT)
    (asserts! (> deadline current-block) ERR-DEADLINE-PASSED)
    (asserts! (> budget u0) ERR-INVALID-ASSIGNMENT)
    
    (map-set tasks task-id {
        client: tx-sender,
        title: title,
        description: description,
        required-skills: required-skills,
        complexity-level: complexity-level,
        estimated-hours: estimated-hours,
        priority: priority,
        deadline: deadline,
        budget: budget,
        status: TASK-PENDING,
        created-at: current-block,
        assigned-provider: none,
        assignment-date: none,
        completion-date: none,
        quality-score: none
    })
    
    (var-set task-id-nonce task-id)
    (var-set total-tasks (+ (var-get total-tasks) u1))
    (ok task-id)
))

;; Auto-assign task to optimal provider
(define-public (assign-task-optimally
    (task-id uint))
    (let (
        (task (unwrap! (map-get? tasks task-id) ERR-TASK-NOT-FOUND))
        (assignment-id (+ (var-get assignment-id-nonce) u1))
        (current-block burn-block-height)
    )
    (asserts! (is-eq (get status task) TASK-PENDING) ERR-TASK-COMPLETED)
    
    ;; Simplified optimal assignment - in production would use complex matching algorithm
    (let (
        (optimal-provider (unwrap! (find-optimal-provider (get required-skills task) (get complexity-level task)) ERR-PROVIDER-NOT-FOUND))
    )
    
    ;; Update task with assignment
    (map-set tasks task-id (merge task {
        status: TASK-ASSIGNED,
        assigned-provider: (some optimal-provider),
        assignment-date: (some current-block)
    }))
    
    ;; Create assignment record
    (map-set task-assignments assignment-id {
        task-id: task-id,
        provider: optimal-provider,
        client: (get client task),
        assigned-at: current-block,
        estimated-completion: (+ current-block (get estimated-hours task)),
        actual-start: none,
        actual-completion: none,
        hours-logged: u0,
        progress-percentage: u0,
        quality-checkpoints: (list),
        status: TASK-ASSIGNED,
        handoff-required: false,
        handoff-provider: none
    })
    
    ;; Update provider workload
    (try! (update-provider-workload optimal-provider (get estimated-hours task)))
    
    (var-set assignment-id-nonce assignment-id)
    (var-set total-assignments (+ (var-get total-assignments) u1))
    (ok assignment-id)
    )
))

;; Start working on assigned task
(define-public (start-task
    (assignment-id uint))
    (let (
        (assignment (unwrap! (map-get? task-assignments assignment-id) ERR-TASK-NOT-FOUND))
        (current-block burn-block-height)
    )
    (asserts! (is-eq tx-sender (get provider assignment)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status assignment) TASK-ASSIGNED) ERR-INVALID-ASSIGNMENT)
    
    (map-set task-assignments assignment-id (merge assignment {
        status: TASK-IN-PROGRESS,
        actual-start: (some current-block)
    }))
    
    ;; Update task status
    (let (
        (task (unwrap! (map-get? tasks (get task-id assignment)) ERR-TASK-NOT-FOUND))
    )
    (map-set tasks (get task-id assignment) (merge task {
        status: TASK-IN-PROGRESS
    }))
    )
    
    (ok true)
))

;; Update task progress
(define-public (update-progress
    (assignment-id uint)
    (progress-percentage uint)
    (hours-logged uint))
    (let (
        (assignment (unwrap! (map-get? task-assignments assignment-id) ERR-TASK-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get provider assignment)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status assignment) TASK-IN-PROGRESS) ERR-INVALID-ASSIGNMENT)
    (asserts! (<= progress-percentage u10000) ERR-INVALID-ASSIGNMENT) ;; Max 100%
    
    (map-set task-assignments assignment-id (merge assignment {
        progress-percentage: progress-percentage,
        hours-logged: hours-logged
    }))
    
    (ok true)
))

;; Complete task and submit for review
(define-public (complete-task
    (assignment-id uint)
    (final-hours uint))
    (let (
        (assignment (unwrap! (map-get? task-assignments assignment-id) ERR-TASK-NOT-FOUND))
        (task (unwrap! (map-get? tasks (get task-id assignment)) ERR-TASK-NOT-FOUND))
        (current-block burn-block-height)
    )
    (asserts! (is-eq tx-sender (get provider assignment)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status assignment) TASK-IN-PROGRESS) ERR-INVALID-ASSIGNMENT)
    
    ;; Update assignment completion
    (map-set task-assignments assignment-id (merge assignment {
        status: TASK-COMPLETED,
        actual-completion: (some current-block),
        hours-logged: final-hours,
        progress-percentage: u10000
    }))
    
    ;; Update task completion
    (map-set tasks (get task-id assignment) (merge task {
        status: TASK-COMPLETED,
        completion-date: (some current-block)
    }))
    
    ;; Update provider workload
    (try! (reduce-provider-workload (get provider assignment) (get estimated-hours task)))
    
    (ok true)
))

;; Request task handoff to another provider
(define-public (request-handoff
    (assignment-id uint)
    (reason (string-ascii 256))
    (target-provider (optional principal)))
    (let (
        (assignment (unwrap! (map-get? task-assignments assignment-id) ERR-TASK-NOT-FOUND))
        (task (unwrap! (map-get? tasks (get task-id assignment)) ERR-TASK-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get provider assignment)) ERR-UNAUTHORIZED)
    (asserts! (or (is-eq (get status assignment) TASK-ASSIGNED) 
                  (is-eq (get status assignment) TASK-IN-PROGRESS)) ERR-INVALID-ASSIGNMENT)
    
    ;; Mark assignment for handoff
    (map-set task-assignments assignment-id (merge assignment {
        handoff-required: true,
        handoff-provider: target-provider
    }))
    
    ;; Update task status
    (map-set tasks (get task-id assignment) (merge task {
        status: TASK-REASSIGNED
    }))
    
    (ok true)
))

;; Balance workload across providers
(define-public (balance-workload)
    (let (
        (current-block burn-block-height)
        (threshold (var-get load-balancing-threshold))
    )
    ;; Simplified load balancing - would implement complex algorithm in production
    ;; This is a placeholder that would redistribute tasks among providers
    
    (ok true)
))

;; Read Only Functions

(define-read-only (get-task (task-id uint))
    (map-get? tasks task-id)
)

(define-read-only (get-provider-profile (provider-principal principal))
    (map-get? provider-profiles provider-principal)
)

(define-read-only (get-assignment (assignment-id uint))
    (map-get? task-assignments assignment-id)
)

(define-read-only (get-workload-distribution (distribution-id uint))
    (map-get? workload-distribution distribution-id)
)

(define-read-only (get-platform-metrics)
    {
        total-tasks: (var-get total-tasks),
        total-assignments: (var-get total-assignments),
        load-threshold: (var-get load-balancing-threshold)
    }
)

(define-read-only (calculate-provider-capacity (provider principal))
    (match (map-get? provider-profiles provider)
        profile (ok {
            available-hours: (- (get availability-hours profile) (get current-workload profile)),
            utilization: (get capacity-utilization profile),
            can-accept-tasks: (< (get capacity-utilization profile) (var-get load-balancing-threshold))
        })
        ERR-PROVIDER-NOT-FOUND
    )
)

;; Private Functions

(define-private (find-optimal-provider
    (required-skills (list 5 uint))
    (complexity uint))
    ;; Simplified provider matching - would implement sophisticated algorithm
    ;; Returns the contract owner as placeholder
    (ok tx-sender)
)

(define-private (update-provider-workload
    (provider principal)
    (additional-hours uint))
    (match (map-get? provider-profiles provider)
        profile (begin
            (let (
                (new-workload (+ (get current-workload profile) additional-hours))
                (new-utilization (/ (* new-workload u10000) (get availability-hours profile)))
            )
            (map-set provider-profiles provider (merge profile {
                current-workload: new-workload,
                capacity-utilization: new-utilization
            }))
            (ok true)
            )
        )
        ERR-PROVIDER-NOT-FOUND
    )
)

(define-private (reduce-provider-workload
    (provider principal)
    (completed-hours uint))
    (match (map-get? provider-profiles provider)
        profile (begin
            (let (
                (new-workload (if (> (get current-workload profile) completed-hours)
                                (- (get current-workload profile) completed-hours)
                                u0))
                (new-utilization (/ (* new-workload u10000) (get availability-hours profile)))
            )
            (map-set provider-profiles provider (merge profile {
                current-workload: new-workload,
                capacity-utilization: new-utilization
            }))
            (ok true)
            )
        )
        ERR-PROVIDER-NOT-FOUND
    )
)

(define-private (calculate-skill-match-score
    (required-skills (list 5 uint))
    (provider-skills (list 8 {
        skill-type: uint,
        proficiency-level: uint,
        experience-years: uint,
        certifications: (list 2 (string-ascii 32))
    })))
    ;; Simplified skill matching - would implement complex scoring algorithm
    u8000 ;; Return 80% match as placeholder
)

