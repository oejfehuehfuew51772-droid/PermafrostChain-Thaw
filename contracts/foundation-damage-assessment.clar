;; PermafrostChain-Thaw: Foundation Damage Assessment Contract
;; Building and road stability monitoring in permafrost regions experiencing ground subsidence

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_STRUCTURE_NOT_FOUND (err u201))
(define-constant ERR_INVALID_SUBSIDENCE (err u202))
(define-constant ERR_INVALID_DAMAGE_LEVEL (err u203))
(define-constant ERR_ALREADY_EXISTS (err u204))
(define-constant ERR_INVALID_COORDINATES (err u205))
(define-constant ERR_INVALID_ASSESSMENT (err u206))

;; Damage level constants
(define-constant DAMAGE_NONE u0)
(define-constant DAMAGE_MINOR u1)
(define-constant DAMAGE_MODERATE u2)
(define-constant DAMAGE_SEVERE u3)
(define-constant DAMAGE_CRITICAL u4)

;; Structure type constants
(define-constant TYPE_BUILDING "BUILDING")
(define-constant TYPE_ROAD "ROAD")
(define-constant TYPE_BRIDGE "BRIDGE")
(define-constant TYPE_PIPELINE "PIPELINE")

;; Measurement limits
(define-constant MAX_SUBSIDENCE u10000) ;; 100m in cm
(define-constant MIN_LATITUDE -9000000) ;; -90 degrees * 100000
(define-constant MAX_LATITUDE 9000000)  ;; 90 degrees * 100000
(define-constant MIN_LONGITUDE -18000000) ;; -180 degrees * 100000
(define-constant MAX_LONGITUDE 18000000)  ;; 180 degrees * 100000

;; data maps and vars
(define-map structures
    { structure-id: (string-ascii 64) }
    {
        structure-type: (string-ascii 32),
        location-name: (string-ascii 256),
        latitude: int, ;; degrees * 100000 for precision
        longitude: int, ;; degrees * 100000 for precision
        construction-year: uint,
        owner: principal,
        active: bool,
        created-at: uint
    }
)

(define-map damage-assessments
    { structure-id: (string-ascii 64), assessment-id: uint }
    {
        subsidence-rate: uint, ;; cm per year * 100 for precision
        damage-level: uint, ;; 0-4 scale
        structural-integrity: uint, ;; 0-100 percentage
        safety-risk: uint, ;; 0-100 percentage
        assessor: principal,
        assessment-date: uint,
        verified: bool,
        notes: (string-ascii 512)
    }
)

(define-map maintenance-schedules
    { structure-id: (string-ascii 64) }
    {
        last-maintenance: uint,
        next-maintenance: uint,
        maintenance-type: (string-ascii 64),
        estimated-cost: uint,
        priority-level: uint ;; 1-5 scale
    }
)

(define-map structure-stats
    { structure-id: (string-ascii 64) }
    {
        total-assessments: uint,
        avg-damage-level: uint,
        max-subsidence: uint,
        min-integrity: uint,
        critical-alerts: uint,
        last-assessment: uint
    }
)

(define-map safety-alerts
    { alert-id: uint }
    {
        structure-id: (string-ascii 64),
        alert-type: (string-ascii 64),
        severity: uint, ;; 1-5 scale
        message: (string-ascii 256),
        created-at: uint,
        resolved: bool
    }
)

(define-data-var total-structures uint u0)
(define-data-var total-assessments uint u0)
(define-data-var active-alerts uint u0)
(define-data-var next-assessment-id uint u1)
(define-data-var next-alert-id uint u1)

;; private functions
(define-private (is-valid-coordinates (lat int) (lon int))
    (and (>= lat MIN_LATITUDE) (<= lat MAX_LATITUDE)
         (>= lon MIN_LONGITUDE) (<= lon MAX_LONGITUDE))
)

(define-private (is-valid-damage-level (level uint))
    (and (>= level DAMAGE_NONE) (<= level DAMAGE_CRITICAL))
)

(define-private (is-valid-percentage (value uint))
    (and (>= value u0) (<= value u100))
)

(define-private (calculate-safety-risk (damage-level uint) (integrity uint) (subsidence uint))
    (let (
        (damage-risk (* damage-level u20))
        (integrity-risk (- u100 integrity))
        (subsidence-risk (if (> subsidence u1000) u30 u0)) ;; 10cm/year threshold
    )
        (let ((total-risk (+ damage-risk (+ integrity-risk subsidence-risk))))
            (if (< total-risk u100) total-risk u100))
    )
)

(define-private (determine-maintenance-priority (damage-level uint) (safety-risk uint) (last-maintenance uint))
    (let (
        (time-since-maintenance (- stacks-stacks-block-height last-maintenance))
        (time-factor (if (> time-since-maintenance u52560) u1 u0)) ;; ~1 year in blocks
    )
        (if (>= damage-level DAMAGE_CRITICAL)
            u5 ;; Critical priority
            (if (>= damage-level DAMAGE_SEVERE)
                u4 ;; High priority
                (if (and (>= damage-level DAMAGE_MODERATE) (> safety-risk u60))
                    u3 ;; Medium priority
                    (if (> safety-risk u40)
                        u2 ;; Low priority
                        (+ u1 time-factor) ;; Normal priority
                    )
                )
            )
        )
    )
)

(define-private (update-structure-statistics (structure-id (string-ascii 64)) (damage-level uint) (subsidence uint) (integrity uint))
    (let (
        (current-stats (default-to
            { total-assessments: u0, avg-damage-level: u0, max-subsidence: u0,
              min-integrity: u100, critical-alerts: u0, last-assessment: u0 }
            (map-get? structure-stats { structure-id: structure-id })
        ))
        (new-assessments (+ (get total-assessments current-stats) u1))
        (new-avg-damage (/ (+ (* (get avg-damage-level current-stats) (get total-assessments current-stats)) damage-level)
                          new-assessments))
        (new-max-subsidence (if (> subsidence (get max-subsidence current-stats)) 
                                subsidence (get max-subsidence current-stats)))
        (new-min-integrity (if (< integrity (get min-integrity current-stats)) 
                              integrity (get min-integrity current-stats)))
        (new-critical (if (>= damage-level DAMAGE_CRITICAL)
                         (+ (get critical-alerts current-stats) u1)
                         (get critical-alerts current-stats)))
    )
        (map-set structure-stats { structure-id: structure-id }
            {
                total-assessments: new-assessments,
                avg-damage-level: new-avg-damage,
                max-subsidence: new-max-subsidence,
                min-integrity: new-min-integrity,
                critical-alerts: new-critical,
                last-assessment: stacks-stacks-block-height
            }
        )
    )
)

(define-private (create-safety-alert (structure-id (string-ascii 64)) (alert-type (string-ascii 64)) (severity uint) (message (string-ascii 256)))
    (let (
        (alert-id (var-get next-alert-id))
    )
        (map-set safety-alerts { alert-id: alert-id }
            {
                structure-id: structure-id,
                alert-type: alert-type,
                severity: severity,
                message: message,
                created-at: stacks-stacks-block-height,
                resolved: false
            }
        )
        (var-set next-alert-id (+ alert-id u1))
        (var-set active-alerts (+ (var-get active-alerts) u1))
        alert-id
    )
)

;; public functions
(define-public (register-structure (structure-id (string-ascii 64)) (structure-type (string-ascii 32)) 
                                  (location-name (string-ascii 256)) (latitude int) (longitude int) (construction-year uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (is-none (map-get? structures { structure-id: structure-id })) ERR_ALREADY_EXISTS)
        (asserts! (is-valid-coordinates latitude longitude) ERR_INVALID_COORDINATES)
        
        (map-set structures { structure-id: structure-id }
            {
                structure-type: structure-type,
                location-name: location-name,
                latitude: latitude,
                longitude: longitude,
                construction-year: construction-year,
                owner: tx-sender,
                active: true,
                created-at: stacks-stacks-block-height
            }
        )
        (var-set total-structures (+ (var-get total-structures) u1))
        (ok true)
    )
)

(define-public (submit-damage-assessment (structure-id (string-ascii 64)) (subsidence-rate uint) 
                                        (damage-level uint) (structural-integrity uint) (notes (string-ascii 512)))
    (let (
        (structure (map-get? structures { structure-id: structure-id }))
        (assessment-id (var-get next-assessment-id))
        (safety-risk (calculate-safety-risk damage-level structural-integrity subsidence-rate))
    )
        (asserts! (is-some structure) ERR_STRUCTURE_NOT_FOUND)
        (asserts! (get active (unwrap! structure ERR_STRUCTURE_NOT_FOUND)) ERR_STRUCTURE_NOT_FOUND)
        (asserts! (is-valid-damage-level damage-level) ERR_INVALID_DAMAGE_LEVEL)
        (asserts! (is-valid-percentage structural-integrity) ERR_INVALID_ASSESSMENT)
        (asserts! (<= subsidence-rate MAX_SUBSIDENCE) ERR_INVALID_SUBSIDENCE)
        
        (map-set damage-assessments { structure-id: structure-id, assessment-id: assessment-id }
            {
                subsidence-rate: subsidence-rate,
                damage-level: damage-level,
                structural-integrity: structural-integrity,
                safety-risk: safety-risk,
                assessor: tx-sender,
                assessment-date: stacks-block-height,
                verified: false,
                notes: notes
            }
        )
        
        (update-structure-statistics structure-id damage-level subsidence-rate structural-integrity)
        
        ;; Create safety alert if critical conditions detected
        (if (>= damage-level DAMAGE_CRITICAL)
            (create-safety-alert structure-id "CRITICAL_DAMAGE" u5 "Critical structural damage detected")
            (if (>= safety-risk u80)
                (create-safety-alert structure-id "HIGH_RISK" u4 "High safety risk identified")
                u0
            )
        )
        
        (var-set next-assessment-id (+ assessment-id u1))
        (var-set total-assessments (+ (var-get total-assessments) u1))
        (ok assessment-id)
    )
)

(define-public (schedule-maintenance (structure-id (string-ascii 64)) (maintenance-type (string-ascii 64)) 
                                    (estimated-cost uint) (scheduled-date uint))
    (let (
        (structure (map-get? structures { structure-id: structure-id }))
        (latest-stats (map-get? structure-stats { structure-id: structure-id }))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (is-some structure) ERR_STRUCTURE_NOT_FOUND)
        
        (let (
            (priority (match latest-stats
                stats (determine-maintenance-priority (get avg-damage-level stats) u50 (get last-assessment stats))
                u1
            ))
        )
            (map-set maintenance-schedules { structure-id: structure-id }
                {
                    last-maintenance: stacks-block-height,
                    next-maintenance: scheduled-date,
                    maintenance-type: maintenance-type,
                    estimated-cost: estimated-cost,
                    priority-level: priority
                }
            )
        )
        (ok true)
    )
)

(define-public (verify-assessment (structure-id (string-ascii 64)) (assessment-id uint))
    (let (
        (assessment (map-get? damage-assessments { structure-id: structure-id, assessment-id: assessment-id }))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (is-some assessment) ERR_INVALID_ASSESSMENT)
        
        (map-set damage-assessments { structure-id: structure-id, assessment-id: assessment-id }
            (merge (unwrap! assessment ERR_INVALID_ASSESSMENT) { verified: true })
        )
        (ok true)
    )
)

(define-public (resolve-alert (alert-id uint))
    (let (
        (alert (map-get? safety-alerts { alert-id: alert-id }))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (is-some alert) ERR_INVALID_ASSESSMENT)
        (asserts! (not (get resolved (unwrap! alert ERR_INVALID_ASSESSMENT))) ERR_INVALID_ASSESSMENT)
        
        (map-set safety-alerts { alert-id: alert-id }
            (merge (unwrap! alert ERR_INVALID_ASSESSMENT) { resolved: true })
        )
        (var-set active-alerts (- (var-get active-alerts) u1))
        (ok true)
    )
)

(define-public (deactivate-structure (structure-id (string-ascii 64)))
    (let (
        (structure (map-get? structures { structure-id: structure-id }))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (is-some structure) ERR_STRUCTURE_NOT_FOUND)
        
        (map-set structures { structure-id: structure-id }
            (merge (unwrap! structure ERR_STRUCTURE_NOT_FOUND) { active: false })
        )
        (ok true)
    )
)

;; read-only functions
(define-read-only (get-structure-info (structure-id (string-ascii 64)))
    (map-get? structures { structure-id: structure-id })
)

(define-read-only (get-damage-assessment (structure-id (string-ascii 64)) (assessment-id uint))
    (map-get? damage-assessments { structure-id: structure-id, assessment-id: assessment-id })
)

(define-read-only (get-structure-statistics (structure-id (string-ascii 64)))
    (map-get? structure-stats { structure-id: structure-id })
)

(define-read-only (get-maintenance-schedule (structure-id (string-ascii 64)))
    (map-get? maintenance-schedules { structure-id: structure-id })
)

(define-read-only (get-safety-alert (alert-id uint))
    (map-get? safety-alerts { alert-id: alert-id })
)

(define-read-only (get-system-stats)
    {
        total-structures: (var-get total-structures),
        total-assessments: (var-get total-assessments),
        active-alerts: (var-get active-alerts),
        next-assessment-id: (var-get next-assessment-id)
    }
)

(define-read-only (is-structure-active (structure-id (string-ascii 64)))
    (match (map-get? structures { structure-id: structure-id })
        structure (get active structure)
        false
    )
)

(define-read-only (get-risk-assessment (structure-id (string-ascii 64)))
    (match (map-get? structure-stats { structure-id: structure-id })
        stats
        (let (
            (avg-damage (get avg-damage-level stats))
            (max-subsidence (get max-subsidence stats))
            (min-integrity (get min-integrity stats))
        )
            {
                risk-level: (if (>= avg-damage DAMAGE_CRITICAL) "CRITICAL"
                               (if (>= avg-damage DAMAGE_SEVERE) "HIGH"
                                   (if (>= avg-damage DAMAGE_MODERATE) "MEDIUM" "LOW"))),
                subsidence-risk: (if (> max-subsidence u1000) "HIGH" "NORMAL"),
                integrity-status: (if (< min-integrity u40) "POOR"
                                     (if (< min-integrity u70) "FAIR" "GOOD"))
            }
        )
        { risk-level: "UNKNOWN", subsidence-risk: "UNKNOWN", integrity-status: "UNKNOWN" }
    )
)
