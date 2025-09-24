;; PermafrostChain-Thaw: Permafrost Temperature Monitoring Contract
;; Deep soil temperature sensors tracking permafrost thaw rates and active layer depth changes

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_SENSOR_NOT_FOUND (err u101))
(define-constant ERR_INVALID_TEMPERATURE (err u102))
(define-constant ERR_INVALID_DEPTH (err u103))
(define-constant ERR_ALREADY_EXISTS (err u104))
(define-constant ERR_INVALID_ALERT_THRESHOLD (err u105))

;; Temperature thresholds in celsius * 100 (for precision)
(define-constant CRITICAL_TEMP_THRESHOLD 0) ;; 0C = permafrost thaw point
(define-constant WARNING_TEMP_THRESHOLD -200) ;; -2C = warning threshold
(define-constant MIN_TEMP -5000) ;; -50C minimum valid temperature
(define-constant MAX_TEMP 2000) ;; 20C maximum valid temperature
(define-constant MAX_DEPTH u10000) ;; 100m maximum depth in cm

;; data maps and vars
(define-map sensors
    { sensor-id: (string-ascii 64) }
    {
        location: (string-ascii 256),
        depth: uint, ;; depth in centimeters
        owner: principal,
        active: bool,
        created-at: uint
    }
)

(define-map temperature-readings
    { sensor-id: (string-ascii 64), timestamp: uint }
    {
        temperature: int, ;; temperature in celsius * 100 for precision
        active-layer-depth: uint, ;; in centimeters
        reader: principal,
        verified: bool
    }
)

(define-map sensor-stats
    { sensor-id: (string-ascii 64) }
    {
        total-readings: uint,
        last-reading: uint,
        avg-temperature: int,
        min-temperature: int,
        max-temperature: int,
        thaw-events: uint
    }
)

(define-map alert-thresholds
    { sensor-id: (string-ascii 64) }
    {
        critical-temp: int,
        warning-temp: int,
        max-active-layer: uint
    }
)

(define-data-var total-sensors uint u0)
(define-data-var total-readings uint u0)
(define-data-var critical-alerts uint u0)

;; private functions
(define-private (is-valid-temperature (temp int))
    (and (>= temp MIN_TEMP) (<= temp MAX_TEMP))
)

(define-private (is-valid-depth (depth uint))
    (and (> depth u0) (<= depth MAX_DEPTH))
)

(define-private (calculate-thaw-rate (sensor-id (string-ascii 64)) (current-temp int) (timestamp uint))
    (let (
        (stats (default-to 
            { total-readings: u0, last-reading: u0, avg-temperature: -1000, 
              min-temperature: current-temp, max-temperature: current-temp, thaw-events: u0 }
            (map-get? sensor-stats { sensor-id: sensor-id })
        ))
        (time-diff (if (> timestamp (get last-reading stats)) 
                      (- timestamp (get last-reading stats)) 
                      u1))
    )
        (if (> current-temp CRITICAL_TEMP_THRESHOLD)
            (+ (get thaw-events stats) u1)
            (get thaw-events stats)
        )
    )
)

(define-private (update-sensor-statistics (sensor-id (string-ascii 64)) (temperature int) (timestamp uint))
    (let (
        (current-stats (default-to 
            { total-readings: u0, last-reading: u0, avg-temperature: temperature, 
              min-temperature: temperature, max-temperature: temperature, thaw-events: u0 }
            (map-get? sensor-stats { sensor-id: sensor-id })
        ))
        (new-readings (+ (get total-readings current-stats) u1))
        (new-avg (/ (+ (* (get avg-temperature current-stats) (to-int (get total-readings current-stats))) temperature) 
                   (to-int new-readings)))
        (new-min (if (< temperature (get min-temperature current-stats)) 
                    temperature 
                    (get min-temperature current-stats)))
        (new-max (if (> temperature (get max-temperature current-stats)) 
                    temperature 
                    (get max-temperature current-stats)))
        (thaw-events (calculate-thaw-rate sensor-id temperature timestamp))
    )
        (map-set sensor-stats { sensor-id: sensor-id }
            {
                total-readings: new-readings,
                last-reading: timestamp,
                avg-temperature: new-avg,
                min-temperature: new-min,
                max-temperature: new-max,
                thaw-events: thaw-events
            }
        )
    )
)

(define-private (check-alert-conditions (sensor-id (string-ascii 64)) (temperature int) (active-layer uint))
    (let (
        (thresholds (map-get? alert-thresholds { sensor-id: sensor-id }))
    )
        (match thresholds
            alert-config
            (begin
                (if (or (>= temperature (get critical-temp alert-config))
                       (>= active-layer (get max-active-layer alert-config)))
                    (var-set critical-alerts (+ (var-get critical-alerts) u1))
                    true
                )
                true
            )
            true
        )
    )
)

;; public functions
(define-public (register-sensor (sensor-id (string-ascii 64)) (location (string-ascii 256)) (depth uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (is-none (map-get? sensors { sensor-id: sensor-id })) ERR_ALREADY_EXISTS)
        (asserts! (is-valid-depth depth) ERR_INVALID_DEPTH)
        (map-set sensors { sensor-id: sensor-id }
            {
                location: location,
                depth: depth,
                owner: tx-sender,
                active: true,
                created-at: stacks-block-height
            }
        )
        (var-set total-sensors (+ (var-get total-sensors) u1))
        (ok true)
    )
)

(define-public (record-temperature (sensor-id (string-ascii 64)) (temperature int) (active-layer-depth uint))
    (let (
        (sensor (map-get? sensors { sensor-id: sensor-id }))
        (timestamp stacks-block-height)
    )
        (asserts! (is-some sensor) ERR_SENSOR_NOT_FOUND)
        (asserts! (get active (unwrap! sensor ERR_SENSOR_NOT_FOUND)) ERR_SENSOR_NOT_FOUND)
        (asserts! (is-valid-temperature temperature) ERR_INVALID_TEMPERATURE)
        (asserts! (is-valid-depth active-layer-depth) ERR_INVALID_DEPTH)
        
        (map-set temperature-readings { sensor-id: sensor-id, timestamp: timestamp }
            {
                temperature: temperature,
                active-layer-depth: active-layer-depth,
                reader: tx-sender,
                verified: false
            }
        )
        
        (update-sensor-statistics sensor-id temperature timestamp)
        (check-alert-conditions sensor-id temperature active-layer-depth)
        (var-set total-readings (+ (var-get total-readings) u1))
        (ok true)
    )
)

(define-public (set-alert-thresholds (sensor-id (string-ascii 64)) (critical-temp int) (warning-temp int) (max-active uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (is-some (map-get? sensors { sensor-id: sensor-id })) ERR_SENSOR_NOT_FOUND)
        (asserts! (and (is-valid-temperature critical-temp) 
                      (is-valid-temperature warning-temp)) ERR_INVALID_ALERT_THRESHOLD)
        (asserts! (is-valid-depth max-active) ERR_INVALID_ALERT_THRESHOLD)
        
        (map-set alert-thresholds { sensor-id: sensor-id }
            {
                critical-temp: critical-temp,
                warning-temp: warning-temp,
                max-active-layer: max-active
            }
        )
        (ok true)
    )
)

(define-public (verify-reading (sensor-id (string-ascii 64)) (timestamp uint))
    (let (
        (reading (map-get? temperature-readings { sensor-id: sensor-id, timestamp: timestamp }))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (is-some reading) ERR_SENSOR_NOT_FOUND)
        
        (map-set temperature-readings { sensor-id: sensor-id, timestamp: timestamp }
            (merge (unwrap! reading ERR_SENSOR_NOT_FOUND) { verified: true })
        )
        (ok true)
    )
)

(define-public (deactivate-sensor (sensor-id (string-ascii 64)))
    (let (
        (sensor (map-get? sensors { sensor-id: sensor-id }))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (is-some sensor) ERR_SENSOR_NOT_FOUND)
        
        (map-set sensors { sensor-id: sensor-id }
            (merge (unwrap! sensor ERR_SENSOR_NOT_FOUND) { active: false })
        )
        (ok true)
    )
)

;; read-only functions
(define-read-only (get-sensor-info (sensor-id (string-ascii 64)))
    (map-get? sensors { sensor-id: sensor-id })
)

(define-read-only (get-temperature-reading (sensor-id (string-ascii 64)) (timestamp uint))
    (map-get? temperature-readings { sensor-id: sensor-id, timestamp: timestamp })
)

(define-read-only (get-sensor-statistics (sensor-id (string-ascii 64)))
    (map-get? sensor-stats { sensor-id: sensor-id })
)

(define-read-only (get-alert-thresholds (sensor-id (string-ascii 64)))
    (map-get? alert-thresholds { sensor-id: sensor-id })
)

(define-read-only (get-system-stats)
    {
        total-sensors: (var-get total-sensors),
        total-readings: (var-get total-readings),
        critical-alerts: (var-get critical-alerts)
    }
)

(define-read-only (is-sensor-active (sensor-id (string-ascii 64)))
    (match (map-get? sensors { sensor-id: sensor-id })
        sensor (get active sensor)
        false
    )
)

(define-read-only (get-thaw-risk-level (sensor-id (string-ascii 64)))
    (match (map-get? sensor-stats { sensor-id: sensor-id })
        stats
        (let (
            (avg-temp (get avg-temperature stats))
            (thaw-events (get thaw-events stats))
            (total-readings (get total-readings stats))
        )
            (if (>= avg-temp CRITICAL_TEMP_THRESHOLD)
                "HIGH"
                (if (>= avg-temp WARNING_TEMP_THRESHOLD)
                    "MEDIUM"
                    "LOW"
                )
            )
        )
        "UNKNOWN"
    )
)
