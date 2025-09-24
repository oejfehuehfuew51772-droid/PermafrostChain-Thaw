;; PermafrostChain-Thaw: Carbon Release Measurement Contract
;; Greenhouse gas sensors measuring methane and CO2 emissions from thawing permafrost

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u300))
(define-constant ERR_SENSOR_NOT_FOUND (err u301))
(define-constant ERR_INVALID_MEASUREMENT (err u302))
(define-constant ERR_INVALID_COORDINATES (err u303))
(define-constant ERR_ALREADY_EXISTS (err u304))
(define-constant ERR_INVALID_FLUX (err u305))
(define-constant ERR_INVALID_CONCENTRATION (err u306))

;; Gas type constants
(define-constant GAS_CO2 "CO2")
(define-constant GAS_CH4 "CH4")
(define-constant GAS_N2O "N2O")

;; Measurement limits (parts per million * 1000 for precision)
(define-constant MIN_CO2_PPM u300000) ;; 300 ppm minimum CO2
(define-constant MAX_CO2_PPM u10000000) ;; 10,000 ppm maximum CO2
(define-constant MIN_CH4_PPM u1000) ;; 1 ppm minimum CH4
(define-constant MAX_CH4_PPM u100000) ;; 100 ppm maximum CH4
(define-constant MIN_N2O_PPM u200) ;; 0.2 ppm minimum N2O
(define-constant MAX_N2O_PPM u10000) ;; 10 ppm maximum N2O

;; Flux limits (mg/m2/day * 100 for precision)
(define-constant MAX_CO2_FLUX u100000000) ;; 1000 kg/m2/day
(define-constant MAX_CH4_FLUX u10000000) ;; 100 kg/m2/day
(define-constant MAX_N2O_FLUX u1000000) ;; 10 kg/m2/day

;; Coordinate limits (using signed int for negative values)
(define-constant MIN_LATITUDE -9000000) ;; -90 degrees * 100000
(define-constant MAX_LATITUDE 9000000)  ;; 90 degrees * 100000
(define-constant MIN_LONGITUDE -18000000) ;; -180 degrees * 100000
(define-constant MAX_LONGITUDE 18000000)  ;; 180 degrees * 100000

;; data maps and vars
(define-map gas-sensors
    { sensor-id: (string-ascii 64) }
    {
        location-name: (string-ascii 256),
        latitude: int, ;; degrees * 100000 for precision
        longitude: int, ;; degrees * 100000 for precision
        sensor-type: (string-ascii 32), ;; CO2, CH4, N2O, or MULTI
        installation-date: uint,
        owner: principal,
        active: bool,
        calibrated: bool
    }
)

(define-map gas-measurements
    { sensor-id: (string-ascii 64), timestamp: uint }
    {
        co2-concentration: uint, ;; ppm * 1000
        ch4-concentration: uint, ;; ppm * 1000
        n2o-concentration: uint, ;; ppm * 1000
        co2-flux: uint, ;; mg/m2/day * 100
        ch4-flux: uint, ;; mg/m2/day * 100
        n2o-flux: uint, ;; mg/m2/day * 100
        temperature: int, ;; celsius * 100
        pressure: uint, ;; kPa * 100
        humidity: uint, ;; percentage * 100
        measurer: principal,
        verified: bool
    }
)

(define-map sensor-statistics
    { sensor-id: (string-ascii 64) }
    {
        total-measurements: uint,
        avg-co2-concentration: uint,
        avg-ch4-concentration: uint,
        avg-n2o-concentration: uint,
        total-co2-flux: uint, ;; cumulative flux
        total-ch4-flux: uint,
        total-n2o-flux: uint,
        max-co2-concentration: uint,
        max-ch4-concentration: uint,
        max-n2o-concentration: uint,
        last-measurement: uint
    }
)

(define-map emission-reports
    { report-id: uint }
    {
        sensor-id: (string-ascii 64),
        period-start: uint,
        period-end: uint,
        total-co2-emissions: uint, ;; kg CO2 equivalent
        total-ch4-emissions: uint, ;; kg CO2 equivalent
        total-n2o-emissions: uint, ;; kg CO2 equivalent
        co2-equivalent-total: uint, ;; total GWP in kg CO2 eq
        report-type: (string-ascii 32), ;; DAILY, WEEKLY, MONTHLY, ANNUAL
        generated-by: principal,
        generated-at: uint
    }
)

(define-map regulatory-compliance
    { sensor-id: (string-ascii 64) }
    {
        compliance-standard: (string-ascii 64),
        last-audit: uint,
        compliance-status: (string-ascii 32),
        violation-count: uint,
        next-audit: uint
    }
)

(define-data-var total-sensors uint u0)
(define-data-var total-measurements uint u0)
(define-data-var next-report-id uint u1)
(define-data-var total-co2-equivalent uint u0) ;; system-wide cumulative

;; Global Warming Potential constants (20-year GWP)
(define-constant GWP_CO2 u100) ;; CO2 baseline
(define-constant GWP_CH4 u8200) ;; CH4 is 82x more potent
(define-constant GWP_N2O u27300) ;; N2O is 273x more potent

;; private functions
(define-private (is-valid-coordinates (lat int) (lon int))
    (and (>= lat MIN_LATITUDE) (<= lat MAX_LATITUDE)
         (>= lon MIN_LONGITUDE) (<= lon MAX_LONGITUDE))
)

(define-private (is-valid-co2-concentration (ppm uint))
    (and (>= ppm MIN_CO2_PPM) (<= ppm MAX_CO2_PPM))
)

(define-private (is-valid-ch4-concentration (ppm uint))
    (and (>= ppm MIN_CH4_PPM) (<= ppm MAX_CH4_PPM))
)

(define-private (is-valid-n2o-concentration (ppm uint))
    (and (>= ppm MIN_N2O_PPM) (<= ppm MAX_N2O_PPM))
)

(define-private (is-valid-flux (gas-type (string-ascii 3)) (flux uint))
    (if (is-eq gas-type GAS_CO2)
        (<= flux MAX_CO2_FLUX)
        (if (is-eq gas-type GAS_CH4)
            (<= flux MAX_CH4_FLUX)
            (<= flux MAX_N2O_FLUX)
        )
    )
)

(define-private (calculate-co2-equivalent (co2-flux uint) (ch4-flux uint) (n2o-flux uint))
    (let (
        (co2-eq (/ (* co2-flux GWP_CO2) u10000)) ;; normalize by dividing by 100*100
        (ch4-eq (/ (* ch4-flux GWP_CH4) u10000))
        (n2o-eq (/ (* n2o-flux GWP_N2O) u10000))
    )
        (+ co2-eq (+ ch4-eq n2o-eq))
    )
)

(define-private (update-sensor-statistics (sensor-id (string-ascii 64)) (co2-conc uint) (ch4-conc uint) (n2o-conc uint) 
                                         (co2-flux uint) (ch4-flux uint) (n2o-flux uint))
    (let (
        (current-stats (default-to
            { total-measurements: u0, avg-co2-concentration: u0, avg-ch4-concentration: u0,
              avg-n2o-concentration: u0, total-co2-flux: u0, total-ch4-flux: u0,
              total-n2o-flux: u0, max-co2-concentration: u0, max-ch4-concentration: u0,
              max-n2o-concentration: u0, last-measurement: u0 }
            (map-get? sensor-statistics { sensor-id: sensor-id })
        ))
        (new-measurements (+ (get total-measurements current-stats) u1))
        (new-avg-co2 (/ (+ (* (get avg-co2-concentration current-stats) (get total-measurements current-stats)) co2-conc)
                       new-measurements))
        (new-avg-ch4 (/ (+ (* (get avg-ch4-concentration current-stats) (get total-measurements current-stats)) ch4-conc)
                       new-measurements))
        (new-avg-n2o (/ (+ (* (get avg-n2o-concentration current-stats) (get total-measurements current-stats)) n2o-conc)
                       new-measurements))
    )
        (map-set sensor-statistics { sensor-id: sensor-id }
            {
                total-measurements: new-measurements,
                avg-co2-concentration: new-avg-co2,
                avg-ch4-concentration: new-avg-ch4,
                avg-n2o-concentration: new-avg-n2o,
                total-co2-flux: (+ (get total-co2-flux current-stats) co2-flux),
                total-ch4-flux: (+ (get total-ch4-flux current-stats) ch4-flux),
                total-n2o-flux: (+ (get total-n2o-flux current-stats) n2o-flux),
                max-co2-concentration: (if (> co2-conc (get max-co2-concentration current-stats)) 
                                          co2-conc (get max-co2-concentration current-stats)),
                max-ch4-concentration: (if (> ch4-conc (get max-ch4-concentration current-stats)) 
                                          ch4-conc (get max-ch4-concentration current-stats)),
                max-n2o-concentration: (if (> n2o-conc (get max-n2o-concentration current-stats)) 
                                          n2o-conc (get max-n2o-concentration current-stats)),
                last-measurement: stacks-block-height
            }
        )
    )
)

(define-private (assess-emission-alert (co2-conc uint) (ch4-conc uint) (n2o-conc uint))
    (let (
        (co2-alert (> co2-conc u500000)) ;; 500 ppm CO2 threshold
        (ch4-alert (> ch4-conc u5000))   ;; 5 ppm CH4 threshold  
        (n2o-alert (> n2o-conc u1000))   ;; 1 ppm N2O threshold
    )
        (or co2-alert (or ch4-alert n2o-alert))
    )
)

;; public functions
(define-public (register-gas-sensor (sensor-id (string-ascii 64)) (location-name (string-ascii 256)) 
                                   (latitude int) (longitude int) (sensor-type (string-ascii 32)))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (is-none (map-get? gas-sensors { sensor-id: sensor-id })) ERR_ALREADY_EXISTS)
        (asserts! (is-valid-coordinates latitude longitude) ERR_INVALID_COORDINATES)
        
        (map-set gas-sensors { sensor-id: sensor-id }
            {
                location-name: location-name,
                latitude: latitude,
                longitude: longitude,
                sensor-type: sensor-type,
                installation-date: stacks-block-height,
                owner: tx-sender,
                active: true,
                calibrated: false
            }
        )
        (var-set total-sensors (+ (var-get total-sensors) u1))
        (ok true)
    )
)

(define-public (record-gas-measurement (sensor-id (string-ascii 64)) (co2-conc uint) (ch4-conc uint) (n2o-conc uint)
                                      (co2-flux uint) (ch4-flux uint) (n2o-flux uint) 
                                      (temperature int) (pressure uint) (humidity uint))
    (let (
        (sensor (map-get? gas-sensors { sensor-id: sensor-id }))
        (timestamp stacks-block-height)
        (co2-equiv (calculate-co2-equivalent co2-flux ch4-flux n2o-flux))
    )
        (asserts! (is-some sensor) ERR_SENSOR_NOT_FOUND)
        (asserts! (get active (unwrap! sensor ERR_SENSOR_NOT_FOUND)) ERR_SENSOR_NOT_FOUND)
        (asserts! (get calibrated (unwrap! sensor ERR_SENSOR_NOT_FOUND)) ERR_INVALID_MEASUREMENT)
        (asserts! (or (is-eq co2-conc u0) (is-valid-co2-concentration co2-conc)) ERR_INVALID_CONCENTRATION)
        (asserts! (or (is-eq ch4-conc u0) (is-valid-ch4-concentration ch4-conc)) ERR_INVALID_CONCENTRATION)
        (asserts! (or (is-eq n2o-conc u0) (is-valid-n2o-concentration n2o-conc)) ERR_INVALID_CONCENTRATION)
        (asserts! (is-valid-flux GAS_CO2 co2-flux) ERR_INVALID_FLUX)
        (asserts! (is-valid-flux GAS_CH4 ch4-flux) ERR_INVALID_FLUX)
        (asserts! (is-valid-flux GAS_N2O n2o-flux) ERR_INVALID_FLUX)
        
        (map-set gas-measurements { sensor-id: sensor-id, timestamp: timestamp }
            {
                co2-concentration: co2-conc,
                ch4-concentration: ch4-conc,
                n2o-concentration: n2o-conc,
                co2-flux: co2-flux,
                ch4-flux: ch4-flux,
                n2o-flux: n2o-flux,
                temperature: temperature,
                pressure: pressure,
                humidity: humidity,
                measurer: tx-sender,
                verified: false
            }
        )
        
        (update-sensor-statistics sensor-id co2-conc ch4-conc n2o-conc co2-flux ch4-flux n2o-flux)
        (var-set total-measurements (+ (var-get total-measurements) u1))
        (var-set total-co2-equivalent (+ (var-get total-co2-equivalent) co2-equiv))
        (ok true)
    )
)

(define-public (calibrate-sensor (sensor-id (string-ascii 64)))
    (let (
        (sensor (map-get? gas-sensors { sensor-id: sensor-id }))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (is-some sensor) ERR_SENSOR_NOT_FOUND)
        
        (map-set gas-sensors { sensor-id: sensor-id }
            (merge (unwrap! sensor ERR_SENSOR_NOT_FOUND) { calibrated: true })
        )
        (ok true)
    )
)

(define-public (generate-emission-report (sensor-id (string-ascii 64)) (period-start uint) (period-end uint) 
                                        (report-type (string-ascii 32)))
    (let (
        (sensor (map-get? gas-sensors { sensor-id: sensor-id }))
        (stats (map-get? sensor-statistics { sensor-id: sensor-id }))
        (report-id (var-get next-report-id))
    )
        (asserts! (is-some sensor) ERR_SENSOR_NOT_FOUND)
        (asserts! (is-some stats) ERR_INVALID_MEASUREMENT)
        (asserts! (> period-end period-start) ERR_INVALID_MEASUREMENT)
        
        (let (
            (sensor-stats (unwrap! stats ERR_INVALID_MEASUREMENT))
            (period-duration (- period-end period-start))
            ;; Estimate emissions based on flux rates and duration
            (co2-emissions (/ (* (get total-co2-flux sensor-stats) period-duration) u14400)) ;; blocks to days conversion
            (ch4-emissions (/ (* (get total-ch4-flux sensor-stats) period-duration) u14400))
            (n2o-emissions (/ (* (get total-n2o-flux sensor-stats) period-duration) u14400))
            (co2-equiv-total (calculate-co2-equivalent co2-emissions ch4-emissions n2o-emissions))
        )
            (map-set emission-reports { report-id: report-id }
                {
                    sensor-id: sensor-id,
                    period-start: period-start,
                    period-end: period-end,
                    total-co2-emissions: co2-emissions,
                    total-ch4-emissions: ch4-emissions,
                    total-n2o-emissions: n2o-emissions,
                    co2-equivalent-total: co2-equiv-total,
                    report-type: report-type,
                    generated-by: tx-sender,
                    generated-at: stacks-block-height
                }
            )
            (var-set next-report-id (+ report-id u1))
            (ok report-id)
        )
    )
)

(define-public (set-compliance-standard (sensor-id (string-ascii 64)) (standard (string-ascii 64)) (next-audit-date uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (is-some (map-get? gas-sensors { sensor-id: sensor-id })) ERR_SENSOR_NOT_FOUND)
        
        (map-set regulatory-compliance { sensor-id: sensor-id }
            {
                compliance-standard: standard,
                last-audit: stacks-block-height,
                compliance-status: "PENDING",
                violation-count: u0,
                next-audit: next-audit-date
            }
        )
        (ok true)
    )
)

(define-public (verify-measurement (sensor-id (string-ascii 64)) (timestamp uint))
    (let (
        (measurement (map-get? gas-measurements { sensor-id: sensor-id, timestamp: timestamp }))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (is-some measurement) ERR_INVALID_MEASUREMENT)
        
        (map-set gas-measurements { sensor-id: sensor-id, timestamp: timestamp }
            (merge (unwrap! measurement ERR_INVALID_MEASUREMENT) { verified: true })
        )
        (ok true)
    )
)

(define-public (deactivate-sensor (sensor-id (string-ascii 64)))
    (let (
        (sensor (map-get? gas-sensors { sensor-id: sensor-id }))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (is-some sensor) ERR_SENSOR_NOT_FOUND)
        
        (map-set gas-sensors { sensor-id: sensor-id }
            (merge (unwrap! sensor ERR_SENSOR_NOT_FOUND) { active: false })
        )
        (ok true)
    )
)

;; read-only functions
(define-read-only (get-sensor-info (sensor-id (string-ascii 64)))
    (map-get? gas-sensors { sensor-id: sensor-id })
)

(define-read-only (get-gas-measurement (sensor-id (string-ascii 64)) (timestamp uint))
    (map-get? gas-measurements { sensor-id: sensor-id, timestamp: timestamp })
)

(define-read-only (get-sensor-statistics (sensor-id (string-ascii 64)))
    (map-get? sensor-statistics { sensor-id: sensor-id })
)

(define-read-only (get-emission-report (report-id uint))
    (map-get? emission-reports { report-id: report-id })
)

(define-read-only (get-compliance-info (sensor-id (string-ascii 64)))
    (map-get? regulatory-compliance { sensor-id: sensor-id })
)

(define-read-only (get-system-stats)
    {
        total-sensors: (var-get total-sensors),
        total-measurements: (var-get total-measurements),
        next-report-id: (var-get next-report-id),
        total-co2-equivalent: (var-get total-co2-equivalent)
    }
)

(define-read-only (is-sensor-active (sensor-id (string-ascii 64)))
    (match (map-get? gas-sensors { sensor-id: sensor-id })
        sensor (get active sensor)
        false
    )
)

(define-read-only (calculate-emission-impact (sensor-id (string-ascii 64)))
    (match (map-get? sensor-statistics { sensor-id: sensor-id })
        stats
        (let (
            (total-co2-equiv (calculate-co2-equivalent 
                             (get total-co2-flux stats) 
                             (get total-ch4-flux stats) 
                             (get total-n2o-flux stats)))
        )
            {
                co2-equivalent-kg: total-co2-equiv,
                environmental-impact: (if (> total-co2-equiv u100000) "HIGH"
                                         (if (> total-co2-equiv u10000) "MEDIUM" "LOW")),
                measurement-count: (get total-measurements stats)
            }
        )
        { co2-equivalent-kg: u0, environmental-impact: "UNKNOWN", measurement-count: u0 }
    )
)

(define-read-only (get-emission-alert-status (sensor-id (string-ascii 64)))
    (match (map-get? sensor-statistics { sensor-id: sensor-id })
        stats
        (let (
            (co2-status (> (get avg-co2-concentration stats) u500000))
            (ch4-status (> (get avg-ch4-concentration stats) u5000))
            (n2o-status (> (get avg-n2o-concentration stats) u1000))
        )
            {
                co2-alert: co2-status,
                ch4-alert: ch4-status,
                n2o-alert: n2o-status,
                overall-alert: (or co2-status (or ch4-status n2o-status))
            }
        )
        { co2-alert: false, ch4-alert: false, n2o-alert: false, overall-alert: false }
    )
)
