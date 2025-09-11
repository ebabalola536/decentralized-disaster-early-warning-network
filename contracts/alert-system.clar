;; Alert System Contract
;; Manages disaster alerts, submissions, and emergency broadcasting

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-severity (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-expired (err u105))
(define-constant err-invalid-location (err u106))

;; Alert severity levels
(define-constant severity-low u1)
(define-constant severity-medium u2)
(define-constant severity-high u3)
(define-constant severity-critical u4)
(define-constant severity-extreme u5)

;; Data Variables
(define-data-var next-alert-id uint u1)
(define-data-var total-alerts uint u0)
(define-data-var total-active-alerts uint u0)
(define-data-var emergency-broadcast-enabled bool true)
(define-data-var min-confirmations uint u3)

;; Data Maps
(define-map alerts
    uint
    {
        reporter: principal,
        alert-type: (string-ascii 50),
        severity: uint,
        location: { latitude: int, longitude: int, radius: uint },
        description: (string-ascii 500),
        timestamp: uint,
        expiry-time: uint,
        status: (string-ascii 20),
        confirmations: uint,
        false-reports: uint,
        data-sources: (list 10 (string-ascii 100)),
        emergency-contacts: (list 5 principal)
    }
)

(define-map alert-confirmations
    { alert-id: uint, validator: principal }
    {
        confirmation: bool,
        timestamp: uint,
        confidence: uint,
        notes: (optional (string-ascii 200))
    }
)

(define-map location-alerts
    { latitude: int, longitude: int }
    (list 50 uint)
)

(define-map reporter-history
    principal
    {
        total-reports: uint,
        confirmed-reports: uint,
        false-reports: uint,
        reputation-score: uint,
        last-report-time: uint
    }
)

(define-map emergency-responders
    principal
    {
        organization: (string-ascii 100),
        contact-info: (string-ascii 200),
        response-areas: (list 20 { latitude: int, longitude: int, radius: uint }),
        active: bool,
        total-responses: uint
    }
)

(define-map alert-responses
    { alert-id: uint, responder: principal }
    {
        response-type: (string-ascii 50),
        timestamp: uint,
        status: (string-ascii 20),
        resources-deployed: (optional (string-ascii 300)),
        estimated-arrival: (optional uint)
    }
)

(define-map sensor-data
    { alert-id: uint, sensor-id: (string-ascii 50) }
    {
        data-type: (string-ascii 30),
        measurement: int,
        unit: (string-ascii 20),
        timestamp: uint,
        reliability: uint
    }
)

;; Private Functions
(define-private (is-owner)
    (is-eq tx-sender contract-owner)
)

(define-private (generate-alert-id)
    (let (
        (id (var-get next-alert-id))
    )
        (var-set next-alert-id (+ id u1))
        id
    )
)

(define-private (is-valid-severity (severity uint))
    (and (>= severity severity-low) (<= severity severity-extreme))
)

(define-private (calculate-distance (lat1 int) (lon1 int) (lat2 int) (lon2 int))
    ;; Simplified distance calculation for demo purposes
    (let (
        (lat-diff (if (> lat1 lat2) (- lat1 lat2) (- lat2 lat1)))
        (lon-diff (if (> lon1 lon2) (- lon1 lon2) (- lon2 lon1)))
    )
        (+ lat-diff lon-diff)
    )
)

(define-private (is-in-radius (alert-lat int) (alert-lon int) (check-lat int) (check-lon int) (radius uint))
    (let (
        (distance (calculate-distance alert-lat alert-lon check-lat check-lon))
    )
        (<= (to-uint distance) radius)
    )
)

(define-private (update-reporter-stats (reporter principal) (confirmed bool))
    (let (
        (current-stats (default-to 
            { total-reports: u0, confirmed-reports: u0, false-reports: u0, reputation-score: u50, last-report-time: u0 }
            (map-get? reporter-history reporter)
        ))
        (new-stats (merge current-stats {
            total-reports: (+ (get total-reports current-stats) u1),
            confirmed-reports: (if confirmed (+ (get confirmed-reports current-stats) u1) (get confirmed-reports current-stats)),
            false-reports: (if confirmed (get false-reports current-stats) (+ (get false-reports current-stats) u1)),
            last-report-time: burn-block-height,
            reputation-score: (if confirmed 
                (min (+ (get reputation-score current-stats) u5) u100)
                (max (- (get reputation-score current-stats) u10) u0)
            )
        }))
    )
        (map-set reporter-history reporter new-stats)
        true
    )
)

(define-private (min (a uint) (b uint))
    (if (< a b) a b)
)

(define-private (max (a uint) (b uint))
    (if (> a b) a b)
)

(define-private (add-to-location-alerts (latitude int) (longitude int) (alert-id uint))
    (let (
        (current-alerts (default-to (list) (map-get? location-alerts { latitude: latitude, longitude: longitude })))
        (updated-alerts (unwrap-panic (as-max-len? (append current-alerts alert-id) u50)))
    )
        (map-set location-alerts { latitude: latitude, longitude: longitude } updated-alerts)
        true
    )
)

;; Public Functions

;; Submit new alert
(define-public (submit-alert
    (alert-type (string-ascii 50))
    (severity uint)
    (latitude int)
    (longitude int)
    (radius uint)
    (description (string-ascii 500))
    (expiry-hours uint)
    (data-sources (list 10 (string-ascii 100)))
    (emergency-contacts (list 5 principal))
)
    (let (
        (alert-id (generate-alert-id))
        (location { latitude: latitude, longitude: longitude, radius: radius })
        (expiry-time (+ burn-block-height (* expiry-hours u144))) ;; Approximate blocks per hour
        (alert-record {
            reporter: tx-sender,
            alert-type: alert-type,
            severity: severity,
            location: location,
            description: description,
            timestamp: burn-block-height,
            expiry-time: expiry-time,
            status: "pending",
            confirmations: u0,
            false-reports: u0,
            data-sources: data-sources,
            emergency-contacts: emergency-contacts
        })
    )
        (asserts! (is-valid-severity severity) err-invalid-severity)
        
        (map-set alerts alert-id alert-record)
        (add-to-location-alerts latitude longitude alert-id)
        (var-set total-alerts (+ (var-get total-alerts) u1))
        (var-set total-active-alerts (+ (var-get total-active-alerts) u1))
        
        ;; Auto-broadcast critical alerts
        (if (>= severity severity-critical)
            (begin
                (print { action: "emergency-broadcast", alert-id: alert-id, severity: severity, location: location })
                true
            )
            true
        )
        
        (print { action: "alert-submitted", alert-id: alert-id, reporter: tx-sender, severity: severity })
        (ok alert-id)
    )
)

;; Confirm or refute alert
(define-public (validate-alert (alert-id uint) (confirmation bool) (confidence uint) (notes (optional (string-ascii 200))))
    (let (
        (alert (unwrap! (map-get? alerts alert-id) err-not-found))
        (validation-record {
            confirmation: confirmation,
            timestamp: burn-block-height,
            confidence: confidence,
            notes: notes
        })
        (current-confirmations (get confirmations alert))
        (current-false-reports (get false-reports alert))
        (new-confirmations (if confirmation (+ current-confirmations u1) current-confirmations))
        (new-false-reports (if confirmation current-false-reports (+ current-false-reports u1)))
        (updated-alert (merge alert {
            confirmations: new-confirmations,
            false-reports: new-false-reports,
            status: (if (>= new-confirmations (var-get min-confirmations))
                "confirmed"
                (if (>= new-false-reports (var-get min-confirmations))
                    "false-alarm"
                    "pending"
                )
            )
        }))
    )
        (asserts! (<= confidence u100) err-invalid-severity)
        (asserts! (< burn-block-height (get expiry-time alert)) err-expired)
        
        (map-set alert-confirmations { alert-id: alert-id, validator: tx-sender } validation-record)
        (map-set alerts alert-id updated-alert)
        
        ;; Update reporter reputation
        (if (>= new-confirmations (var-get min-confirmations))
            (update-reporter-stats (get reporter alert) true)
            (if (>= new-false-reports (var-get min-confirmations))
                (update-reporter-stats (get reporter alert) false)
                true
            )
        )
        
        (print { action: "alert-validated", alert-id: alert-id, validator: tx-sender, confirmation: confirmation })
        (ok true)
    )
)

;; Register emergency responder
(define-public (register-responder
    (organization (string-ascii 100))
    (contact-info (string-ascii 200))
    (response-areas (list 20 { latitude: int, longitude: int, radius: uint }))
)
    (let (
        (responder-record {
            organization: organization,
            contact-info: contact-info,
            response-areas: response-areas,
            active: true,
            total-responses: u0
        })
    )
        (map-set emergency-responders tx-sender responder-record)
        (ok true)
    )
)

;; Respond to alert
(define-public (respond-to-alert
    (alert-id uint)
    (response-type (string-ascii 50))
    (resources-deployed (optional (string-ascii 300)))
    (estimated-arrival (optional uint))
)
    (let (
        (alert (unwrap! (map-get? alerts alert-id) err-not-found))
        (responder (unwrap! (map-get? emergency-responders tx-sender) err-unauthorized))
        (response-record {
            response-type: response-type,
            timestamp: burn-block-height,
            status: "dispatched",
            resources-deployed: resources-deployed,
            estimated-arrival: estimated-arrival
        })
    )
        (asserts! (get active responder) err-unauthorized)
        (asserts! (is-eq (get status alert) "confirmed") err-invalid-severity)
        
        (map-set alert-responses { alert-id: alert-id, responder: tx-sender } response-record)
        (map-set emergency-responders tx-sender (merge responder { total-responses: (+ (get total-responses responder) u1) }))
        
        (print { action: "emergency-response", alert-id: alert-id, responder: tx-sender, response-type: response-type })
        (ok true)
    )
)

;; Add sensor data to alert
(define-public (add-sensor-data
    (alert-id uint)
    (sensor-id (string-ascii 50))
    (data-type (string-ascii 30))
    (measurement int)
    (unit (string-ascii 20))
    (reliability uint)
)
    (let (
        (sensor-record {
            data-type: data-type,
            measurement: measurement,
            unit: unit,
            timestamp: burn-block-height,
            reliability: reliability
        })
    )
        (asserts! (is-some (map-get? alerts alert-id)) err-not-found)
        (asserts! (<= reliability u100) err-invalid-severity)
        
        (map-set sensor-data { alert-id: alert-id, sensor-id: sensor-id } sensor-record)
        (ok true)
    )
)

;; Read-only Functions

(define-read-only (get-alert (alert-id uint))
    (map-get? alerts alert-id)
)

(define-read-only (get-alerts-by-location (latitude int) (longitude int))
    (default-to (list) (map-get? location-alerts { latitude: latitude, longitude: longitude }))
)

(define-read-only (get-reporter-stats (reporter principal))
    (map-get? reporter-history reporter)
)

(define-read-only (get-alert-validation (alert-id uint) (validator principal))
    (map-get? alert-confirmations { alert-id: alert-id, validator: validator })
)

(define-read-only (get-responder-info (responder principal))
    (map-get? emergency-responders responder)
)

(define-read-only (get-alert-response (alert-id uint) (responder principal))
    (map-get? alert-responses { alert-id: alert-id, responder: responder })
)

(define-read-only (get-sensor-data (alert-id uint) (sensor-id (string-ascii 50)))
    (map-get? sensor-data { alert-id: alert-id, sensor-id: sensor-id })
)

(define-read-only (get-system-stats)
    {
        total-alerts: (var-get total-alerts),
        active-alerts: (var-get total-active-alerts),
        next-alert-id: (var-get next-alert-id),
        min-confirmations: (var-get min-confirmations),
        emergency-broadcast-enabled: (var-get emergency-broadcast-enabled)
    }
)


;; title: alert-system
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

