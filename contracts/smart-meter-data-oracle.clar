;; Smart Meter Data Oracle Contract
;; Integrates IoT smart meter data and manages energy production/consumption verification

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-unauthorized (err u101))
(define-constant err-invalid-reading (err u102))
(define-constant err-meter-not-found (err u103))
(define-constant err-invalid-timestamp (err u104))
(define-constant min-reading u0)
(define-constant max-reading u100000) ;; Maximum possible reading in kWh

;; Data Variables
(define-data-var total-meters uint u0)
(define-data-var total-readings uint u0)
(define-data-var carbon-credits uint u0)

;; Data Maps
(define-map smart-meters principal
  {
    meter-id: (string-ascii 32),
    meter-type: (string-ascii 20),
    location: (string-ascii 50),
    last-reading: uint,
    last-timestamp: uint,
    total-production: uint,
    total-consumption: uint,
    verified: bool
  })

(define-map meter-readings uint
  {
    meter: principal,
    reading: uint,
    timestamp: uint,
    reading-type: (string-ascii 20),
    verified: bool,
    carbon-offset: uint
  })

(define-data-var reading-nonce uint u0)

;; Private Functions
(define-private (is-valid-reading (reading uint))
    (and (>= reading min-reading)
         (<= reading max-reading)))

(define-private (is-valid-timestamp (timestamp uint))
    (> timestamp u0))

(define-private (calculate-carbon-offset (energy-produced uint))
    ;; Assume 0.5 kg CO2 offset per kWh of renewable energy
    (* energy-produced u5))

(define-private (update-meter-stats (meter principal) (reading uint) (timestamp uint))
    (let ((meter-data (unwrap! (map-get? smart-meters meter) false)))
        (map-set smart-meters
            meter
            (merge meter-data
                {
                    last-reading: reading,
                    last-timestamp: timestamp
                }))
        true))

;; Public Functions
(define-public (register-smart-meter 
    (meter-id (string-ascii 32))
    (meter-type (string-ascii 20))
    (location (string-ascii 50)))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set smart-meters tx-sender
            {
                meter-id: meter-id,
                meter-type: meter-type,
                location: location,
                last-reading: u0,
                last-timestamp: u0,
                total-production: u0,
                total-consumption: u0,
                verified: true
            })
        (var-set total-meters (+ (var-get total-meters) u1))
        (ok true)))

(define-public (submit-meter-reading 
    (reading uint)
    (timestamp uint)
    (reading-type (string-ascii 20)))
    (let
        (
            (reading-id (+ (var-get reading-nonce) u1))
            (carbon-offset (calculate-carbon-offset reading))
        )
        (asserts! (is-valid-reading reading) err-invalid-reading)
        (asserts! (is-valid-timestamp timestamp) err-invalid-timestamp)
        (match (map-get? smart-meters tx-sender)
            meter-data
                (begin
                    (var-set reading-nonce reading-id)
                    (map-set meter-readings reading-id
                        {
                            meter: tx-sender,
                            reading: reading,
                            timestamp: timestamp,
                            reading-type: reading-type,
                            verified: false,
                            carbon-offset: carbon-offset
                        })
                    (update-meter-stats tx-sender reading timestamp)
                    (var-set total-readings (+ (var-get total-readings) u1))
                    (ok reading-id))
            err-meter-not-found)))

(define-public (verify-meter-reading (reading-id uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (match (map-get? meter-readings reading-id)
            reading
                (begin
                    (map-set meter-readings reading-id
                        (merge reading { verified: true }))
                    (var-set carbon-credits 
                        (+ (var-get carbon-credits) (get carbon-offset reading)))
                    (ok true))
            err-invalid-reading)))

(define-public (update-meter-verification (meter principal) (verified bool))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (match (map-get? smart-meters meter)
            meter-data
                (begin
                    (map-set smart-meters meter
                        (merge meter-data { verified: verified }))
                    (ok true))
            err-meter-not-found)))

;; Read-only Functions
(define-read-only (get-meter-info (meter principal))
    (ok (map-get? smart-meters meter)))

(define-read-only (get-meter-reading (reading-id uint))
    (ok (map-get? meter-readings reading-id)))

(define-read-only (get-meter-stats (meter principal))
    (match (map-get? smart-meters meter)
        meter-data
            (ok {
                total-production: (get total-production meter-data),
                total-consumption: (get total-consumption meter-data),
                last-reading: (get last-reading meter-data),
                last-timestamp: (get last-timestamp meter-data)
            })
        err-meter-not-found))

(define-read-only (get-oracle-stats)
    (ok {
        total-meters: (var-get total-meters),
        total-readings: (var-get total-readings),
        carbon-credits: (var-get carbon-credits)
    }))

(define-read-only (validate-meter (meter principal))
    (match (map-get? smart-meters meter)
        meter-data
            (ok (get verified meter-data))
        err-meter-not-found))


;; title: smart-meter-data-oracle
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

