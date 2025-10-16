;; BeeChain - Hive Registry Contract
;; Manages beehive registration, beekeeper verification, and hive health tracking

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_HIVE_NOT_FOUND (err u101))
(define-constant ERR_HIVE_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_HIVE_DATA (err u103))
(define-constant ERR_BEEKEEPER_NOT_VERIFIED (err u104))
(define-constant ERR_INVALID_COORDINATES (err u105))
(define-constant ERR_INVALID_HEALTH_DATA (err u106))
(define-constant ERR_HIVE_INACTIVE (err u107))

;; Hive status constants
(define-constant STATUS_PENDING u0)
(define-constant STATUS_ACTIVE u1)
(define-constant STATUS_MAINTENANCE u2)
(define-constant STATUS_INACTIVE u3)
(define-constant STATUS_ABANDONED u4)

;; Health rating constants
(define-constant HEALTH_EXCELLENT u5)
(define-constant HEALTH_GOOD u4)
(define-constant HEALTH_FAIR u3)
(define-constant HEALTH_POOR u2)
(define-constant HEALTH_CRITICAL u1)

;; Data Variables
(define-data-var next-hive-id uint u1)
(define-data-var total-registered-hives uint u0)
(define-data-var total-active-hives uint u0)
(define-data-var total-verified-beekeepers uint u0)

;; Beekeeper data structure
(define-map beekeepers
  { beekeeper: principal }
  {
    name: (string-ascii 64),
    contact-info: (string-ascii 128),
    license-number: (string-ascii 32),
    verification-status: bool,
    registration-date: uint,
    total-hives: uint,
    experience-years: uint,
    certification-level: uint
  }
)

;; Hive data structure
(define-map hives
  { hive-id: uint }
  {
    beekeeper: principal,
    hive-name: (string-ascii 64),
    location-description: (string-ascii 128),
    latitude: int,
    longitude: int,
    hive-type: (string-ascii 32),
    bee-species: (string-ascii 32),
    installation-date: uint,
    capacity-frames: uint,
    current-bee-population: uint,
    status: uint,
    last-inspection: uint,
    health-rating: uint,
    honey-production-estimate: uint,
    notes: (string-ascii 256)
  }
)

;; Beekeeper to hives mapping
(define-map beekeeper-hives
  { beekeeper: principal }
  { hive-ids: (list 50 uint) }
)

;; Hive health history
(define-map hive-health-history
  { hive-id: uint, inspection-id: uint }
  {
    inspection-date: uint,
    inspector: principal,
    health-rating: uint,
    bee-population: uint,
    queen-present: bool,
    disease-signs: bool,
    mite-count: uint,
    honey-stores: uint,
    recommendations: (string-ascii 256)
  }
)

;; Track inspection count per hive
(define-map hive-inspection-count
  { hive-id: uint }
  { count: uint }
)

;; Seasonal activity tracking
(define-map seasonal-activity
  { hive-id: uint, season: uint, year: uint }
  {
    activity-level: uint,
    honey-flow: bool,
    swarming-tendency: uint,
    feeding-required: bool,
    treatment-applied: bool,
    notes: (string-ascii 128)
  }
)

;; Equipment and maintenance log
(define-map equipment-log
  { hive-id: uint, log-id: uint }
  {
    date: uint,
    equipment-type: (string-ascii 32),
    action: (string-ascii 64),
    cost: uint,
    supplier: (string-ascii 64),
    notes: (string-ascii 128)
  }
)

;; Track equipment log count per hive
(define-map hive-equipment-count
  { hive-id: uint }
  { count: uint }
)

;; Private Functions

;; Validate GPS coordinates (basic range check)
(define-private (validate-coordinates (lat int) (lon int))
  (and
    (and (>= lat -90000000) (<= lat 90000000))   ;; Latitude: -90 to 90 degrees (scaled by 1M)
    (and (>= lon -180000000) (<= lon 180000000)) ;; Longitude: -180 to 180 degrees (scaled by 1M)
  )
)

;; Validate hive registration data
(define-private (validate-hive-data (hive-name (string-ascii 64)) (location (string-ascii 128))
                                   (hive-type (string-ascii 32)) (bee-species (string-ascii 32))
                                   (capacity-frames uint) (lat int) (lon int))
  (and
    (> (len hive-name) u0)
    (> (len location) u0)
    (> (len hive-type) u0)
    (> (len bee-species) u0)
    (and (>= capacity-frames u5) (<= capacity-frames u50))  ;; 5-50 frames typical range
    (validate-coordinates lat lon)
  )
)

;; Get beekeeper's hive list
(define-private (get-beekeeper-hive-list (beekeeper principal))
  (default-to (list) (get hive-ids (map-get? beekeeper-hives { beekeeper: beekeeper })))
)

;; Add hive to beekeeper's list
(define-private (add-hive-to-beekeeper (beekeeper principal) (hive-id uint))
  (let ((current-list (get-beekeeper-hive-list beekeeper)))
    (map-set beekeeper-hives
      { beekeeper: beekeeper }
      { hive-ids: (unwrap! (as-max-len? (append current-list hive-id) u50) false) }
    )
  )
)

;; Validate health rating
(define-private (is-valid-health-rating (rating uint))
  (and (>= rating u1) (<= rating u5))
)

;; Public Functions

;; Register a new beekeeper
(define-public (register-beekeeper (name (string-ascii 64)) (contact-info (string-ascii 128))
                                  (license-number (string-ascii 32)) (experience-years uint)
                                  (certification-level uint))
  (let ((existing-beekeeper (map-get? beekeepers { beekeeper: tx-sender })))
    ;; Check if beekeeper is not already registered
    (asserts! (is-none existing-beekeeper) ERR_HIVE_ALREADY_EXISTS)
    
    ;; Validate input data
    (asserts! (and (> (len name) u0) (> (len contact-info) u0) (> (len license-number) u0)) ERR_INVALID_HIVE_DATA)
    (asserts! (and (<= experience-years u50) (<= certification-level u5)) ERR_INVALID_HIVE_DATA)
    
    ;; Create beekeeper record
    (map-set beekeepers
      { beekeeper: tx-sender }
      {
        name: name,
        contact-info: contact-info,
        license-number: license-number,
        verification-status: false,  ;; Requires verification
        registration-date: stacks-block-height,
        total-hives: u0,
        experience-years: experience-years,
        certification-level: certification-level
      }
    )
    
    (ok true)
  )
)

;; Verify a beekeeper (admin function)
(define-public (verify-beekeeper (beekeeper principal))
  (let ((beekeeper-data (unwrap! (map-get? beekeepers { beekeeper: beekeeper }) ERR_HIVE_NOT_FOUND)))
    ;; Only contract owner can verify beekeepers
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    
    ;; Update verification status
    (map-set beekeepers
      { beekeeper: beekeeper }
      (merge beekeeper-data { verification-status: true })
    )
    
    ;; Update verified beekeepers count
    (var-set total-verified-beekeepers (+ (var-get total-verified-beekeepers) u1))
    
    (ok true)
  )
)

;; Register a new hive
(define-public (register-hive (hive-name (string-ascii 64)) (location-description (string-ascii 128))
                             (latitude int) (longitude int) (hive-type (string-ascii 32))
                             (bee-species (string-ascii 32)) (capacity-frames uint))
  (let ((hive-id (var-get next-hive-id))
        (beekeeper-data (unwrap! (map-get? beekeepers { beekeeper: tx-sender }) ERR_BEEKEEPER_NOT_VERIFIED)))
    
    ;; Verify beekeeper is registered and verified
    (asserts! (get verification-status beekeeper-data) ERR_BEEKEEPER_NOT_VERIFIED)
    
    ;; Validate hive data
    (asserts! (validate-hive-data hive-name location-description hive-type bee-species capacity-frames latitude longitude) ERR_INVALID_HIVE_DATA)
    
    ;; Create hive record
    (map-set hives
      { hive-id: hive-id }
      {
        beekeeper: tx-sender,
        hive-name: hive-name,
        location-description: location-description,
        latitude: latitude,
        longitude: longitude,
        hive-type: hive-type,
        bee-species: bee-species,
        installation-date: stacks-block-height,
        capacity-frames: capacity-frames,
        current-bee-population: u0,
        status: STATUS_PENDING,
        last-inspection: u0,
        health-rating: u0,
        honey-production-estimate: u0,
        notes: ""
      }
    )
    
    ;; Add to beekeeper's hive list
    (add-hive-to-beekeeper tx-sender hive-id)
    
    ;; Initialize counters
    (map-set hive-inspection-count { hive-id: hive-id } { count: u0 })
    (map-set hive-equipment-count { hive-id: hive-id } { count: u0 })
    
    ;; Update beekeeper's total hives
    (map-set beekeepers
      { beekeeper: tx-sender }
      (merge beekeeper-data { total-hives: (+ (get total-hives beekeeper-data) u1) })
    )
    
    ;; Update global counters
    (var-set next-hive-id (+ hive-id u1))
    (var-set total-registered-hives (+ (var-get total-registered-hives) u1))
    
    (ok hive-id)
  )
)

;; Update hive status
(define-public (update-hive-status (hive-id uint) (new-status uint) (notes (string-ascii 256)))
  (let ((hive-data (unwrap! (map-get? hives { hive-id: hive-id }) ERR_HIVE_NOT_FOUND)))
    ;; Only hive owner can update status
    (asserts! (is-eq tx-sender (get beekeeper hive-data)) ERR_NOT_AUTHORIZED)
    
    ;; Validate status
    (asserts! (<= new-status STATUS_ABANDONED) ERR_INVALID_HIVE_DATA)
    
    ;; Update active hives count
    (let ((old-status (get status hive-data)))
      (if (and (is-eq old-status STATUS_PENDING) (is-eq new-status STATUS_ACTIVE))
          (var-set total-active-hives (+ (var-get total-active-hives) u1))
          (if (and (is-eq old-status STATUS_ACTIVE) (not (is-eq new-status STATUS_ACTIVE)))
              (var-set total-active-hives (- (var-get total-active-hives) u1))
              true
          )
      )
    )
    
    ;; Update hive status
    (map-set hives
      { hive-id: hive-id }
      (merge hive-data {
        status: new-status,
        notes: notes
      })
    )
    
    (ok true)
  )
)

;; Record hive inspection
(define-public (record-inspection (hive-id uint) (health-rating uint) (bee-population uint)
                                 (queen-present bool) (disease-signs bool) (mite-count uint)
                                 (honey-stores uint) (recommendations (string-ascii 256)))
  (let ((hive-data (unwrap! (map-get? hives { hive-id: hive-id }) ERR_HIVE_NOT_FOUND))
        (inspection-count (default-to u0 (get count (map-get? hive-inspection-count { hive-id: hive-id })))))
    
    ;; Only hive owner or contract owner can record inspections
    (asserts! (or (is-eq tx-sender (get beekeeper hive-data)) (is-eq tx-sender CONTRACT_OWNER)) ERR_NOT_AUTHORIZED)
    
    ;; Validate health data
    (asserts! (is-valid-health-rating health-rating) ERR_INVALID_HEALTH_DATA)
    (asserts! (<= bee-population u100000) ERR_INVALID_HEALTH_DATA)  ;; Max 100k bees
    
    ;; Record inspection
    (map-set hive-health-history
      { hive-id: hive-id, inspection-id: inspection-count }
      {
        inspection-date: stacks-block-height,
        inspector: tx-sender,
        health-rating: health-rating,
        bee-population: bee-population,
        queen-present: queen-present,
        disease-signs: disease-signs,
        mite-count: mite-count,
        honey-stores: honey-stores,
        recommendations: recommendations
      }
    )
    
    ;; Update hive with latest inspection data
    (map-set hives
      { hive-id: hive-id }
      (merge hive-data {
        current-bee-population: bee-population,
        last-inspection: stacks-block-height,
        health-rating: health-rating
      })
    )
    
    ;; Update inspection count
    (map-set hive-inspection-count { hive-id: hive-id } { count: (+ inspection-count u1) })
    
    (ok inspection-count)
  )
)

;; Record seasonal activity
(define-public (record-seasonal-activity (hive-id uint) (season uint) (year uint)
                                        (activity-level uint) (honey-flow bool)
                                        (swarming-tendency uint) (feeding-required bool)
                                        (treatment-applied bool) (notes (string-ascii 128)))
  (let ((hive-data (unwrap! (map-get? hives { hive-id: hive-id }) ERR_HIVE_NOT_FOUND)))
    ;; Only hive owner can record seasonal activity
    (asserts! (is-eq tx-sender (get beekeeper hive-data)) ERR_NOT_AUTHORIZED)
    
    ;; Validate input data
    (asserts! (and (<= season u4) (>= year u2020) (<= year u2100)) ERR_INVALID_HIVE_DATA)
    (asserts! (and (<= activity-level u5) (<= swarming-tendency u5)) ERR_INVALID_HIVE_DATA)
    
    ;; Record seasonal activity
    (map-set seasonal-activity
      { hive-id: hive-id, season: season, year: year }
      {
        activity-level: activity-level,
        honey-flow: honey-flow,
        swarming-tendency: swarming-tendency,
        feeding-required: feeding-required,
        treatment-applied: treatment-applied,
        notes: notes
      }
    )
    
    (ok true)
  )
)

;; Log equipment maintenance
(define-public (log-equipment-maintenance (hive-id uint) (equipment-type (string-ascii 32))
                                         (action (string-ascii 64)) (cost uint)
                                         (supplier (string-ascii 64)) (notes (string-ascii 128)))
  (let ((hive-data (unwrap! (map-get? hives { hive-id: hive-id }) ERR_HIVE_NOT_FOUND))
        (log-count (default-to u0 (get count (map-get? hive-equipment-count { hive-id: hive-id })))))
    
    ;; Only hive owner can log equipment maintenance
    (asserts! (is-eq tx-sender (get beekeeper hive-data)) ERR_NOT_AUTHORIZED)
    
    ;; Validate input data
    (asserts! (and (> (len equipment-type) u0) (> (len action) u0)) ERR_INVALID_HIVE_DATA)
    
    ;; Record equipment log
    (map-set equipment-log
      { hive-id: hive-id, log-id: log-count }
      {
        date: stacks-block-height,
        equipment-type: equipment-type,
        action: action,
        cost: cost,
        supplier: supplier,
        notes: notes
      }
    )
    
    ;; Update equipment log count
    (map-set hive-equipment-count { hive-id: hive-id } { count: (+ log-count u1) })
    
    (ok log-count)
  )
)

;; Read-only Functions

;; Get beekeeper information
(define-read-only (get-beekeeper-info (beekeeper principal))
  (map-get? beekeepers { beekeeper: beekeeper })
)

;; Get hive information
(define-read-only (get-hive-info (hive-id uint))
  (map-get? hives { hive-id: hive-id })
)

;; Get beekeeper's hives
(define-read-only (get-beekeeper-hives (beekeeper principal))
  (map-get? beekeeper-hives { beekeeper: beekeeper })
)

;; Get hive inspection record
(define-read-only (get-inspection-record (hive-id uint) (inspection-id uint))
  (map-get? hive-health-history { hive-id: hive-id, inspection-id: inspection-id })
)

;; Get seasonal activity record
(define-read-only (get-seasonal-activity (hive-id uint) (season uint) (year uint))
  (map-get? seasonal-activity { hive-id: hive-id, season: season, year: year })
)

;; Get equipment log record
(define-read-only (get-equipment-log (hive-id uint) (log-id uint))
  (map-get? equipment-log { hive-id: hive-id, log-id: log-id })
)

;; Get registry statistics
(define-read-only (get-registry-statistics)
  {
    total-registered-hives: (var-get total-registered-hives),
    total-active-hives: (var-get total-active-hives),
    total-verified-beekeepers: (var-get total-verified-beekeepers),
    next-hive-id: (var-get next-hive-id)
  }
)

;; Check if hive is active and healthy
(define-read-only (is-hive-healthy (hive-id uint))
  (match (map-get? hives { hive-id: hive-id })
    hive-data
    (and
      (is-eq (get status hive-data) STATUS_ACTIVE)
      (>= (get health-rating hive-data) HEALTH_FAIR)
      (> (get current-bee-population hive-data) u1000)
    )
    false
  )
)

;; Verify if principal is a verified beekeeper
(define-read-only (is-verified-beekeeper (beekeeper principal))
  (match (map-get? beekeepers { beekeeper: beekeeper })
    beekeeper-data (get verification-status beekeeper-data)
    false
  )
)

;; title: hive-registry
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

