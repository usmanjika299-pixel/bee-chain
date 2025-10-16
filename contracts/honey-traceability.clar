;; BeeChain - Honey Traceability Contract
;; Manages honey harvest recording, batch tracking, and supply chain traceability

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u200))
(define-constant ERR_BATCH_NOT_FOUND (err u201))
(define-constant ERR_INVALID_BATCH_DATA (err u202))
(define-constant ERR_HIVE_NOT_FOUND (err u203))
(define-constant ERR_INVALID_QUALITY_DATA (err u204))
(define-constant ERR_BATCH_ALREADY_PROCESSED (err u205))
(define-constant ERR_INVALID_QUANTITY (err u206))
(define-constant ERR_UNAUTHORIZED_PROCESSOR (err u207))
(define-constant ERR_INVALID_VERIFICATION_CODE (err u208))

;; Batch status constants
(define-constant STATUS_HARVESTED u0)
(define-constant STATUS_TESTED u1)
(define-constant STATUS_PROCESSED u2)
(define-constant STATUS_PACKAGED u3)
(define-constant STATUS_DISTRIBUTED u4)
(define-constant STATUS_RETAIL u5)
(define-constant STATUS_SOLD u6)

;; Quality grade constants
(define-constant GRADE_PREMIUM u5)
(define-constant GRADE_GRADE_A u4)
(define-constant GRADE_GRADE_B u3)
(define-constant GRADE_COMMERCIAL u2)
(define-constant GRADE_INDUSTRIAL u1)

;; Data Variables
(define-data-var next-batch-id uint u1)
(define-data-var total-honey-batches uint u0)
(define-data-var total-honey-quantity uint u0)
(define-data-var next-verification-code uint u100000)

;; Honey batch data structure
(define-map honey-batches
  { batch-id: uint }
  {
    source-hive-id: uint,
    beekeeper: principal,
    harvest-date: uint,
    honey-quantity-grams: uint,
    harvest-method: (string-ascii 32),
    initial-moisture-content: uint,
    color-classification: (string-ascii 16),
    floral-source: (string-ascii 64),
    batch-status: uint,
    quality-grade: uint,
    processing-facility: (optional principal),
    package-date: uint,
    expiry-date: uint,
    qr-verification-code: uint,
    current-location: (string-ascii 128),
    notes: (string-ascii 256)
  }
)

;; Quality test results
(define-map quality-tests
  { batch-id: uint, test-id: uint }
  {
    test-date: uint,
    tester: principal,
    moisture-content: uint,
    ph-level: uint,
    hmc-level: uint,
    pollen-count: uint,
    antibiotic-residue: bool,
    heavy-metals: bool,
    adulterants-detected: bool,
    sugar-analysis: (string-ascii 64),
    lab-certification: (string-ascii 32),
    test-results-hash: (string-ascii 64)
  }
)

;; Track test count per batch
(define-map batch-test-count
  { batch-id: uint }
  { count: uint }
)

;; Processing records
(define-map processing-records
  { batch-id: uint, process-id: uint }
  {
    process-date: uint,
    processor: principal,
    process-type: (string-ascii 32),
    temperature-applied: uint,
    duration-minutes: uint,
    equipment-used: (string-ascii 64),
    yield-percentage: uint,
    quality-after-process: uint,
    certifications-maintained: bool,
    process-notes: (string-ascii 128)
  }
)

;; Track processing count per batch
(define-map batch-process-count
  { batch-id: uint }
  { count: uint }
)

;; Supply chain tracking
(define-map supply-chain-log
  { batch-id: uint, log-id: uint }
  {
    timestamp: uint,
    from-location: (string-ascii 128),
    to-location: (string-ascii 128),
    handler: principal,
    transport-method: (string-ascii 32),
    temperature-during-transport: uint,
    condition-on-arrival: (string-ascii 64),
    documentation: (string-ascii 128)
  }
)

;; Track supply chain log count per batch
(define-map batch-supply-log-count
  { batch-id: uint }
  { count: uint }
)

;; Consumer verification data
(define-map consumer-verifications
  { verification-code: uint }
  {
    batch-id: uint,
    verification-count: uint,
    first-verification: uint,
    last-verification: uint,
    consumer-feedback-allowed: bool
  }
)

;; Consumer feedback
(define-map consumer-feedback
  { verification-code: uint, feedback-id: uint }
  {
    consumer: principal,
    feedback-date: uint,
    taste-rating: uint,
    quality-rating: uint,
    authenticity-confidence: uint,
    would-recommend: bool,
    comments: (string-ascii 256)
  }
)

;; Track feedback count per verification code
(define-map verification-feedback-count
  { verification-code: uint }
  { count: uint }
)

;; Authorized processors
(define-map authorized-processors
  { processor: principal }
  {
    company-name: (string-ascii 64),
    license-number: (string-ascii 32),
    certification-level: uint,
    authorized-processes: (list 10 (string-ascii 32)),
    authorization-date: uint,
    authorized-by: principal
  }
)

;; Private Functions

;; Validate honey quantity (in grams)
(define-private (validate-quantity (quantity uint))
  (and (> quantity u0) (<= quantity u50000))  ;; Max 50kg per batch
)

;; Validate moisture content (percentage * 100)
(define-private (validate-moisture-content (moisture uint))
  (and (>= moisture u1000) (<= moisture u2500))  ;; 10-25% typical range
)

;; Validate pH level (pH * 100)
(define-private (validate-ph-level (ph uint))
  (and (>= ph u300) (<= ph u500))  ;; pH 3.0-5.0 typical range
)

;; Generate unique verification code
(define-private (generate-verification-code)
  (let ((code (var-get next-verification-code)))
    (var-set next-verification-code (+ code u1))
    code
  )
)

;; Validate quality grade
(define-private (is-valid-quality-grade (grade uint))
  (and (>= grade u1) (<= grade u5))
)

;; Check if processor is authorized
(define-private (is-authorized-processor (processor principal))
  (is-some (map-get? authorized-processors { processor: processor }))
)

;; Public Functions

;; Simple test function
(define-public (test-function)
  (ok true)
)

;; Record honey harvest
(define-public (record-harvest (source-hive-id uint) (honey-quantity-grams uint))
  (let ((batch-id (var-get next-batch-id))
        (verification-code (generate-verification-code)))
    
    ;; Validate input data
    (asserts! (validate-quantity honey-quantity-grams) ERR_INVALID_QUANTITY)
    
    ;; Create honey batch record
    (map-set honey-batches
      { batch-id: batch-id }
      {
        source-hive-id: source-hive-id,
        beekeeper: tx-sender,
        harvest-date: stacks-block-height,
        honey-quantity-grams: honey-quantity-grams,
        harvest-method: "Manual",
        initial-moisture-content: u1500,
        color-classification: "Light",
        floral-source: "Wildflower",
        batch-status: STATUS_HARVESTED,
        quality-grade: u0,  ;; To be set after testing
        processing-facility: none,
        package-date: u0,
        expiry-date: u0,
        qr-verification-code: verification-code,
        current-location: "Harvest Location",
        notes: ""
      }
    )
    
    ;; Initialize verification record
    (map-set consumer-verifications
      { verification-code: verification-code }
      {
        batch-id: batch-id,
        verification-count: u0,
        first-verification: u0,
        last-verification: u0,
        consumer-feedback-allowed: true
      }
    )
    
    ;; Initialize counters
    (map-set batch-test-count { batch-id: batch-id } { count: u0 })
    (map-set batch-process-count { batch-id: batch-id } { count: u0 })
    (map-set batch-supply-log-count { batch-id: batch-id } { count: u0 })
    (map-set verification-feedback-count { verification-code: verification-code } { count: u0 })
    
    ;; Update global counters
    (var-set next-batch-id (+ batch-id u1))
    (var-set total-honey-batches (+ (var-get total-honey-batches) u1))
    (var-set total-honey-quantity (+ (var-get total-honey-quantity) honey-quantity-grams))
    
    (ok batch-id)
  )
)

;; Record quality test results
(define-public (record-quality-test (batch-id uint) (moisture-content uint) (ph-level uint))
  (let ((batch-data (unwrap! (map-get? honey-batches { batch-id: batch-id }) ERR_BATCH_NOT_FOUND))
        (test-count (default-to u0 (get count (map-get? batch-test-count { batch-id: batch-id })))))
    
    ;; Only beekeeper or authorized testers can record tests
    (asserts! (or (is-eq tx-sender (get beekeeper batch-data)) (is-eq tx-sender CONTRACT_OWNER)) ERR_NOT_AUTHORIZED)
    
    ;; Validate test data
    (asserts! (validate-moisture-content moisture-content) ERR_INVALID_QUALITY_DATA)
    (asserts! (validate-ph-level ph-level) ERR_INVALID_QUALITY_DATA)
    
    ;; Record quality test
    (map-set quality-tests
      { batch-id: batch-id, test-id: test-count }
      {
        test-date: stacks-block-height,
        tester: tx-sender,
        moisture-content: moisture-content,
        ph-level: ph-level,
        hmc-level: u0,
        pollen-count: u0,
        antibiotic-residue: false,
        heavy-metals: false,
        adulterants-detected: false,
        sugar-analysis: "Standard",
        lab-certification: "CERT001",
        test-results-hash: "hash123"
      }
    )
    
    ;; Determine quality grade based on test results
    (let ((quality-grade (if (and (<= moisture-content u1800) (>= ph-level u350))
                            GRADE_PREMIUM
                            (if (<= moisture-content u2000)
                                GRADE_GRADE_A
                                GRADE_GRADE_B))))
      
      ;; Update batch status and quality grade
      (map-set honey-batches
        { batch-id: batch-id }
        (merge batch-data {
          batch-status: STATUS_TESTED,
          quality-grade: quality-grade
        })
      )
    )
    
    ;; Update test count
    (map-set batch-test-count { batch-id: batch-id } { count: (+ test-count u1) })
    
    (ok test-count)
  )
)

;; Record honey processing
(define-public (record-processing (batch-id uint) (process-type (string-ascii 32)))
  (let ((batch-data (unwrap! (map-get? honey-batches { batch-id: batch-id }) ERR_BATCH_NOT_FOUND))
        (process-count (default-to u0 (get count (map-get? batch-process-count { batch-id: batch-id })))))
    
    ;; Only authorized processors can record processing
    (asserts! (is-authorized-processor tx-sender) ERR_UNAUTHORIZED_PROCESSOR)
    
    ;; Batch must be tested before processing
    (asserts! (>= (get batch-status batch-data) STATUS_TESTED) ERR_INVALID_BATCH_DATA)
    
    ;; Validate processing data
    (asserts! (> (len process-type) u0) ERR_INVALID_BATCH_DATA)
    
    ;; Record processing
    (map-set processing-records
      { batch-id: batch-id, process-id: process-count }
      {
        process-date: stacks-block-height,
        processor: tx-sender,
        process-type: process-type,
        temperature-applied: u40,
        duration-minutes: u60,
        equipment-used: "Standard Equipment",
        yield-percentage: u95,
        quality-after-process: (get quality-grade batch-data),
        certifications-maintained: true,
        process-notes: ""
      }
    )
    
    ;; Update batch status
    (map-set honey-batches
      { batch-id: batch-id }
      (merge batch-data {
        batch-status: STATUS_PROCESSED,
        processing-facility: (some tx-sender)
      })
    )
    
    ;; Update process count
    (map-set batch-process-count { batch-id: batch-id } { count: (+ process-count u1) })
    
    (ok process-count)
  )
)

;; Update batch location in supply chain
(define-public (update-supply-chain (batch-id uint) (to-location (string-ascii 128)))
  (let ((batch-data (unwrap! (map-get? honey-batches { batch-id: batch-id }) ERR_BATCH_NOT_FOUND))
        (log-count (default-to u0 (get count (map-get? batch-supply-log-count { batch-id: batch-id })))))
    
    ;; Only beekeeper, authorized processors, or contract owner can update supply chain
    (asserts! (or (is-eq tx-sender (get beekeeper batch-data))
                  (is-authorized-processor tx-sender)
                  (is-eq tx-sender CONTRACT_OWNER)) ERR_NOT_AUTHORIZED)
    
    ;; Record supply chain movement
    (map-set supply-chain-log
      { batch-id: batch-id, log-id: log-count }
      {
        timestamp: stacks-block-height,
        from-location: "Previous Location",
        to-location: to-location,
        handler: tx-sender,
        transport-method: "Standard",
        temperature-during-transport: u20,
        condition-on-arrival: "Good",
        documentation: "Standard transport"
      }
    )
    
    ;; Update batch current location
    (map-set honey-batches
      { batch-id: batch-id }
      (merge batch-data { current-location: to-location })
    )
    
    ;; Update supply chain log count
    (map-set batch-supply-log-count { batch-id: batch-id } { count: (+ log-count u1) })
    
    (ok log-count)
  )
)

;; Consumer verification of honey batch
(define-public (verify-honey-batch (verification-code uint))
  (let ((verification-data (unwrap! (map-get? consumer-verifications { verification-code: verification-code }) ERR_INVALID_VERIFICATION_CODE)))
    
    ;; Update verification count and timestamps
    (map-set consumer-verifications
      { verification-code: verification-code }
      (merge verification-data {
        verification-count: (+ (get verification-count verification-data) u1),
        last-verification: stacks-block-height,
        first-verification: (if (is-eq (get first-verification verification-data) u0)
                               stacks-block-height
                               (get first-verification verification-data))
      })
    )
    
    ;; Return batch information for consumer
    (ok (get batch-id verification-data))
  )
)

;; Submit consumer feedback
(define-public (submit-consumer-feedback (verification-code uint) (quality-rating uint))
  (let ((verification-data (unwrap! (map-get? consumer-verifications { verification-code: verification-code }) ERR_INVALID_VERIFICATION_CODE))
        (feedback-count (default-to u0 (get count (map-get? verification-feedback-count { verification-code: verification-code })))))
    
    ;; Check if feedback is allowed
    (asserts! (get consumer-feedback-allowed verification-data) ERR_NOT_AUTHORIZED)
    
    ;; Validate ratings (1-5 scale)
    (asserts! (and (<= quality-rating u5) (>= quality-rating u1)) ERR_INVALID_BATCH_DATA)
    
    ;; Record feedback
    (map-set consumer-feedback
      { verification-code: verification-code, feedback-id: feedback-count }
      {
        consumer: tx-sender,
        feedback-date: stacks-block-height,
        taste-rating: quality-rating,
        quality-rating: quality-rating,
        authenticity-confidence: u5,
        would-recommend: true,
        comments: "Good quality honey"
      }
    )
    
    ;; Update feedback count
    (map-set verification-feedback-count { verification-code: verification-code } { count: (+ feedback-count u1) })
    
    (ok feedback-count)
  )
)

;; Read-only Functions

;; Get honey batch information
(define-read-only (get-batch-info (batch-id uint))
  (map-get? honey-batches { batch-id: batch-id })
)

;; Get quality test results
(define-read-only (get-quality-test (batch-id uint) (test-id uint))
  (map-get? quality-tests { batch-id: batch-id, test-id: test-id })
)

;; Get processing record
(define-read-only (get-processing-record (batch-id uint) (process-id uint))
  (map-get? processing-records { batch-id: batch-id, process-id: process-id })
)

;; Get supply chain log entry
(define-read-only (get-supply-chain-log (batch-id uint) (log-id uint))
  (map-get? supply-chain-log { batch-id: batch-id, log-id: log-id })
)

;; Get consumer verification data
(define-read-only (get-verification-info (verification-code uint))
  (map-get? consumer-verifications { verification-code: verification-code })
)

;; Get consumer feedback
(define-read-only (get-consumer-feedback (verification-code uint) (feedback-id uint))
  (map-get? consumer-feedback { verification-code: verification-code, feedback-id: feedback-id })
)

;; Get authorized processor info
(define-read-only (get-processor-info (processor principal))
  (map-get? authorized-processors { processor: processor })
)

;; Get traceability statistics
(define-read-only (get-traceability-statistics)
  {
    total-honey-batches: (var-get total-honey-batches),
    total-honey-quantity: (var-get total-honey-quantity),
    next-batch-id: (var-get next-batch-id),
    next-verification-code: (var-get next-verification-code)
  }
)

;; Get batch info by verification code
(define-read-only (get-batch-by-verification-code (verification-code uint))
  (match (map-get? consumer-verifications { verification-code: verification-code })
    verification-data
    (map-get? honey-batches { batch-id: (get batch-id verification-data) })
    none
  )
)


