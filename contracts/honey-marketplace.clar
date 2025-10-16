;; BeeChain - Honey Marketplace Contract
;; Manages honey batch trading, quality ratings, and marketplace operations

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u200))
(define-constant ERR_LISTING_NOT_FOUND (err u201))
(define-constant ERR_LISTING_ALREADY_EXISTS (err u202))
(define-constant ERR_INVALID_LISTING_DATA (err u203))
(define-constant ERR_INSUFFICIENT_FUNDS (err u204))
(define-constant ERR_LISTING_NOT_ACTIVE (err u205))
(define-constant ERR_CANNOT_BUY_OWN_LISTING (err u206))
(define-constant ERR_INVALID_QUANTITY (err u207))
(define-constant ERR_HIVE_NOT_VERIFIED (err u208))
(define-constant ERR_INVALID_QUALITY_RATING (err u209))
(define-constant ERR_TRANSFER_FAILED (err u210))

;; Listing status constants
(define-constant STATUS_ACTIVE u1)
(define-constant STATUS_SOLD u2)
(define-constant STATUS_CANCELLED u3)
(define-constant STATUS_EXPIRED u4)

;; Quality grade constants
(define-constant GRADE_PREMIUM u5)
(define-constant GRADE_CHOICE u4)
(define-constant GRADE_STANDARD u3)
(define-constant GRADE_UTILITY u2)
(define-constant GRADE_SUBSTANDARD u1)

;; Honey type constants
(define-constant TYPE_WILDFLOWER u1)
(define-constant TYPE_CLOVER u2)
(define-constant TYPE_ACACIA u3)
(define-constant TYPE_MANUKA u4)
(define-constant TYPE_BUCKWHEAT u5)
(define-constant TYPE_ORANGE_BLOSSOM u6)
(define-constant TYPE_LAVENDER u7)
(define-constant TYPE_EUCALYPTUS u8)

;; Data Variables
(define-data-var next-listing-id uint u1)
(define-data-var next-batch-id uint u1)
(define-data-var total-honey-sold uint u0)
(define-data-var total-transactions uint u0)
(define-data-var marketplace-fee-rate uint u250)  ;; 2.5% fee (250/10000)
(define-data-var total-fees-collected uint u0)

;; Honey batch data structure
(define-map honey-batches
  { batch-id: uint }
  {
    producer: principal,
    hive-id: uint,
    harvest-date: uint,
    honey-type: uint,
    quantity-grams: uint,
    moisture-content: uint,        ;; Percentage * 100 (e.g., 1750 = 17.50%)
    ph-level: uint,               ;; pH * 100 (e.g., 385 = 3.85)
    color-grade: uint,
    pollen-analysis: (string-ascii 128),
    processing-date: uint,
    expiry-date: uint,
    quality-certifications: (string-ascii 256),
    batch-notes: (string-ascii 256)
  }
)

;; Honey listings for marketplace
(define-map honey-listings
  { listing-id: uint }
  {
    batch-id: uint,
    seller: principal,
    price-per-gram: uint,          ;; Price in microSTX per gram
    available-quantity: uint,       ;; Grams available
    minimum-order: uint,           ;; Minimum grams per order
    listing-date: uint,
    expiry-date: uint,
    status: uint,
    description: (string-ascii 256),
    shipping-info: (string-ascii 128)
  }
)

;; Transaction history
(define-map transactions
  { transaction-id: uint }
  {
    listing-id: uint,
    batch-id: uint,
    buyer: principal,
    seller: principal,
    quantity-purchased: uint,
    price-paid: uint,
    marketplace-fee: uint,
    transaction-date: uint,
    delivery-status: uint
  }
)

;; Quality ratings and reviews
(define-map quality-ratings
  { batch-id: uint, rater: principal }
  {
    overall-rating: uint,          ;; 1-5 stars
    taste-rating: uint,
    texture-rating: uint,
    aroma-rating: uint,
    authenticity-rating: uint,
    review-text: (string-ascii 256),
    rating-date: uint,
    verified-purchase: bool
  }
)

;; Batch rating aggregates
(define-map batch-rating-stats
  { batch-id: uint }
  {
    total-ratings: uint,
    average-rating: uint,          ;; Average * 100 (e.g., 425 = 4.25)
    total-reviews: uint
  }
)

;; Seller statistics
(define-map seller-stats
  { seller: principal }
  {
    total-listings: uint,
    total-sales: uint,
    total-revenue: uint,
    average-rating: uint,
    total-ratings-received: uint
  }
)

;; Market statistics by honey type
(define-map honey-type-stats
  { honey-type: uint }
  {
    total-listings: uint,
    total-sold: uint,
    average-price: uint,
    highest-price: uint,
    lowest-price: uint
  }
)

;; Escrow for pending transactions
(define-map escrow-funds
  { transaction-id: uint }
  { amount: uint, buyer: principal, release-date: uint }
)

;; Private Functions

;; Validate honey batch data
(define-private (validate-batch-data (honey-type uint) (quantity uint) (moisture uint) (ph uint))
  (and
    (and (>= honey-type TYPE_WILDFLOWER) (<= honey-type TYPE_EUCALYPTUS))
    (and (>= quantity u100) (<= quantity u50000))     ;; 100g to 50kg
    (and (>= moisture u1500) (<= moisture u2000))      ;; 15% to 20% moisture
    (and (>= ph u350) (<= ph u650))                   ;; pH 3.5 to 6.5
  )
)

;; Validate listing data
(define-private (validate-listing-data (price-per-gram uint) (quantity uint) (min-order uint) (expiry uint))
  (and
    (> price-per-gram u0)
    (and (>= quantity u100) (<= quantity u50000))
    (and (>= min-order u50) (<= min-order quantity))
    (> expiry stacks-block-height)
  )
)

;; Calculate marketplace fee
(define-private (calculate-fee (amount uint))
  (/ (* amount (var-get marketplace-fee-rate)) u10000)
)

;; Validate quality rating
(define-private (is-valid-rating (rating uint))
  (and (>= rating u1) (<= rating u5))
)

;; Update honey type statistics
(define-private (update-honey-type-stats (honey-type uint) (quantity uint) (price-per-gram uint))
  (let ((current-stats (default-to 
                        { total-listings: u0, total-sold: u0, average-price: u0, highest-price: u0, lowest-price: u999999999 }
                        (map-get? honey-type-stats { honey-type: honey-type }))))
    (map-set honey-type-stats
      { honey-type: honey-type }
      {
        total-listings: (get total-listings current-stats),
        total-sold: (+ (get total-sold current-stats) quantity),
        average-price: (/ (+ (* (get average-price current-stats) (get total-sold current-stats)) 
                            (* price-per-gram quantity))
                         (+ (get total-sold current-stats) quantity)),
        highest-price: (if (> price-per-gram (get highest-price current-stats)) 
                          price-per-gram (get highest-price current-stats)),
        lowest-price: (if (< price-per-gram (get lowest-price current-stats)) 
                         price-per-gram (get lowest-price current-stats))
      }
    )
  )
)

;; Public Functions

;; Register a honey batch
(define-public (register-honey-batch (hive-id uint) (honey-type uint) (quantity-grams uint)
                                   (moisture-content uint) (ph-level uint) (color-grade uint)
                                   (pollen-analysis (string-ascii 128)) (expiry-date uint)
                                   (quality-certifications (string-ascii 256))
                                   (batch-notes (string-ascii 256)))
  (let ((batch-id (var-get next-batch-id)))
    ;; Validate batch data
    (asserts! (validate-batch-data honey-type quantity-grams moisture-content ph-level) ERR_INVALID_LISTING_DATA)
    (asserts! (and (>= color-grade u1) (<= color-grade u5)) ERR_INVALID_LISTING_DATA)
    (asserts! (> expiry-date stacks-block-height) ERR_INVALID_LISTING_DATA)
    
    ;; Create batch record
    (map-set honey-batches
      { batch-id: batch-id }
      {
        producer: tx-sender,
        hive-id: hive-id,
        harvest-date: stacks-block-height,
        honey-type: honey-type,
        quantity-grams: quantity-grams,
        moisture-content: moisture-content,
        ph-level: ph-level,
        color-grade: color-grade,
        pollen-analysis: pollen-analysis,
        processing-date: stacks-block-height,
        expiry-date: expiry-date,
        quality-certifications: quality-certifications,
        batch-notes: batch-notes
      }
    )
    
    ;; Initialize batch rating stats
    (map-set batch-rating-stats
      { batch-id: batch-id }
      { total-ratings: u0, average-rating: u0, total-reviews: u0 }
    )
    
    ;; Update batch ID counter
    (var-set next-batch-id (+ batch-id u1))
    
    (ok batch-id)
  )
)

;; Create honey listing
(define-public (create-honey-listing (batch-id uint) (price-per-gram uint) (available-quantity uint)
                                   (minimum-order uint) (expiry-date uint)
                                   (description (string-ascii 256)) (shipping-info (string-ascii 128)))
  (let ((listing-id (var-get next-listing-id))
        (batch-data (unwrap! (map-get? honey-batches { batch-id: batch-id }) ERR_LISTING_NOT_FOUND)))
    
    ;; Verify batch owner
    (asserts! (is-eq tx-sender (get producer batch-data)) ERR_NOT_AUTHORIZED)
    
    ;; Validate listing data
    (asserts! (validate-listing-data price-per-gram available-quantity minimum-order expiry-date) ERR_INVALID_LISTING_DATA)
    (asserts! (<= available-quantity (get quantity-grams batch-data)) ERR_INVALID_QUANTITY)
    
    ;; Create listing
    (map-set honey-listings
      { listing-id: listing-id }
      {
        batch-id: batch-id,
        seller: tx-sender,
        price-per-gram: price-per-gram,
        available-quantity: available-quantity,
        minimum-order: minimum-order,
        listing-date: stacks-block-height,
        expiry-date: expiry-date,
        status: STATUS_ACTIVE,
        description: description,
        shipping-info: shipping-info
      }
    )
    
    ;; Update seller stats
    (let ((seller-data (default-to
                        { total-listings: u0, total-sales: u0, total-revenue: u0, average-rating: u0, total-ratings-received: u0 }
                        (map-get? seller-stats { seller: tx-sender }))))
      (map-set seller-stats
        { seller: tx-sender }
        (merge seller-data { total-listings: (+ (get total-listings seller-data) u1) })
      )
    )
    
    ;; Update honey type stats
    (let ((current-type-stats (default-to
                               { total-listings: u0, total-sold: u0, average-price: u0, highest-price: u0, lowest-price: u999999999 }
                               (map-get? honey-type-stats { honey-type: (get honey-type batch-data) }))))
      (map-set honey-type-stats
        { honey-type: (get honey-type batch-data) }
        (merge current-type-stats { total-listings: (+ (get total-listings current-type-stats) u1) })
      )
    )
    
    ;; Update listing ID counter
    (var-set next-listing-id (+ listing-id u1))
    
    (ok listing-id)
  )
)

;; Purchase honey from listing
(define-public (purchase-honey (listing-id uint) (quantity uint))
  (let ((listing-data (unwrap! (map-get? honey-listings { listing-id: listing-id }) ERR_LISTING_NOT_FOUND))
        (batch-data (unwrap! (map-get? honey-batches { batch-id: (get batch-id listing-data) }) ERR_LISTING_NOT_FOUND))
        (total-cost (* quantity (get price-per-gram listing-data)))
        (marketplace-fee (calculate-fee total-cost))
        (seller-amount (- total-cost marketplace-fee))
        (transaction-id (var-get total-transactions)))
    
    ;; Validate purchase
    (asserts! (is-eq (get status listing-data) STATUS_ACTIVE) ERR_LISTING_NOT_ACTIVE)
    (asserts! (not (is-eq tx-sender (get seller listing-data))) ERR_CANNOT_BUY_OWN_LISTING)
    (asserts! (>= quantity (get minimum-order listing-data)) ERR_INVALID_QUANTITY)
    (asserts! (<= quantity (get available-quantity listing-data)) ERR_INVALID_QUANTITY)
    (asserts! (<= stacks-block-height (get expiry-date listing-data)) ERR_LISTING_NOT_ACTIVE)
    
    ;; Transfer payment (simplified - in real implementation would use STX transfer)
    ;; For this demo, we'll assume the payment is handled externally
    
    ;; Record transaction
    (map-set transactions
      { transaction-id: transaction-id }
      {
        listing-id: listing-id,
        batch-id: (get batch-id listing-data),
        buyer: tx-sender,
        seller: (get seller listing-data),
        quantity-purchased: quantity,
        price-paid: total-cost,
        marketplace-fee: marketplace-fee,
        transaction-date: stacks-block-height,
        delivery-status: u1  ;; Pending
      }
    )
    
    ;; Update listing availability
    (let ((remaining-quantity (- (get available-quantity listing-data) quantity)))
      (map-set honey-listings
        { listing-id: listing-id }
        (merge listing-data {
          available-quantity: remaining-quantity,
          status: (if (is-eq remaining-quantity u0) STATUS_SOLD STATUS_ACTIVE)
        })
      )
    )
    
    ;; Update statistics
    (var-set total-honey-sold (+ (var-get total-honey-sold) quantity))
    (var-set total-transactions (+ (var-get total-transactions) u1))
    (var-set total-fees-collected (+ (var-get total-fees-collected) marketplace-fee))
    
    ;; Update seller stats
    (let ((seller-data (default-to
                        { total-listings: u0, total-sales: u0, total-revenue: u0, average-rating: u0, total-ratings-received: u0 }
                        (map-get? seller-stats { seller: (get seller listing-data) }))))
      (map-set seller-stats
        { seller: (get seller listing-data) }
        (merge seller-data {
          total-sales: (+ (get total-sales seller-data) u1),
          total-revenue: (+ (get total-revenue seller-data) seller-amount)
        })
      )
    )
    
    ;; Update honey type stats
    (update-honey-type-stats (get honey-type batch-data) quantity (get price-per-gram listing-data))
    
    (ok transaction-id)
  )
)

;; Rate honey quality
(define-public (rate-honey-quality (batch-id uint) (overall-rating uint) (taste-rating uint)
                                 (texture-rating uint) (aroma-rating uint) (authenticity-rating uint)
                                 (review-text (string-ascii 256)))
  (let ((batch-data (unwrap! (map-get? honey-batches { batch-id: batch-id }) ERR_LISTING_NOT_FOUND))
        (existing-rating (map-get? quality-ratings { batch-id: batch-id, rater: tx-sender })))
    
    ;; Validate ratings
    (asserts! (and (is-valid-rating overall-rating) (is-valid-rating taste-rating)) ERR_INVALID_QUALITY_RATING)
    (asserts! (and (is-valid-rating texture-rating) (is-valid-rating aroma-rating)) ERR_INVALID_QUALITY_RATING)
    (asserts! (is-valid-rating authenticity-rating) ERR_INVALID_QUALITY_RATING)
    
    ;; Cannot rate own honey
    (asserts! (not (is-eq tx-sender (get producer batch-data))) ERR_NOT_AUTHORIZED)
    
    ;; Record rating
    (map-set quality-ratings
      { batch-id: batch-id, rater: tx-sender }
      {
        overall-rating: overall-rating,
        taste-rating: taste-rating,
        texture-rating: texture-rating,
        aroma-rating: aroma-rating,
        authenticity-rating: authenticity-rating,
        review-text: review-text,
        rating-date: stacks-block-height,
        verified-purchase: true  ;; Would check transaction history in full implementation
      }
    )
    
    ;; Update batch rating statistics
    (let ((rating-stats (default-to
                         { total-ratings: u0, average-rating: u0, total-reviews: u0 }
                         (map-get? batch-rating-stats { batch-id: batch-id })))
          (is-new-rating (is-none existing-rating)))
      (map-set batch-rating-stats
        { batch-id: batch-id }
        {
          total-ratings: (if is-new-rating (+ (get total-ratings rating-stats) u1) (get total-ratings rating-stats)),
          average-rating: (/ (+ (* (get average-rating rating-stats) (get total-ratings rating-stats)) overall-rating)
                            (if is-new-rating (+ (get total-ratings rating-stats) u1) (get total-ratings rating-stats))),
          total-reviews: (if is-new-rating (+ (get total-reviews rating-stats) u1) (get total-reviews rating-stats))
        }
      )
    )
    
    (ok true)
  )
)

;; Cancel listing
(define-public (cancel-listing (listing-id uint))
  (let ((listing-data (unwrap! (map-get? honey-listings { listing-id: listing-id }) ERR_LISTING_NOT_FOUND)))
    ;; Only seller can cancel
    (asserts! (is-eq tx-sender (get seller listing-data)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status listing-data) STATUS_ACTIVE) ERR_LISTING_NOT_ACTIVE)
    
    ;; Update listing status
    (map-set honey-listings
      { listing-id: listing-id }
      (merge listing-data { status: STATUS_CANCELLED })
    )
    
    (ok true)
  )
)

;; Update marketplace fee (admin only)
(define-public (update-marketplace-fee (new-fee-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (<= new-fee-rate u1000) ERR_INVALID_LISTING_DATA)  ;; Max 10% fee
    (var-set marketplace-fee-rate new-fee-rate)
    (ok true)
  )
)

;; Read-only Functions

;; Get honey batch information
(define-read-only (get-honey-batch (batch-id uint))
  (map-get? honey-batches { batch-id: batch-id })
)

;; Get honey listing information
(define-read-only (get-honey-listing (listing-id uint))
  (map-get? honey-listings { listing-id: listing-id })
)

;; Get transaction information
(define-read-only (get-transaction (transaction-id uint))
  (map-get? transactions { transaction-id: transaction-id })
)

;; Get quality rating
(define-read-only (get-quality-rating (batch-id uint) (rater principal))
  (map-get? quality-ratings { batch-id: batch-id, rater: rater })
)

;; Get batch rating statistics
(define-read-only (get-batch-rating-stats (batch-id uint))
  (map-get? batch-rating-stats { batch-id: batch-id })
)

;; Get seller statistics
(define-read-only (get-seller-stats (seller principal))
  (map-get? seller-stats { seller: seller })
)

;; Get honey type statistics
(define-read-only (get-honey-type-stats (honey-type uint))
  (map-get? honey-type-stats { honey-type: honey-type })
)

;; Get marketplace statistics
(define-read-only (get-marketplace-stats)
  {
    total-honey-sold: (var-get total-honey-sold),
    total-transactions: (var-get total-transactions),
    marketplace-fee-rate: (var-get marketplace-fee-rate),
    total-fees-collected: (var-get total-fees-collected),
    next-listing-id: (var-get next-listing-id),
    next-batch-id: (var-get next-batch-id)
  }
)

;; Check if listing is active
(define-read-only (is-listing-active (listing-id uint))
  (match (map-get? honey-listings { listing-id: listing-id })
    listing-data
    (and
      (is-eq (get status listing-data) STATUS_ACTIVE)
      (> (get available-quantity listing-data) u0)
      (> (get expiry-date listing-data) stacks-block-height)
    )
    false
  )
)

;; Get current market price for honey type
(define-read-only (get-market-price (honey-type uint))
  (match (map-get? honey-type-stats { honey-type: honey-type })
    stats (get average-price stats)
    u0
  )
)

