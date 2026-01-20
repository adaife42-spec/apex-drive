;; Apex Drive - Fair Trade Verification Smart Contract
;; A decentralized platform for transparent fair trade verification

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-status (err u104))

;; Data Variables
(define-data-var platform-fee uint u100) ;; Fee in micro-STX

;; Verification Status Types
(define-constant status-pending u0)
(define-constant status-verified u1)
(define-constant status-rejected u2)
(define-constant status-revoked u3)

;; Data Maps
;; Product Registry
(define-map products
  { product-id: uint }
  {
    producer: principal,
    name: (string-ascii 64),
    origin: (string-ascii 64),
    timestamp: uint,
    verification-status: uint,
    validator: (optional principal),
    metadata-uri: (string-ascii 256)
  }
)

;; Validator Registry
(define-map validators
  { validator: principal }
  {
    reputation-score: uint,
    verifications-count: uint,
    active: bool,
    registered-at: uint
  }
)

;; Verification Records
(define-map verifications
  { product-id: uint, verification-id: uint }
  {
    validator: principal,
    timestamp: uint,
    iot-data-hash: (buff 32),
    community-votes: uint,
    ai-confidence-score: uint,
    status: uint
  }
)

;; Impact Metrics
(define-map impact-metrics
  { producer: principal }
  {
    total-products: uint,
    verified-products: uint,
    total-impact-score: uint,
    last-updated: uint
  }
)

;; Counters
(define-data-var product-counter uint u0)
(define-data-var verification-counter uint u0)

;; Read-only functions
(define-read-only (get-product (product-id uint))
  (map-get? products { product-id: product-id })
)

(define-read-only (get-validator (validator principal))
  (map-get? validators { validator: validator })
)

(define-read-only (get-verification (product-id uint) (verification-id uint))
  (map-get? verifications { product-id: product-id, verification-id: verification-id })
)

(define-read-only (get-impact-metrics (producer principal))
  (map-get? impact-metrics { producer: producer })
)

(define-read-only (get-platform-fee)
  (ok (var-get platform-fee))
)

;; Public functions
;; Register a new validator
(define-public (register-validator)
  (let ((caller tx-sender))
    (match (map-get? validators { validator: caller })
      existing-validator err-already-exists
      (ok (map-set validators
        { validator: caller }
        {
          reputation-score: u100,
          verifications-count: u0,
          active: true,
          registered-at: block-height
        }
      ))
    )
  )
)

;; Register a new product
(define-public (register-product (name (string-ascii 64)) (origin (string-ascii 64)) (metadata-uri (string-ascii 256)))
  (let
    (
      (product-id (+ (var-get product-counter) u1))
      (producer tx-sender)
    )
    (try! (stx-transfer? (var-get platform-fee) tx-sender contract-owner))
    (map-set products
      { product-id: product-id }
      {
        producer: producer,
        name: name,
        origin: origin,
        timestamp: block-height,
        verification-status: status-pending,
        validator: none,
        metadata-uri: metadata-uri
      }
    )
    (var-set product-counter product-id)
    ;; Initialize or update impact metrics
    (match (map-get? impact-metrics { producer: producer })
      existing-metrics
        (map-set impact-metrics
          { producer: producer }
          (merge existing-metrics { 
            total-products: (+ (get total-products existing-metrics) u1),
            last-updated: block-height
          })
        )
      (map-set impact-metrics
        { producer: producer }
        {
          total-products: u1,
          verified-products: u0,
          total-impact-score: u0,
          last-updated: block-height
        }
      )
    )
    (ok product-id)
  )
)

;; Submit verification for a product
(define-public (submit-verification 
    (product-id uint) 
    (iot-data-hash (buff 32)) 
    (community-votes uint) 
    (ai-confidence-score uint))
  (let
    (
      (validator tx-sender)
      (verification-id (+ (var-get verification-counter) u1))
      (product (unwrap! (map-get? products { product-id: product-id }) err-not-found))
      (validator-info (unwrap! (map-get? validators { validator: validator }) err-unauthorized))
    )
    ;; Check if validator is active
    (asserts! (get active validator-info) err-unauthorized)
    
    ;; Create verification record
    (map-set verifications
      { product-id: product-id, verification-id: verification-id }
      {
        validator: validator,
        timestamp: block-height,
        iot-data-hash: iot-data-hash,
        community-votes: community-votes,
        ai-confidence-score: ai-confidence-score,
        status: status-verified
      }
    )
    
    ;; Update product status
    (map-set products
      { product-id: product-id }
      (merge product {
        verification-status: status-verified,
        validator: (some validator)
      })
    )
    
    ;; Update validator stats
    (map-set validators
      { validator: validator }
      (merge validator-info {
        verifications-count: (+ (get verifications-count validator-info) u1),
        reputation-score: (+ (get reputation-score validator-info) u10)
      })
    )
    
    ;; Update producer impact metrics
    (match (map-get? impact-metrics { producer: (get producer product) })
      metrics
        (map-set impact-metrics
          { producer: (get producer product) }
          (merge metrics {
            verified-products: (+ (get verified-products metrics) u1),
            total-impact-score: (+ (get total-impact-score metrics) ai-confidence-score),
            last-updated: block-height
          })
        )
      true
    )
    
    (var-set verification-counter verification-id)
    (ok verification-id)
  )
)

;; Revoke verification (validator only)
(define-public (revoke-verification (product-id uint))
  (let
    (
      (product (unwrap! (map-get? products { product-id: product-id }) err-not-found))
      (validator tx-sender)
    )
    ;; Check if caller is the original validator
    (asserts! (is-eq (some validator) (get validator product)) err-unauthorized)
    
    ;; Update product status
    (map-set products
      { product-id: product-id }
      (merge product {
        verification-status: status-revoked
      })
    )
    (ok true)
  )
)

;; Admin functions
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set platform-fee new-fee)
    (ok true)
  )
)

(define-public (deactivate-validator (validator principal))
  (let
    (
      (validator-info (unwrap! (map-get? validators { validator: validator }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set validators
      { validator: validator }
      (merge validator-info { active: false })
    )
    (ok true)
  )
)