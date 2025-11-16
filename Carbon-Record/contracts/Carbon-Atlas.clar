;; Decentralized Carbon Emissions Registry (DCER)
;; A blockchain-based system for transparent tracking, verification, and 
;; offsetting of carbon emissions at individual and organizational levels.
;; Enables immutable record-keeping of environmental impact with verifiable
;; carbon offset mechanisms and multi-tier verification system.

;; ERROR CONSTANTS
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-OWNER-ONLY-OPERATION (err u101))
(define-constant ERR-RECORD-NOT-FOUND (err u102))
(define-constant ERR-DUPLICATE-ENTRY (err u103))
(define-constant ERR-INVALID-EMISSION-AMOUNT (err u104))
(define-constant ERR-INVALID-OFFSET-AMOUNT (err u105))
(define-constant ERR-INSUFFICIENT-EMISSIONS-FOR-OFFSET (err u106))
(define-constant ERR-INVALID-EMPLOYEE-COUNT (err u107))
(define-constant ERR-ORGANIZATION-NOT-REGISTERED (err u108))
(define-constant ERR-ORGANIZATION-ALREADY-EXISTS (err u109))
(define-constant ERR-NOT-A-VERIFIER (err u110))
(define-constant ERR-INVALID-CATEGORY (err u111))
(define-constant ERR-INVALID-DESCRIPTION (err u112))
(define-constant ERR-INVALID-PRINCIPAL (err u113))

;; CONFIGURATION CONSTANTS
(define-constant contract-administrator tx-sender)
(define-constant maximum-description-length u100)
(define-constant maximum-category-length u20)
(define-constant minimum-emission-amount u1)

;; EMISSION CATEGORY DEFINITIONS
(define-constant emission-category-transportation "transportation")
(define-constant emission-category-energy "energy")
(define-constant emission-category-food "food")
(define-constant emission-category-waste "waste")
(define-constant emission-category-manufacturing "manufacturing")

;; GLOBAL STATE VARIABLES
(define-data-var global-emission-total uint u0)
(define-data-var global-offset-total uint u0)
(define-data-var platform-active bool true)

;; DATA STRUCTURE: Individual User Footprint Summary
(define-map individual-carbon-footprint
  principal
  {
    cumulative-emissions: uint,
    cumulative-offsets: uint,
    last-activity-block: uint,
    registration-block: uint
  }
)

;; DATA STRUCTURE: Detailed Emission Entry Records
(define-map emission-entry-ledger
  { emitter-principal: principal, entry-identifier: uint }
  {
    emission-quantity: uint,
    emission-classification: (string-ascii 20),
    entry-description: (string-ascii 100),
    recorded-at-block: uint,
    verification-status: bool,
    verifier-principal: (optional principal)
  }
)

;; DATA STRUCTURE: Entry Counter per User
(define-map user-entry-counter principal uint)

;; DATA STRUCTURE: Category Aggregation Tracker
(define-map category-emission-aggregator (string-ascii 20) uint)

;; DATA STRUCTURE: Authorized Verifier Registry
(define-map authorized-verifier-registry principal bool)

;; DATA STRUCTURE: Corporate Entity Emissions
(define-map corporate-emission-profile
  principal
  {
    total-organizational-emissions: uint,
    workforce-size: uint,
    registration-timestamp: uint,
    last-report-timestamp: uint,
    verification-tier: uint
  }
)

;; DATA STRUCTURE: Offset Transaction History
(define-map offset-transaction-log
  { offset-owner: principal, offset-id: uint }
  {
    offset-amount: uint,
    offset-timestamp: uint,
    offset-method: (string-ascii 50)
  }
)

(define-map user-offset-counter principal uint)

;; VALIDATION HELPER FUNCTIONS

(define-private (is-valid-category (category (string-ascii 20)))
  (or
    (is-eq category emission-category-transportation)
    (or (is-eq category emission-category-energy)
    (or (is-eq category emission-category-food)
    (or (is-eq category emission-category-waste)
        (is-eq category emission-category-manufacturing)))))
)

(define-private (is-valid-description (description (string-ascii 100)))
  (and 
    (> (len description) u0)
    (<= (len description) maximum-description-length))
)

(define-private (is-valid-offset-description (description (string-ascii 50)))
  (and 
    (> (len description) u0)
    (<= (len description) u50))
)

(define-private (is-valid-principal (principal-to-check principal))
  (not (is-eq principal-to-check contract-administrator))
)

(define-private (is-non-zero-principal (principal-to-check principal))
  (is-standard principal-to-check)
)

;; QUERY FUNCTIONS: Individual User Data Retrieval

(define-read-only (get-individual-footprint-summary (user-principal principal))
  (ok (default-to
    {
      cumulative-emissions: u0,
      cumulative-offsets: u0,
      last-activity-block: u0,
      registration-block: u0
    }
    (map-get? individual-carbon-footprint user-principal)))
)

(define-read-only (get-user-net-carbon-footprint (user-principal principal))
  (let (
    (footprint-data (default-to
      {
        cumulative-emissions: u0,
        cumulative-offsets: u0,
        last-activity-block: u0,
        registration-block: u0
      }
      (map-get? individual-carbon-footprint user-principal)))
  )
    (ok (- (get cumulative-emissions footprint-data) 
           (get cumulative-offsets footprint-data))))
)

(define-read-only (retrieve-emission-entry (emitter-principal principal) (entry-id uint))
  (ok (map-get? emission-entry-ledger 
    { emitter-principal: emitter-principal, entry-identifier: entry-id }))
)

(define-read-only (get-total-entries-for-user (user-principal principal))
  (ok (default-to u0 (map-get? user-entry-counter user-principal)))
)

(define-read-only (check-verifier-authorization (potential-verifier principal))
  (ok (default-to false (map-get? authorized-verifier-registry potential-verifier)))
)

;; QUERY FUNCTIONS: Global Statistics and Analytics

(define-read-only (get-platform-total-emissions)
  (ok (var-get global-emission-total))
)

(define-read-only (get-platform-total-offsets)
  (ok (var-get global-offset-total))
)

(define-read-only (calculate-global-net-emissions)
  (ok (- (var-get global-emission-total) (var-get global-offset-total)))
)

(define-read-only (get-emissions-by-category (category-name (string-ascii 20)))
  (ok (default-to u0 (map-get? category-emission-aggregator category-name)))
)

(define-read-only (is-platform-operational)
  (ok (var-get platform-active))
)

;; QUERY FUNCTIONS: Corporate Entity Data

(define-read-only (get-corporate-emission-data (organization-principal principal))
  (ok (map-get? corporate-emission-profile organization-principal))
)

(define-read-only (calculate-per-employee-emissions (organization-principal principal))
  (let (
    (org-profile (unwrap! (map-get? corporate-emission-profile organization-principal) 
                          ERR-ORGANIZATION-NOT-REGISTERED))
  )
    (ok (/ (get total-organizational-emissions org-profile) 
           (get workforce-size org-profile))))
)

(define-read-only (get-offset-history (user-principal principal) (offset-id uint))
  (ok (map-get? offset-transaction-log 
    { offset-owner: user-principal, offset-id: offset-id }))
)

(define-read-only (get-user-total-offsets (user-principal principal))
  (ok (default-to u0 (map-get? user-offset-counter user-principal)))
)

;; TRANSACTION FUNCTIONS: Emission Recording

(define-public (record-carbon-emission 
  (emission-amount uint) 
  (category (string-ascii 20)) 
  (description (string-ascii 100)))
  (let (
    (recording-user tx-sender)
    (current-entry-count (default-to u0 (map-get? user-entry-counter recording-user)))
    (next-entry-id (+ current-entry-count u1))
    (existing-footprint (default-to
      {
        cumulative-emissions: u0,
        cumulative-offsets: u0,
        last-activity-block: u0,
        registration-block: stacks-block-height
      }
      (map-get? individual-carbon-footprint recording-user)))
    (category-current-total (default-to u0 (map-get? category-emission-aggregator category)))
  )
    ;; Validation checks
    (asserts! (>= emission-amount minimum-emission-amount) ERR-INVALID-EMISSION-AMOUNT)
    (asserts! (is-valid-category category) ERR-INVALID-CATEGORY)
    (asserts! (is-valid-description description) ERR-INVALID-DESCRIPTION)
    
    ;; Store emission entry record
    (map-set emission-entry-ledger
      { emitter-principal: recording-user, entry-identifier: next-entry-id }
      {
        emission-quantity: emission-amount,
        emission-classification: category,
        entry-description: description,
        recorded-at-block: stacks-block-height,
        verification-status: false,
        verifier-principal: none
      }
    )
    
    ;; Update user entry counter
    (map-set user-entry-counter recording-user next-entry-id)
    
    ;; Update individual footprint summary
    (map-set individual-carbon-footprint recording-user
      {
        cumulative-emissions: (+ (get cumulative-emissions existing-footprint) emission-amount),
        cumulative-offsets: (get cumulative-offsets existing-footprint),
        last-activity-block: stacks-block-height,
        registration-block: (get registration-block existing-footprint)
      }
    )
    
    ;; Aggregate category totals
    (map-set category-emission-aggregator category 
      (+ category-current-total emission-amount))
    
    ;; Update global emission total
    (var-set global-emission-total 
      (+ (var-get global-emission-total) emission-amount))
    
    (ok next-entry-id))
)

;; TRANSACTION FUNCTIONS: Carbon Offset Operations

(define-public (register-carbon-offset 
  (offset-amount uint) 
  (offset-description (string-ascii 50)))
  (let (
    (offsetting-user tx-sender)
    (current-offset-count (default-to u0 (map-get? user-offset-counter offsetting-user)))
    (next-offset-id (+ current-offset-count u1))
    (user-footprint (default-to
      {
        cumulative-emissions: u0,
        cumulative-offsets: u0,
        last-activity-block: u0,
        registration-block: stacks-block-height
      }
      (map-get? individual-carbon-footprint offsetting-user)))
    (current-net-emissions (- (get cumulative-emissions user-footprint) 
                             (get cumulative-offsets user-footprint)))
  )
    ;; Validation checks
    (asserts! (> offset-amount u0) ERR-INVALID-OFFSET-AMOUNT)
    (asserts! (<= offset-amount current-net-emissions) 
              ERR-INSUFFICIENT-EMISSIONS-FOR-OFFSET)
    (asserts! (is-valid-offset-description offset-description) ERR-INVALID-DESCRIPTION)
    
    ;; Record offset transaction
    (map-set offset-transaction-log
      { offset-owner: offsetting-user, offset-id: next-offset-id }
      {
        offset-amount: offset-amount,
        offset-timestamp: stacks-block-height,
        offset-method: offset-description
      }
    )
    
    ;; Update offset counter
    (map-set user-offset-counter offsetting-user next-offset-id)
    
    ;; Update user footprint with new offset
    (map-set individual-carbon-footprint offsetting-user
      {
        cumulative-emissions: (get cumulative-emissions user-footprint),
        cumulative-offsets: (+ (get cumulative-offsets user-footprint) offset-amount),
        last-activity-block: stacks-block-height,
        registration-block: (get registration-block user-footprint)
      }
    )
    
    ;; Update global offset total
    (var-set global-offset-total 
      (+ (var-get global-offset-total) offset-amount))
    
    (ok next-offset-id))
)

;; TRANSACTION FUNCTIONS: Verification System

(define-public (verify-emission-entry 
  (emitter-principal principal) 
  (entry-id uint))
  (let (
    (verifying-principal tx-sender)
    (emission-record (unwrap! 
      (map-get? emission-entry-ledger 
        { emitter-principal: emitter-principal, entry-identifier: entry-id })
      ERR-RECORD-NOT-FOUND))
  )
    ;; Authorization check
    (asserts! (default-to false (map-get? authorized-verifier-registry verifying-principal))
              ERR-NOT-A-VERIFIER)
    
    ;; Validate emitter principal
    (asserts! (is-non-zero-principal emitter-principal) ERR-INVALID-PRINCIPAL)
    
    ;; Validate entry-id is positive
    (asserts! (> entry-id u0) ERR-RECORD-NOT-FOUND)
    
    ;; Update emission record with verification
    (map-set emission-entry-ledger
      { emitter-principal: emitter-principal, entry-identifier: entry-id }
      (merge emission-record 
        { 
          verification-status: true,
          verifier-principal: (some verifying-principal)
        })
    )
    
    (ok true))
)

(define-public (authorize-verifier (new-verifier principal))
  (begin
    (asserts! (is-eq tx-sender contract-administrator) ERR-OWNER-ONLY-OPERATION)
    (asserts! (not (is-eq new-verifier contract-administrator)) ERR-INVALID-PRINCIPAL)
    (map-set authorized-verifier-registry new-verifier true)
    (ok true))
)

(define-public (revoke-verifier-authorization (verifier-to-remove principal))
  (begin
    (asserts! (is-eq tx-sender contract-administrator) ERR-OWNER-ONLY-OPERATION)
    (asserts! (not (is-eq verifier-to-remove contract-administrator)) ERR-INVALID-PRINCIPAL)
    (map-set authorized-verifier-registry verifier-to-remove false)
    (ok true))
)

;; TRANSACTION FUNCTIONS: Corporate Entity Management

(define-public (register-corporate-entity (initial-workforce-size uint))
  (let (
    (registering-organization tx-sender)
  )
    ;; Validation checks
    (asserts! (is-none (map-get? corporate-emission-profile registering-organization))
              ERR-ORGANIZATION-ALREADY-EXISTS)
    (asserts! (> initial-workforce-size u0) ERR-INVALID-EMPLOYEE-COUNT)
    
    ;; Create corporate profile
    (map-set corporate-emission-profile registering-organization
      {
        total-organizational-emissions: u0,
        workforce-size: initial-workforce-size,
        registration-timestamp: stacks-block-height,
        last-report-timestamp: stacks-block-height,
        verification-tier: u0
      }
    )
    
    (ok true))
)

(define-public (submit-corporate-emission-report (reported-emission-amount uint))
  (let (
    (reporting-organization tx-sender)
    (organization-profile (unwrap! 
      (map-get? corporate-emission-profile reporting-organization)
      ERR-ORGANIZATION-NOT-REGISTERED))
  )
    ;; Validation
    (asserts! (> reported-emission-amount u0) ERR-INVALID-EMISSION-AMOUNT)
    
    ;; Update organizational emissions
    (map-set corporate-emission-profile reporting-organization
      {
        total-organizational-emissions: (+ (get total-organizational-emissions organization-profile) 
                                          reported-emission-amount),
        workforce-size: (get workforce-size organization-profile),
        registration-timestamp: (get registration-timestamp organization-profile),
        last-report-timestamp: stacks-block-height,
        verification-tier: (get verification-tier organization-profile)
      }
    )
    
    ;; Update global emissions
    (var-set global-emission-total 
      (+ (var-get global-emission-total) reported-emission-amount))
    
    (ok true))
)

(define-public (update-workforce-size (new-employee-count uint))
  (let (
    (updating-organization tx-sender)
    (organization-profile (unwrap! 
      (map-get? corporate-emission-profile updating-organization)
      ERR-ORGANIZATION-NOT-REGISTERED))
  )
    ;; Validation
    (asserts! (> new-employee-count u0) ERR-INVALID-EMPLOYEE-COUNT)
    
    ;; Update workforce size
    (map-set corporate-emission-profile updating-organization
      (merge organization-profile { workforce-size: new-employee-count })
    )
    
    (ok true))
)

;; ADMINISTRATIVE FUNCTIONS

(define-public (toggle-platform-status)
  (begin
    (asserts! (is-eq tx-sender contract-administrator) ERR-OWNER-ONLY-OPERATION)
    (var-set platform-active (not (var-get platform-active)))
    (ok (var-get platform-active)))
)

;; CONTRACT INITIALIZATION
(begin
  (map-set authorized-verifier-registry contract-administrator true)
)