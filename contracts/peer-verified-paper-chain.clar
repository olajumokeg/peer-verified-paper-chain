;; peer-verified-paper-chain
;; System-wide error definitions and access control constants
(define-constant VAULT_OWNER tx-sender)
(define-constant ERR_PERMISSION_DENIED (err u305))
(define-constant ERR_INVALID_CREDENTIALS (err u300))
(define-constant ERR_DOCUMENT_NOT_FOUND (err u301))
(define-constant ERR_DUPLICATE_SUBMISSION (err u302))
(define-constant ERR_MALFORMED_DOCUMENT_NAME (err u303))
(define-constant ERR_DOCUMENT_SIZE_VIOLATION (err u304))

;; Sequential identifier management for manuscript tracking
(define-data-var manuscript-counter uint u0)

;; Core data structures for manuscript metadata storage
(define-map manuscript-registry
  { manuscript-idx: uint }
  {
    document-name: (string-ascii 80),
    document-creator: principal,
    content-size: uint,
    registration-height: uint,
    summary-text: (string-ascii 256),
    taxonomy-labels: (list 8 (string-ascii 40))
  }
)

;; Permission management system for document access
(define-map permission-matrix
  { manuscript-idx: uint, user-principal: principal }
  { read-authorized: bool }
)

;; Validation utilities for input sanitization and verification
(define-private (manuscript-is-registered (manuscript-idx uint))
  (is-some (map-get? manuscript-registry { manuscript-idx: manuscript-idx }))
)

(define-private (validate-taxonomy-label (label-text (string-ascii 40)))
  (and 
    (> (len label-text) u0)
    (< (len label-text) u41)
  )
)

(define-private (validate-taxonomy-collection (label-collection (list 8 (string-ascii 40))))
  (and
    (> (len label-collection) u0)
    (<= (len label-collection) u8)
    (is-eq (len (filter validate-taxonomy-label label-collection)) (len label-collection))
  )
)

(define-private (verify-document-ownership (manuscript-idx uint) (user-principal principal))
  (match (map-get? manuscript-registry { manuscript-idx: manuscript-idx })
    manuscript-details (is-eq (get document-creator manuscript-details) user-principal)
    false
  )
)

(define-private (extract-content-size (manuscript-idx uint))
  (default-to u0 
    (get content-size 
      (map-get? manuscript-registry { manuscript-idx: manuscript-idx })
    )
  )
)

;; Primary manuscript registration interface with comprehensive validation
(define-public (submit-manuscript-for-archival (document-name (string-ascii 80)) (content-size uint) (summary-text (string-ascii 256)) (taxonomy-labels (list 8 (string-ascii 40))))
  (let
    (
      (new-manuscript-id (+ (var-get manuscript-counter) u1))
    )
    ;; Document name validation protocols
    (asserts! (> (len document-name) u0) ERR_MALFORMED_DOCUMENT_NAME)
    (asserts! (< (len document-name) u81) ERR_MALFORMED_DOCUMENT_NAME)
    ;; Content size boundary verification
    (asserts! (> content-size u0) ERR_DOCUMENT_SIZE_VIOLATION)
    (asserts! (< content-size u2000000000) ERR_DOCUMENT_SIZE_VIOLATION)
    ;; Summary text length constraints
    (asserts! (> (len summary-text) u0) ERR_MALFORMED_DOCUMENT_NAME)
    (asserts! (< (len summary-text) u257) ERR_MALFORMED_DOCUMENT_NAME)
    ;; Taxonomy validation framework
    (asserts! (validate-taxonomy-collection taxonomy-labels) ERR_MALFORMED_DOCUMENT_NAME)

    ;; Register manuscript metadata in distributed ledger
    (map-insert manuscript-registry
      { manuscript-idx: new-manuscript-id }
      {
        document-name: document-name,
        document-creator: tx-sender,
        content-size: content-size,
        registration-height: block-height,
        summary-text: summary-text,
        taxonomy-labels: taxonomy-labels
      }
    )

    ;; Initialize access control for manuscript author
    (map-insert permission-matrix
      { manuscript-idx: new-manuscript-id, user-principal: tx-sender }
      { read-authorized: true }
    )

    ;; Increment global manuscript sequence counter
    (var-set manuscript-counter new-manuscript-id)
    (ok new-manuscript-id)
  )
)

;; Secondary registration pathway with enhanced readability structure
(define-public (archive-new-document (document-name (string-ascii 80)) (content-size uint) (summary-text (string-ascii 256)) (taxonomy-labels (list 8 (string-ascii 40))))
  (let
    (
      (assigned-manuscript-id (+ (var-get manuscript-counter) u1))
    )
    ;; Document title verification suite
    (asserts! (> (len document-name) u0) ERR_MALFORMED_DOCUMENT_NAME)
    (asserts! (< (len document-name) u81) ERR_MALFORMED_DOCUMENT_NAME)
    ;; File size constraint validation
    (asserts! (> content-size u0) ERR_DOCUMENT_SIZE_VIOLATION)
    (asserts! (< content-size u2000000000) ERR_DOCUMENT_SIZE_VIOLATION)
    ;; Abstract length boundary checks
    (asserts! (> (len summary-text) u0) ERR_MALFORMED_DOCUMENT_NAME)
    (asserts! (< (len summary-text) u257) ERR_MALFORMED_DOCUMENT_NAME)
    ;; Keyword taxonomy validation
    (asserts! (validate-taxonomy-collection taxonomy-labels) ERR_MALFORMED_DOCUMENT_NAME)

    ;; Insert manuscript record into blockchain storage
    (map-insert manuscript-registry
      { manuscript-idx: assigned-manuscript-id }
      {
        document-name: document-name,
        document-creator: tx-sender,
        content-size: content-size,
        registration-height: block-height,
        summary-text: summary-text,
        taxonomy-labels: taxonomy-labels
      }
    )

    ;; Establish initial permission structure for document creator
    (map-insert permission-matrix
      { manuscript-idx: assigned-manuscript-id, user-principal: tx-sender }
      { read-authorized: true }
    )

    ;; Update sequential identifier tracking mechanism
    (var-set manuscript-counter assigned-manuscript-id)
    (ok assigned-manuscript-id)
  )
)

;; Manuscript metadata modification interface for authorized users
(define-public (revise-manuscript-details (manuscript-idx uint) (updated-name (string-ascii 80)) (updated-size uint) (updated-summary (string-ascii 256)) (updated-taxonomy (list 8 (string-ascii 40))))
  (let
    (
      (current-manuscript-data (unwrap! (map-get? manuscript-registry { manuscript-idx: manuscript-idx }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; Verify manuscript existence in registry
    (asserts! (manuscript-is-registered manuscript-idx) ERR_DOCUMENT_NOT_FOUND)
    ;; Validate user authorization for modification
    (asserts! (is-eq (get document-creator current-manuscript-data) tx-sender) ERR_PERMISSION_DENIED)

    ;; Updated document name validation checks
    (asserts! (> (len updated-name) u0) ERR_MALFORMED_DOCUMENT_NAME)
    (asserts! (< (len updated-name) u81) ERR_MALFORMED_DOCUMENT_NAME)
    ;; Updated size constraint verification
    (asserts! (> updated-size u0) ERR_DOCUMENT_SIZE_VIOLATION)
    (asserts! (< updated-size u2000000000) ERR_DOCUMENT_SIZE_VIOLATION)
    ;; Updated summary length validation
    (asserts! (> (len updated-summary) u0) ERR_MALFORMED_DOCUMENT_NAME)
    (asserts! (< (len updated-summary) u257) ERR_MALFORMED_DOCUMENT_NAME)
    ;; Updated taxonomy structure verification
    (asserts! (validate-taxonomy-collection updated-taxonomy) ERR_MALFORMED_DOCUMENT_NAME)

    ;; Apply metadata modifications while preserving immutable attributes
    (map-set manuscript-registry
      { manuscript-idx: manuscript-idx }
      (merge current-manuscript-data { 
        document-name: updated-name, 
        content-size: updated-size, 
        summary-text: updated-summary, 
        taxonomy-labels: updated-taxonomy 
      })
    )
    (ok true)
  )
)

;; Document removal interface for manuscript withdrawal from archive
(define-public (remove-manuscript-from-vault (manuscript-idx uint))
  (let
    (
      (target-manuscript-data (unwrap! (map-get? manuscript-registry { manuscript-idx: manuscript-idx }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; Confirm manuscript exists in system
    (asserts! (manuscript-is-registered manuscript-idx) ERR_DOCUMENT_NOT_FOUND)
    ;; Verify user has removal authority
    (asserts! (is-eq (get document-creator target-manuscript-data) tx-sender) ERR_PERMISSION_DENIED)

    ;; Execute manuscript removal from distributed storage
    (map-delete manuscript-registry { manuscript-idx: manuscript-idx })
    (ok true)
  )
)

;; User interface generation utilities for frontend rendering

;; Comprehensive manuscript display formatter for web interface
(define-public (format-manuscript-presentation (manuscript-idx uint))
  (let
    (
      (manuscript-details (unwrap! (map-get? manuscript-registry { manuscript-idx: manuscript-idx }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; Generate structured display data for UI consumption
    (ok {
      interface-header: "Quantum Manuscript Vault - Document Details",
      document-name: (get document-name manuscript-details),
      document-creator: (get document-creator manuscript-details),
      summary-text: (get summary-text manuscript-details),
      taxonomy-labels: (get taxonomy-labels manuscript-details)
    })
  )
)

;; Manuscript metadata extraction for rendering systems
(define-public (construct-manuscript-view (manuscript-idx uint))
  (let
    (
      (manuscript-details (unwrap! (map-get? manuscript-registry { manuscript-idx: manuscript-idx }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; Build comprehensive data structure for frontend consumption
    (ok {
      name: (get document-name manuscript-details),
      creator: (get document-creator manuscript-details),
      size: (get content-size manuscript-details),
      summary: (get summary-text manuscript-details),
      taxonomy: (get taxonomy-labels manuscript-details)
    })
  )
)

;; High-performance read operations for efficient data access

;; Lightweight manuscript information extraction interface
(define-public (fetch-manuscript-essentials (manuscript-idx uint))
  (let
    (
      (manuscript-details (unwrap! (map-get? manuscript-registry { manuscript-idx: manuscript-idx }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; Return core manuscript identification data for optimal performance
    (ok {
      document-name: (get document-name manuscript-details),
      document-creator: (get document-creator manuscript-details),
      content-size: (get content-size manuscript-details)
    })
  )
)

;; Performance-optimized minimal manuscript data retrieval
(define-public (fetch-manuscript-core (manuscript-idx uint))
  (let
    (
      (manuscript-details (unwrap! (map-get? manuscript-registry { manuscript-idx: manuscript-idx }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; Deliver essential identification elements with maximum computational efficiency
    (ok {
      document-name: (get document-name manuscript-details),
      document-creator: (get document-creator manuscript-details)
    })
  )
)

;; Dedicated summary text extraction utility for preview systems
(define-public (extract-manuscript-summary (manuscript-idx uint))
  (let
    (
      (manuscript-details (unwrap! (map-get? manuscript-registry { manuscript-idx: manuscript-idx }) ERR_DOCUMENT_NOT_FOUND))
    )
    (ok (get summary-text manuscript-details))
  )
)

;; Manuscript submission validation framework for pre-registration verification
(define-public (verify-submission-parameters (document-name (string-ascii 80)) (content-size uint) (summary-text (string-ascii 256)) (taxonomy-labels (list 8 (string-ascii 40))))
  (begin
    ;; Document name parameter validation suite
    (asserts! (> (len document-name) u0) ERR_MALFORMED_DOCUMENT_NAME)
    (asserts! (< (len document-name) u81) ERR_MALFORMED_DOCUMENT_NAME)

    ;; Content size boundary verification protocols
    (asserts! (> content-size u0) ERR_DOCUMENT_SIZE_VIOLATION)
    (asserts! (< content-size u2000000000) ERR_DOCUMENT_SIZE_VIOLATION)

    ;; Summary text length constraint validation
    (asserts! (> (len summary-text) u0) ERR_MALFORMED_DOCUMENT_NAME)
    (asserts! (< (len summary-text) u257) ERR_MALFORMED_DOCUMENT_NAME)

    ;; Taxonomy label structure and format verification
    (asserts! (validate-taxonomy-collection taxonomy-labels) ERR_MALFORMED_DOCUMENT_NAME)

    ;; Comprehensive validation completed successfully
    (ok true)
  )
)


;; Current manuscript counter retrieval for system monitoring
(define-public (get-current-manuscript-count)
  (ok (var-get manuscript-counter))
)

;; Manuscript registration block height retrieval for audit trails
(define-public (fetch-registration-block (manuscript-idx uint))
  (let
    (
      (manuscript-details (unwrap! (map-get? manuscript-registry { manuscript-idx: manuscript-idx }) ERR_DOCUMENT_NOT_FOUND))
    )
    (ok (get registration-height manuscript-details))
  )
)

;; Taxonomy label extraction for search and categorization systems
(define-public (extract-manuscript-taxonomy (manuscript-idx uint))
  (let
    (
      (manuscript-details (unwrap! (map-get? manuscript-registry { manuscript-idx: manuscript-idx }) ERR_DOCUMENT_NOT_FOUND))
    )
    (ok (get taxonomy-labels manuscript-details))
  )
)

