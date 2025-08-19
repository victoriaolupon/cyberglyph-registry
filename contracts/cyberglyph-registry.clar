;; CyberGlyph Management Hub
;; Facilitates secure registration, modification, and ownership transfer of digital collectibles
;; Implements multi-layered permission protocols and data validation systems

;; -----------------------------
;; System Configuration Constants
;; -----------------------------

;; Primary authority principal established during contract deployment
(define-constant NEXUS-AUTHORITY tx-sender)

;; Operational status indicators for transaction responses
(define-constant ERR-IDENTIFIER-MALFORMED (err u303))
(define-constant ERR-METRIC-OUT-OF-BOUNDS (err u304))
(define-constant ERR-UNAUTHORIZED-ACTION (err u305))
(define-constant ERR-RESTRICTED-OPERATION (err u307))
(define-constant ERR-SECURITY-BREACH (err u308))
(define-constant ERR-ARTIFACT-MISSING (err u301))
(define-constant ERR-ENTRY-COLLISION (err u302))
(define-constant ERR-TARGET-INVALID (err u306))

;; -----------------------------
;; Memory Storage Architecture
;; -----------------------------

;; Global counter maintaining total registered artifacts
(define-data-var nexus-archive-size uint u0)

;; Central repository for artifact metadata storage
(define-map chromavault-registry
  { artifact-id: uint }
  {
    identifier: (string-ascii 64),
    curator: principal,
    magnitude: uint,
    creation-height: uint,
    description: (string-ascii 128),
    taxonomies: (list 10 (string-ascii 32))
  }
)

;; Access control matrix for artifact visibility management
(define-map visibility-registry
  { artifact-id: uint, accessor: principal }
  { access-granted: bool }
)

;; -----------------------------
;; Verification Utility Functions
;; -----------------------------

;; Confirms if specified principal is the artifact curator
(define-private (confirm-curator-status? (artifact-id uint) (curator principal))
  (match (map-get? chromavault-registry { artifact-id: artifact-id })
    registry-data (is-eq (get curator registry-data) curator)
    false
  )
)

;; Retrieves magnitude value from registry entry
(define-private (fetch-artifact-magnitude (artifact-id uint))
  (default-to u0 
    (get magnitude 
      (map-get? chromavault-registry { artifact-id: artifact-id })
    )
  )
)

;; Validates individual taxonomy string format
(define-private (taxonomy-format-valid? (taxonomy (string-ascii 32)))
  (and 
    (> (len taxonomy) u0)
    (< (len taxonomy) u33)
  )
)

;; Ensures all taxonomies meet validation criteria
(define-private (validate-taxonomy-collection? (taxonomies (list 10 (string-ascii 32))))
  (and
    (> (len taxonomies) u0)
    (<= (len taxonomies) u10)
    (is-eq (len (filter taxonomy-format-valid? taxonomies)) (len taxonomies))
  )
)

;; Verifies string parameter length constraints
(define-private (string-length-check (text (string-ascii 64)) (min-length uint) (max-length uint))
  (and 
    (>= (len text) min-length)
    (<= (len text) max-length)
  )
)

;; Safely increments the global artifact counter
(define-private (advance-archive-counter)
  (let ((current-count (var-get nexus-archive-size)))
    (var-set nexus-archive-size (+ current-count u1))
    (ok current-count)
  )
)

;; Determines if artifact exists within the registry
(define-private (artifact-exists-check? (artifact-id uint))
  (is-some (map-get? chromavault-registry { artifact-id: artifact-id }))
)

;; -----------------------------
;; Public Interface Functions
;; -----------------------------

;; Validates identifier string format compliance
(define-public (validate-identifier-structure (identifier (string-ascii 64)))
  (ok (and (> (len identifier) u0) (<= (len identifier) u64)))
)

;; Transfers artifact ownership to designated principal
(define-public (reassign-artifact-ownership (artifact-id uint) (new-curator principal))
  (let
    (
      (registry-data (unwrap! (map-get? chromavault-registry { artifact-id: artifact-id }) ERR-ARTIFACT-MISSING))
    )
    (asserts! (artifact-exists-check? artifact-id) ERR-ARTIFACT-MISSING)
    (asserts! (is-eq (get curator registry-data) tx-sender) ERR-UNAUTHORIZED-ACTION)

    ;; Execute ownership transfer in registry
    (map-set chromavault-registry
      { artifact-id: artifact-id }
      (merge registry-data { curator: new-curator })
    )
    (ok true)
  )
)

;; Archives new artifact with comprehensive metadata
(define-public (archive-digital-artifact (identifier (string-ascii 64)) (magnitude uint) (description (string-ascii 128)) (taxonomies (list 10 (string-ascii 32))))
  (let
    (
      (next-artifact-id (+ (var-get nexus-archive-size) u1))
    )
    ;; Comprehensive input validation protocol
    (asserts! (and (> (len identifier) u0) (< (len identifier) u65)) ERR-IDENTIFIER-MALFORMED)
    (asserts! (and (> magnitude u0) (< magnitude u1000000000)) ERR-METRIC-OUT-OF-BOUNDS)
    (asserts! (and (> (len description) u0) (< (len description) u129)) ERR-IDENTIFIER-MALFORMED)
    (asserts! (validate-taxonomy-collection? taxonomies) ERR-IDENTIFIER-MALFORMED)

    ;; Create new registry entry with metadata
    (map-insert chromavault-registry
      { artifact-id: next-artifact-id }
      {
        identifier: identifier,
        curator: tx-sender,
        magnitude: magnitude,
        creation-height: block-height,
        description: description,
        taxonomies: taxonomies
      }
    )

    ;; Establish curator access permissions
    (map-insert visibility-registry
      { artifact-id: next-artifact-id, accessor: tx-sender }
      { access-granted: true }
    )

    ;; Update global counter and return artifact identifier
    (var-set nexus-archive-size next-artifact-id)
    (ok next-artifact-id)
  )
)

;; Retrieves artifact description metadata
(define-public (extract-artifact-description (artifact-id uint))
  (let
    (
      (registry-data (unwrap! (map-get? chromavault-registry { artifact-id: artifact-id }) ERR-ARTIFACT-MISSING))
    )
    (ok (get description registry-data))
  )
)

;; Determines accessor viewing permissions
(define-public (check-access-privileges (artifact-id uint) (accessor principal))
  (let
    (
      (permission-data (map-get? visibility-registry { artifact-id: artifact-id, accessor: accessor }))
    )
    (ok (is-some permission-data))
  )
)

;; Calculates total taxonomy count for artifact
(define-public (enumerate-artifact-taxonomies (artifact-id uint))
  (let
    (
      (registry-data (unwrap! (map-get? chromavault-registry { artifact-id: artifact-id }) ERR-ARTIFACT-MISSING))
    )
    (ok (len (get taxonomies registry-data)))
  )
)

;; Updates existing artifact metadata comprehensively
(define-public (revise-artifact-metadata (artifact-id uint) (revised-identifier (string-ascii 64)) (revised-magnitude uint) (revised-description (string-ascii 128)) (revised-taxonomies (list 10 (string-ascii 32))))
  (let
    (
      (registry-data (unwrap! (map-get? chromavault-registry { artifact-id: artifact-id }) ERR-ARTIFACT-MISSING))
    )
    ;; Authorization and validation checks
    (asserts! (artifact-exists-check? artifact-id) ERR-ARTIFACT-MISSING)
    (asserts! (is-eq (get curator registry-data) tx-sender) ERR-UNAUTHORIZED-ACTION)
    (asserts! (and (> (len revised-identifier) u0) (< (len revised-identifier) u65)) ERR-IDENTIFIER-MALFORMED)
    (asserts! (and (> revised-magnitude u0) (< revised-magnitude u1000000000)) ERR-METRIC-OUT-OF-BOUNDS)
    (asserts! (and (> (len revised-description) u0) (< (len revised-description) u129)) ERR-IDENTIFIER-MALFORMED)
    (asserts! (validate-taxonomy-collection? revised-taxonomies) ERR-IDENTIFIER-MALFORMED)

    ;; Apply comprehensive metadata updates
    (map-set chromavault-registry
      { artifact-id: artifact-id }
      (merge registry-data { 
        identifier: revised-identifier, 
        magnitude: revised-magnitude, 
        description: revised-description, 
        taxonomies: revised-taxonomies 
      })
    )
    (ok true)
  )
)

;; Permanently removes artifact from registry
(define-public (purge-artifact-record (artifact-id uint))
  (let
    (
      (registry-data (unwrap! (map-get? chromavault-registry { artifact-id: artifact-id }) ERR-ARTIFACT-MISSING))
    )
    (asserts! (artifact-exists-check? artifact-id) ERR-ARTIFACT-MISSING)
    (asserts! (is-eq (get curator registry-data) tx-sender) ERR-UNAUTHORIZED-ACTION)

    ;; Execute permanent registry deletion
    (map-delete chromavault-registry { artifact-id: artifact-id })
    (ok true)
  )
)

