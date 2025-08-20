;; Prismatic Asset Conductor Protocol
;; Advanced digital asset management system providing comprehensive lifecycle control
;; Handles creation, modification, ownership transfers, and access governance for prismatic digital entities
;; Implements robust validation layers and permission-based access control mechanisms

;; -----------------------------
;; System Configuration Constants
;; -----------------------------

;; Primary system authority established at contract initialization
(define-constant PROTOCOL-SOVEREIGN tx-sender)

;; Operation status indicators for transaction responses
(define-constant FAULT-MALFORMED-IDENTIFIER (err u303))
(define-constant FAULT-INVALID-SCALE-VALUE (err u304))
(define-constant FAULT-AUTHORIZATION-FAILURE (err u305))
(define-constant FAULT-RESTRICTED-OPERATION (err u307))
(define-constant FAULT-SECURITY-BREACH (err u308))
(define-constant FAULT-ENTITY-MISSING (err u301))
(define-constant FAULT-COLLISION-DETECTED (err u302))
(define-constant FAULT-TARGET-VALIDATION-ERROR (err u306))

;; -----------------------------
;; Persistent Data Structures
;; -----------------------------

;; Global counter tracking total registered prismatic entities
(define-data-var prismatic-entity-counter uint u0)

;; Core repository mapping entity identifiers to comprehensive metadata
(define-map prismatic-repository
  { entity-id: uint }
  {
    identifier-tag: (string-ascii 64),
    entity-owner: principal,
    scale-factor: uint,
    creation-height: uint,
    descriptive-text: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control matrix governing entity visibility permissions
(define-map visibility-control-matrix
  { entity-id: uint, accessor: principal }
  { access-granted: bool }
)

;; -----------------------------
;; Internal Validation Logic
;; -----------------------------

;; Verify accessor principal matches entity ownership record
(define-private (confirm-entity-ownership (entity-id uint) (claimant principal))
  (match (map-get? prismatic-repository { entity-id: entity-id })
    repository-record (is-eq (get entity-owner repository-record) claimant)
    false
  )
)

;; Retrieve scale factor from repository record with safe default
(define-private (retrieve-scale-factor (entity-id uint))
  (default-to u0 
    (get scale-factor 
      (map-get? prismatic-repository { entity-id: entity-id })
    )
  )
)

;; Validate individual classification tag structure and content
(define-private (validate-single-tag (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Comprehensive validation for complete classification tag collection
(define-private (validate-tag-collection (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter validate-single-tag tag-list)) (len tag-list))
  )
)

;; String length boundary verification for text fields
(define-private (verify-string-boundaries (text (string-ascii 64)) (lower-bound uint) (upper-bound uint))
  (and 
    (>= (len text) lower-bound)
    (<= (len text) upper-bound)
  )
)

;; Thread-safe increment operation for entity counter
(define-private (advance-entity-counter)
  (let ((current-count (var-get prismatic-entity-counter)))
    (var-set prismatic-entity-counter (+ current-count u1))
    (ok current-count)
  )
)

;; Repository existence verification for given entity identifier
(define-private (entity-exists-in-repository (entity-id uint))
  (is-some (map-get? prismatic-repository { entity-id: entity-id }))
)

;; -----------------------------
;; Public Interface Functions
;; -----------------------------

;; Validate identifier tag format compliance
(define-public (validate-identifier-format (identifier-tag (string-ascii 64)))
  (ok (and (> (len identifier-tag) u0) (<= (len identifier-tag) u64)))
)

;; Execute ownership transfer between principals
(define-public (execute-ownership-transfer (entity-id uint) (successor-owner principal))
  (let
    (
      (repository-record (unwrap! (map-get? prismatic-repository { entity-id: entity-id }) FAULT-ENTITY-MISSING))
    )
    (asserts! (entity-exists-in-repository entity-id) FAULT-ENTITY-MISSING)
    (asserts! (is-eq (get entity-owner repository-record) tx-sender) FAULT-AUTHORIZATION-FAILURE)

    ;; Execute repository update with new ownership data
    (map-set prismatic-repository
      { entity-id: entity-id }
      (merge repository-record { entity-owner: successor-owner })
    )
    (ok true)
  )
)

;; Initialize new prismatic entity in the repository system
(define-public (initialize-prismatic-entity (identifier-tag (string-ascii 64)) (scale-factor uint) (descriptive-text (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-entity-id (+ (var-get prismatic-entity-counter) u1))
    )
    ;; Comprehensive input parameter validation
    (asserts! (and (> (len identifier-tag) u0) (< (len identifier-tag) u65)) FAULT-MALFORMED-IDENTIFIER)
    (asserts! (and (> scale-factor u0) (< scale-factor u1000000000)) FAULT-INVALID-SCALE-VALUE)
    (asserts! (and (> (len descriptive-text) u0) (< (len descriptive-text) u129)) FAULT-MALFORMED-IDENTIFIER)
    (asserts! (validate-tag-collection classification-tags) FAULT-MALFORMED-IDENTIFIER)

    ;; Create comprehensive repository entry
    (map-insert prismatic-repository
      { entity-id: next-entity-id }
      {
        identifier-tag: identifier-tag,
        entity-owner: tx-sender,
        scale-factor: scale-factor,
        creation-height: block-height,
        descriptive-text: descriptive-text,
        classification-tags: classification-tags
      }
    )

    ;; Establish initial access control permissions for creator
    (map-insert visibility-control-matrix
      { entity-id: next-entity-id, accessor: tx-sender }
      { access-granted: true }
    )

    ;; Update global counter and return new entity identifier
    (var-set prismatic-entity-counter next-entity-id)
    (ok next-entity-id)
  )
)

;; Retrieve descriptive text content for specified entity
(define-public (retrieve-entity-description (entity-id uint))
  (let
    (
      (repository-record (unwrap! (map-get? prismatic-repository { entity-id: entity-id }) FAULT-ENTITY-MISSING))
    )
    (ok (get descriptive-text repository-record))
  )
)

;; Validate accessor permissions for entity visibility
(define-public (validate-access-permissions (entity-id uint) (accessor principal))
  (let
    (
      (access-record (map-get? visibility-control-matrix { entity-id: entity-id, accessor: accessor }))
    )
    (ok (is-some access-record))
  )
)

;; Calculate total classification tags for specified entity
(define-public (calculate-tag-count (entity-id uint))
  (let
    (
      (repository-record (unwrap! (map-get? prismatic-repository { entity-id: entity-id }) FAULT-ENTITY-MISSING))
    )
    (ok (len (get classification-tags repository-record)))
  )
)

;; Update comprehensive entity metadata with new values
(define-public (update-entity-metadata (entity-id uint) (revised-identifier (string-ascii 64)) (revised-scale uint) (revised-description (string-ascii 128)) (revised-tags (list 10 (string-ascii 32))))
  (let
    (
      (repository-record (unwrap! (map-get? prismatic-repository { entity-id: entity-id }) FAULT-ENTITY-MISSING))
    )
    ;; Authorization and data validation checks
    (asserts! (entity-exists-in-repository entity-id) FAULT-ENTITY-MISSING)
    (asserts! (is-eq (get entity-owner repository-record) tx-sender) FAULT-AUTHORIZATION-FAILURE)
    (asserts! (and (> (len revised-identifier) u0) (< (len revised-identifier) u65)) FAULT-MALFORMED-IDENTIFIER)
    (asserts! (and (> revised-scale u0) (< revised-scale u1000000000)) FAULT-INVALID-SCALE-VALUE)
    (asserts! (and (> (len revised-description) u0) (< (len revised-description) u129)) FAULT-MALFORMED-IDENTIFIER)
    (asserts! (validate-tag-collection revised-tags) FAULT-MALFORMED-IDENTIFIER)

    ;; Execute comprehensive repository update operation
    (map-set prismatic-repository
      { entity-id: entity-id }
      (merge repository-record { 
        identifier-tag: revised-identifier, 
        scale-factor: revised-scale, 
        descriptive-text: revised-description, 
        classification-tags: revised-tags 
      })
    )
    (ok true)
  )
)

;; Execute permanent entity removal from repository system
(define-public (execute-entity-removal (entity-id uint))
  (let
    (
      (repository-record (unwrap! (map-get? prismatic-repository { entity-id: entity-id }) FAULT-ENTITY-MISSING))
    )
    (asserts! (entity-exists-in-repository entity-id) FAULT-ENTITY-MISSING)
    (asserts! (is-eq (get entity-owner repository-record) tx-sender) FAULT-AUTHORIZATION-FAILURE)

    ;; Execute permanent repository deletion
    (map-delete prismatic-repository { entity-id: entity-id })
    (ok true)
  )
)

