;; Celestial Object Archive

;; =========================================
;; System State Variables and Core Constants
;; =========================================

;; Registry operator principal definition
(define-constant REGISTRY-OPERATOR tx-sender)

;; Protocol error response definitions
(define-constant ERR-DIMENSION-VALIDATION-FAILED (err u304))
(define-constant ERR-UNAUTHORIZED-ACCESS-ATTEMPT (err u305))
(define-constant ERR-BENEFICIARY-VALIDATION-ERROR (err u306))
(define-constant ERR-OPERATOR-RESTRICTED-ACTION (err u307))
(define-constant ERR-ACCESS-PERMISSIONS-DENIED (err u308))
(define-constant ERR-ARTIFACT-NOT-FOUND (err u301))
(define-constant ERR-ARTIFACT-DUPLICATE-EXISTS (err u302))
(define-constant ERR-NAME-VALIDATION-FAILURE (err u303))

;; Global artifact sequence counter
(define-data-var artifact-sequence-total uint u0)

;; Access control permission mapping structure
(define-map access-control-matrix
  { artifact-id: uint, accessor: principal }
  { access-granted: bool }
)

;; Primary artifact storage registry
(define-map artifact-registry-vault
  { artifact-id: uint }
  {
    title: (string-ascii 64),
    creator: principal,
    size-metric: uint,
    creation-block: uint,
    description: (string-ascii 128),
    tag-collection: (list 10 (string-ascii 32))
  }
)

;; =========================================
;; Internal Validation and Helper Functions
;; =========================================

;; Confirms artifact existence in registry vault
(define-private (artifact-exists-check (artifact-id uint))
  (is-some (map-get? artifact-registry-vault { artifact-id: artifact-id }))
)

;; Validates creator authorization for artifact
(define-private (creator-authorization-check (artifact-id uint) (creator principal))
  (match (map-get? artifact-registry-vault { artifact-id: artifact-id })
    artifact-record (is-eq (get creator artifact-record) creator)
    false
  )
)

;; Extracts size metric from artifact record
(define-private (extract-artifact-dimensions (artifact-id uint))
  (default-to u0 
    (get size-metric 
      (map-get? artifact-registry-vault { artifact-id: artifact-id })
    )
  )
)

;; Validates tag collection structure and content
(define-private (tag-collection-validator (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter single-tag-validator tag-collection)) (len tag-collection))
  )
)

;; String length boundary validation helper
(define-private (text-boundary-check (text-input (string-ascii 64)) (min-bound uint) (max-bound uint))
  (and 
    (>= (len text-input) min-bound)
    (<= (len text-input) max-bound)
  )
)

;; Increments sequence counter and returns previous value
(define-private (sequence-counter-increment)
  (let ((previous-count (var-get artifact-sequence-total)))
    (var-set artifact-sequence-total (+ previous-count u1))
    (ok previous-count)
  )
)

;; Individual tag format validation
(define-private (single-tag-validator (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; =========================================
;; Public Interface Functions
;; =========================================

;; Creates new artifact entry in registry system
(define-public (create-artifact-entry (title (string-ascii 64)) (size-metric uint) (description (string-ascii 128)) (tag-collection (list 10 (string-ascii 32))))
  (let
    (
      (next-artifact-sequence (+ (var-get artifact-sequence-total) u1))
    )
    ;; Parameter validation sequence
    (asserts! (and (> (len title) u0) (< (len title) u65)) ERR-NAME-VALIDATION-FAILURE)
    (asserts! (and (> size-metric u0) (< size-metric u1000000000)) ERR-DIMENSION-VALIDATION-FAILED)
    (asserts! (and (> (len description) u0) (< (len description) u129)) ERR-NAME-VALIDATION-FAILURE)
    (asserts! (tag-collection-validator tag-collection) ERR-NAME-VALIDATION-FAILURE)

    ;; Insert new artifact into registry vault
    (map-insert artifact-registry-vault
      { artifact-id: next-artifact-sequence }
      {
        title: title,
        creator: tx-sender,
        size-metric: size-metric,
        creation-block: block-height,
        description: description,
        tag-collection: tag-collection
      }
    )

    ;; Establish creator access permissions
    (map-insert access-control-matrix
      { artifact-id: next-artifact-sequence, accessor: tx-sender }
      { access-granted: true }
    )

    ;; Update global sequence counter
    (var-set artifact-sequence-total next-artifact-sequence)
    (ok next-artifact-sequence)
  )
)

;; Fetches artifact description metadata
(define-public (fetch-artifact-description (artifact-id uint))
  (let
    (
      (artifact-record (unwrap! (map-get? artifact-registry-vault { artifact-id: artifact-id }) ERR-ARTIFACT-NOT-FOUND))
    )
    (ok (get description artifact-record))
  )
)

;; Validates accessor permissions for artifact
(define-public (validate-access-permissions (artifact-id uint) (accessor principal))
  (let
    (
      (permission-record (map-get? access-control-matrix { artifact-id: artifact-id, accessor: accessor }))
    )
    (ok (is-some permission-record))
  )
)

;; Calculates tag collection length for artifact
(define-public (calculate-tag-count (artifact-id uint))
  (let
    (
      (artifact-record (unwrap! (map-get? artifact-registry-vault { artifact-id: artifact-id }) ERR-ARTIFACT-NOT-FOUND))
    )
    (ok (len (get tag-collection artifact-record)))
  )
)

;; Validates title format compliance
(define-public (validate-title-format (title (string-ascii 64)))
  (ok (and (> (len title) u0) (<= (len title) u64)))
)

;; Transfers artifact ownership to new creator
(define-public (transfer-artifact-ownership (artifact-id uint) (new-creator principal))
  (let
    (
      (artifact-record (unwrap! (map-get? artifact-registry-vault { artifact-id: artifact-id }) ERR-ARTIFACT-NOT-FOUND))
    )
    (asserts! (artifact-exists-check artifact-id) ERR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator artifact-record) tx-sender) ERR-UNAUTHORIZED-ACCESS-ATTEMPT)

    ;; Execute ownership transfer operation
    (map-set artifact-registry-vault
      { artifact-id: artifact-id }
      (merge artifact-record { creator: new-creator })
    )
    (ok true)
  )
)

;; Updates comprehensive artifact metadata
(define-public (update-artifact-metadata (artifact-id uint) (new-title (string-ascii 64)) (new-size-metric uint) (new-description (string-ascii 128)) (new-tag-collection (list 10 (string-ascii 32))))
  (let
    (
      (artifact-record (unwrap! (map-get? artifact-registry-vault { artifact-id: artifact-id }) ERR-ARTIFACT-NOT-FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (artifact-exists-check artifact-id) ERR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator artifact-record) tx-sender) ERR-UNAUTHORIZED-ACCESS-ATTEMPT)
    (asserts! (and (> (len new-title) u0) (< (len new-title) u65)) ERR-NAME-VALIDATION-FAILURE)
    (asserts! (and (> new-size-metric u0) (< new-size-metric u1000000000)) ERR-DIMENSION-VALIDATION-FAILED)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERR-NAME-VALIDATION-FAILURE)
    (asserts! (tag-collection-validator new-tag-collection) ERR-NAME-VALIDATION-FAILURE)

    ;; Execute metadata update operation
    (map-set artifact-registry-vault
      { artifact-id: artifact-id }
      (merge artifact-record { 
        title: new-title, 
        size-metric: new-size-metric, 
        description: new-description, 
        tag-collection: new-tag-collection 
      })
    )
    (ok true)
  )
)

;; Permanently removes artifact from registry
(define-public (remove-artifact-permanently (artifact-id uint))
  (let
    (
      (artifact-record (unwrap! (map-get? artifact-registry-vault { artifact-id: artifact-id }) ERR-ARTIFACT-NOT-FOUND))
    )
    (asserts! (artifact-exists-check artifact-id) ERR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator artifact-record) tx-sender) ERR-UNAUTHORIZED-ACCESS-ATTEMPT)

    ;; Execute permanent artifact removal
    (map-delete artifact-registry-vault { artifact-id: artifact-id })
    (ok true)
  )
)

