;; RunicVault Data Orchestrator
;; -----------------------------
;; PROTOCOL ERROR DEFINITIONS
;; -----------------------------
(define-constant ERR-ARTIFACT-NOT-FOUND (err u401))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u402)) 
(define-constant ERR-DUPLICATE-REGISTRATION (err u403))
(define-constant ERR-INVALID-IDENTIFIER-FORMAT (err u404))
(define-constant ERR-DIMENSIONAL-VALUE-OVERFLOW (err u405))
(define-constant ERR-ACCESS-LEVEL-INSUFFICIENT (err u406))
(define-constant ERR-TARGET-PRINCIPAL-INVALID (err u407))
(define-constant ERR-VIEWING-RIGHTS-DENIED (err u408))

;; Protocol administrator principal identifier
(define-constant PROTOCOL-MASTER tx-sender)

;; -----------------------------
;; STATE MANAGEMENT VARIABLES
;; -----------------------------
;; Global counter tracking total registered artifacts
(define-data-var total-registered-artifacts uint u0)

;; Primary storage mapping for artifact records
(define-map quantum-artifact-vault
  { artifact-uuid: uint }
  {
    identifier-label: (string-ascii 64),
    creator-principal: principal,
    dimensional-value: uint,
    genesis-block: uint,
    metadata-description: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control mapping for artifact viewing permissions
(define-map vault-access-matrix
  { artifact-uuid: uint, accessor-principal: principal }
  { view-authorized: bool }
)

;; -----------------------------
;; INTERNAL VALIDATION FUNCTIONS  
;; -----------------------------
;; Confirms artifact existence within the vault
(define-private (artifact-registered? (uuid uint))
  (is-some (map-get? quantum-artifact-vault { artifact-uuid: uuid }))
)

;; Validates creator ownership of specific artifact
(define-private (validate-creator-rights? (uuid uint) (creator-address principal))
  (match (map-get? quantum-artifact-vault { artifact-uuid: uuid })
    artifact-data (is-eq (get creator-principal artifact-data) creator-address)
    false
  )
)

;; Extracts dimensional measurement from artifact record
(define-private (extract-dimensional-data (uuid uint))
  (default-to u0 
    (get dimensional-value 
      (map-get? quantum-artifact-vault { artifact-uuid: uuid })
    )
  )
)

;; Validates individual classification tag format compliance
(define-private (classification-tag-valid? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Performs comprehensive validation on classification tag collection
(define-private (validate-classification-array? (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter classification-tag-valid? tag-collection)) (len tag-collection))
  )
)

;; String length boundary validation utility
(define-private (check-string-boundaries (text-value (string-ascii 64)) (min-boundary uint) (max-boundary uint))
  (and 
    (>= (len text-value) min-boundary)
    (<= (len text-value) max-boundary)
  )
)

;; Atomic counter increment operation with return value
(define-private (advance-artifact-counter)
  (let ((current-count (var-get total-registered-artifacts)))
    (var-set total-registered-artifacts (+ current-count u1))
    (ok current-count)
  )
)

;; -----------------------------
;; PUBLIC PROTOCOL INTERFACE
;; -----------------------------
;; Primary artifact registration function with comprehensive validation
(define-public (vault-register-artifact (label (string-ascii 64)) (dimension uint) (description (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-artifact-uuid (+ (var-get total-registered-artifacts) u1))
    )
    ;; Multi-stage input validation protocol
    (asserts! (and (> (len label) u0) (< (len label) u65)) ERR-INVALID-IDENTIFIER-FORMAT)
    (asserts! (and (> dimension u0) (< dimension u1000000000)) ERR-DIMENSIONAL-VALUE-OVERFLOW)
    (asserts! (and (> (len description) u0) (< (len description) u129)) ERR-INVALID-IDENTIFIER-FORMAT)
    (asserts! (validate-classification-array? tags) ERR-INVALID-IDENTIFIER-FORMAT)

    ;; Persist new artifact record to quantum vault
    (map-insert quantum-artifact-vault
      { artifact-uuid: next-artifact-uuid }
      {
        identifier-label: label,
        creator-principal: tx-sender,
        dimensional-value: dimension,
        genesis-block: block-height,
        metadata-description: description,
        classification-tags: tags
      }
    )

    ;; Initialize access permissions for creator
    (map-insert vault-access-matrix
      { artifact-uuid: next-artifact-uuid, accessor-principal: tx-sender }
      { view-authorized: true }
    )

    ;; Update global artifact counter
    (var-set total-registered-artifacts next-artifact-uuid)
    (ok next-artifact-uuid)
  )
)

;; Metadata retrieval function for registered artifacts
(define-public (retrieve-artifact-metadata (uuid uint))
  (let
    (
      (artifact-record (unwrap! (map-get? quantum-artifact-vault { artifact-uuid: uuid }) ERR-ARTIFACT-NOT-FOUND))
    )
    (ok (get metadata-description artifact-record))
  )
)

;; Access permission verification for artifact viewing
(define-public (check-vault-access (uuid uint) (accessor principal))
  (let
    (
      (access-record (map-get? vault-access-matrix { artifact-uuid: uuid, accessor-principal: accessor }))
    )
    (ok (is-some access-record))
  )
)

;; Classification tag enumeration for specific artifact
(define-public (enumerate-artifact-tags (uuid uint))
  (let
    (
      (artifact-record (unwrap! (map-get? quantum-artifact-vault { artifact-uuid: uuid }) ERR-ARTIFACT-NOT-FOUND))
    )
    (ok (len (get classification-tags artifact-record)))
  )
)

;; Identifier format validation utility function
(define-public (verify-label-compliance (label (string-ascii 64)))
  (ok (and (> (len label) u0) (<= (len label) u64)))
)

;; Ownership transfer protocol for registered artifacts
(define-public (execute-ownership-transfer (uuid uint) (new-creator principal))
  (let
    (
      (current-artifact (unwrap! (map-get? quantum-artifact-vault { artifact-uuid: uuid }) ERR-ARTIFACT-NOT-FOUND))
    )
    (asserts! (artifact-registered? uuid) ERR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator-principal current-artifact) tx-sender) ERR-ACCESS-LEVEL-INSUFFICIENT)

    ;; Execute ownership transfer by updating creator principal
    (map-set quantum-artifact-vault
      { artifact-uuid: uuid }
      (merge current-artifact { creator-principal: new-creator })
    )
    (ok true)
  )
)

;; Comprehensive artifact metadata modification function
(define-public (update-artifact-registry (uuid uint) (updated-label (string-ascii 64)) (updated-dimension uint) (updated-description (string-ascii 128)) (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (existing-artifact (unwrap! (map-get? quantum-artifact-vault { artifact-uuid: uuid }) ERR-ARTIFACT-NOT-FOUND))
    )
    ;; Comprehensive validation sequence for all parameters
    (asserts! (artifact-registered? uuid) ERR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator-principal existing-artifact) tx-sender) ERR-ACCESS-LEVEL-INSUFFICIENT)
    (asserts! (and (> (len updated-label) u0) (< (len updated-label) u65)) ERR-INVALID-IDENTIFIER-FORMAT)
    (asserts! (and (> updated-dimension u0) (< updated-dimension u1000000000)) ERR-DIMENSIONAL-VALUE-OVERFLOW)
    (asserts! (and (> (len updated-description) u0) (< (len updated-description) u129)) ERR-INVALID-IDENTIFIER-FORMAT)
    (asserts! (validate-classification-array? updated-tags) ERR-INVALID-IDENTIFIER-FORMAT)

    ;; Apply comprehensive metadata updates to artifact record
    (map-set quantum-artifact-vault
      { artifact-uuid: uuid }
      (merge existing-artifact { 
        identifier-label: updated-label, 
        dimensional-value: updated-dimension, 
        metadata-description: updated-description, 
        classification-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Permanent artifact removal from quantum vault protocol
(define-public (purge-vault-artifact (uuid uint))
  (let
    (
      (target-artifact (unwrap! (map-get? quantum-artifact-vault { artifact-uuid: uuid }) ERR-ARTIFACT-NOT-FOUND))
    )
    (asserts! (artifact-registered? uuid) ERR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator-principal target-artifact) tx-sender) ERR-ACCESS-LEVEL-INSUFFICIENT)

    ;; Execute permanent artifact removal from vault
    (map-delete quantum-artifact-vault { artifact-uuid: uuid })
    (ok true)
  )
)

;; Protocol statistics and vault status query functions
(define-public (get-vault-statistics)
  (ok (var-get total-registered-artifacts))
)

;; Dimensional value extraction for analysis
(define-public (get-artifact-dimension (uuid uint))
  (let
    (
      (artifact-data (unwrap! (map-get? quantum-artifact-vault { artifact-uuid: uuid }) ERR-ARTIFACT-NOT-FOUND))
    )
    (ok (get dimensional-value artifact-data))
  )
)

