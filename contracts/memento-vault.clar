;; memento-system
;; -----------------------------
;; Protocol Constants
;; -----------------------------
(define-constant VAULT-OVERSEER tx-sender)

;; System Response Codes
(define-constant ERR-ASSET-NOT-FOUND (err u301))
(define-constant ERR-DUPLICATE-ASSET-ID (err u302))
(define-constant ERR-OVERSEER-ONLY (err u307))
(define-constant ERR-INSUFFICIENT-PRIVILEGES (err u308))
(define-constant ERR-LABEL-VALIDATION-FAILED (err u303))
(define-constant ERR-SIZE-PARAMETERS-INVALID (err u304))
(define-constant ERR-CREDENTIAL-VERIFICATION-FAILED (err u305))
(define-constant ERR-TARGET-PRINCIPAL-INVALID (err u306))

;; -----------------------------
;; Storage Architecture
;; -----------------------------
(define-data-var total-asset-registry uint u0)

;; Core asset repository mapping
(define-map vault-asset-database
  { asset-id: uint }
  {
    asset-label: (string-ascii 64),
    current-custodian: principal,
    size-specification: uint,
    genesis-block: uint,
    detailed-description: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control matrix
(define-map authorization-matrix
  { asset-id: uint, authorized-entity: principal }
  { has-access: bool }
)

;; -----------------------------
;; Internal Validation Helpers
;; -----------------------------
;; Asset existence verification utility
(define-private (asset-registry-contains? (asset-id uint))
  (is-some (map-get? vault-asset-database { asset-id: asset-id }))
)

;; Custodianship verification mechanism
(define-private (confirm-custodian-identity? (asset-id uint) (candidate-principal principal))
  (match (map-get? vault-asset-database { asset-id: asset-id })
    asset-record (is-eq (get current-custodian asset-record) candidate-principal)
    false
  )
)

;; Registry counter increment handler
(define-private (increment-asset-counter)
  (let ((current-count (var-get total-asset-registry)))
    (var-set total-asset-registry (+ current-count u1))
    (ok current-count)
  )
)

;; Classification validation processor
(define-private (validate-classification-set? (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter verify-tag-structure? tag-collection)) (len tag-collection))
  )
)

;; Individual tag structure validator
(define-private (verify-tag-structure? (single-tag (string-ascii 32)))
  (and 
    (> (len single-tag) u0)
    (< (len single-tag) u33)
  )
)

;; Dimensional parameter extractor
(define-private (fetch-asset-dimensions (asset-id uint))
  (default-to u0 
    (get size-specification 
      (map-get? vault-asset-database { asset-id: asset-id })
    )
  )
)

;; String length constraint validator
(define-private (check-string-constraints (input-string (string-ascii 64)) (min-chars uint) (max-chars uint))
  (and 
    (>= (len input-string) min-chars)
    (<= (len input-string) max-chars)
  )
)

;; -----------------------------
;; Public Protocol Interface
;; -----------------------------
;; Asset registration endpoint
(define-public (register-vault-asset (asset-label (string-ascii 64)) (size-specification uint) (detailed-description (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (generated-asset-id (+ (var-get total-asset-registry) u1))
    )
    ;; Comprehensive input validation
    (asserts! (and (> (len asset-label) u0) (< (len asset-label) u65)) ERR-LABEL-VALIDATION-FAILED)
    (asserts! (and (> size-specification u0) (< size-specification u1000000000)) ERR-SIZE-PARAMETERS-INVALID)
    (asserts! (and (> (len detailed-description) u0) (< (len detailed-description) u129)) ERR-LABEL-VALIDATION-FAILED)
    (asserts! (validate-classification-set? classification-tags) ERR-LABEL-VALIDATION-FAILED)

    ;; Database record insertion
    (map-insert vault-asset-database
      { asset-id: generated-asset-id }
      {
        asset-label: asset-label,
        current-custodian: tx-sender,
        size-specification: size-specification,
        genesis-block: block-height,
        detailed-description: detailed-description,
        classification-tags: classification-tags
      }
    )

    ;; Authorization matrix initialization
    (map-insert authorization-matrix
      { asset-id: generated-asset-id, authorized-entity: tx-sender }
      { has-access: true }
    )

    ;; Counter maintenance
    (var-set total-asset-registry generated-asset-id)
    (ok generated-asset-id)
  )
)

;; Description retrieval service
(define-public (fetch-asset-description (asset-id uint))
  (let
    (
      (asset-record (unwrap! (map-get? vault-asset-database { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (get detailed-description asset-record))
  )
)

;; Authorization status checker
(define-public (check-entity-authorization (asset-id uint) (entity-principal principal))
  (let
    (
      (auth-record (map-get? authorization-matrix { asset-id: asset-id, authorized-entity: entity-principal }))
    )
    (ok (is-some auth-record))
  )
)

;; Classification count calculator
(define-public (calculate-tag-count (asset-id uint))
  (let
    (
      (asset-record (unwrap! (map-get? vault-asset-database { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (len (get classification-tags asset-record)))
  )
)

;; Label format verification service
(define-public (verify-label-formatting (asset-label (string-ascii 64)))
  (ok (and (> (len asset-label) u0) (<= (len asset-label) u64)))
)

;; Custodianship transfer protocol
(define-public (execute-custody-transfer (asset-id uint) (receiving-custodian principal))
  (let
    (
      (current-record (unwrap! (map-get? vault-asset-database { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-registry-contains? asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get current-custodian current-record) tx-sender) ERR-CREDENTIAL-VERIFICATION-FAILED)

    ;; Ownership record modification
    (map-set vault-asset-database
      { asset-id: asset-id }
      (merge current-record { current-custodian: receiving-custodian })
    )
    (ok true)
  )
)

;; Asset specification modification service
(define-public (modify-asset-specifications (asset-id uint) (updated-label (string-ascii 64)) (updated-size uint) (updated-description (string-ascii 128)) (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (existing-record (unwrap! (map-get? vault-asset-database { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (asset-registry-contains? asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get current-custodian existing-record) tx-sender) ERR-CREDENTIAL-VERIFICATION-FAILED)
    (asserts! (and (> (len updated-label) u0) (< (len updated-label) u65)) ERR-LABEL-VALIDATION-FAILED)
    (asserts! (and (> updated-size u0) (< updated-size u1000000000)) ERR-SIZE-PARAMETERS-INVALID)
    (asserts! (and (> (len updated-description) u0) (< (len updated-description) u129)) ERR-LABEL-VALIDATION-FAILED)
    (asserts! (validate-classification-set? updated-tags) ERR-LABEL-VALIDATION-FAILED)

    ;; Record update execution
    (map-set vault-asset-database
      { asset-id: asset-id }
      (merge existing-record { 
        asset-label: updated-label, 
        size-specification: updated-size, 
        detailed-description: updated-description, 
        classification-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Asset deactivation protocol
(define-public (deactivate-vault-asset (asset-id uint))
  (let
    (
      (target-record (unwrap! (map-get? vault-asset-database { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-registry-contains? asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get current-custodian target-record) tx-sender) ERR-CREDENTIAL-VERIFICATION-FAILED)

    ;; Registry removal execution
    (map-delete vault-asset-database { asset-id: asset-id })
    (ok true)
  )
)

