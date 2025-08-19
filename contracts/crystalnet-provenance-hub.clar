;; CrystalNet Provenance Hub - Network-based provenance tracking

;; =========================================================
;; CORE CONSTANTS: System Operation Error Codes
;; =========================================================

(define-constant err-unauthorized-operation (err u300))
(define-constant err-missing-resource-identifier (err u301))
(define-constant err-resource-already-exists (err u302))
(define-constant err-malformed-resource-label (err u303))
(define-constant err-invalid-size-parameter (err u304))
(define-constant err-verification-failed (err u305))
(define-constant err-operation-not-permitted (err u306))
(define-constant err-permission-denied (err u307))
(define-constant err-category-validation-error (err u308))

;; =========================================================
;; CONFIGURATION SECTION: Primary System Variables
;; =========================================================

;; Master guardian with supreme access rights
(define-constant system-administrator tx-sender)

;; Global counter for tracking total registered items
(define-data-var global-item-counter uint u0)

;; =========================================================
;; DATA STORAGE FRAMEWORK: Core Information Maps
;; =========================================================

;; Primary storage for protected assets and their metadata
(define-map protected-asset-vault
  { resource-identifier: uint }
  {
    display-name: (string-ascii 64),
    controlling-entity: principal,
    dimensional-measurement: uint,
    creation-timestamp: uint,
    detailed-summary: (string-ascii 128),
    category-tags: (list 10 (string-ascii 32))
  }
)

;; Registry of authorized verification specialists
(define-map specialist-registry
  { specialist-account: principal }
  { operational-status: bool }
)

;; Comprehensive log of all verification activities
(define-map verification-history
  { resource-identifier: uint }
  {
    authenticity-confirmed: bool,
    verifying-specialist: principal,
    verification-block-height: uint,
    specialist-observations: (string-ascii 256)
  }
)

;; Access control matrix for resource viewing privileges
(define-map access-control-matrix
  { resource-identifier: uint, authorized-viewer: principal }
  { access-privilege: bool }
)

;; =========================================================
;; VALIDATION HELPER FUNCTIONS: Input Processing
;; =========================================================

;; Verify resource existence within the protection vault
(define-private (resource-registered? (resource-id uint))
  (is-some (map-get? protected-asset-vault { resource-identifier: resource-id }))
)

;; Extract dimensional measurement from stored resource data
(define-private (extract-resource-dimensions (resource-id uint))
  (default-to u0
    (get dimensional-measurement
      (map-get? protected-asset-vault { resource-identifier: resource-id })
    )
  )
)

;; Confirm ownership rights for specified resource
(define-private (validate-ownership-rights (resource-id uint) (claiming-entity principal))
  (match (map-get? protected-asset-vault { resource-identifier: resource-id })
    resource-record (is-eq (get controlling-entity resource-record) claiming-entity)
    false
  )
)

;; Ensure category tag meets system requirements
(define-private (category-tag-valid? (tag-value (string-ascii 32)))
  (and
    (> (len tag-value) u0)
    (< (len tag-value) u33)
  )
)

;; Validate entire collection of category tags
(define-private (validate-tag-collection (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter category-tag-valid? tag-list)) (len tag-list))
  )
)

;; =========================================================
;; ACCESS PRIVILEGE MANAGEMENT: Permission Controllers
;; =========================================================

;; Remove viewing privileges for specified account
(define-public (withdraw-viewing-access (resource-id uint) (target-viewer principal))
  (let
    (
      (resource-record (unwrap! (map-get? protected-asset-vault { resource-identifier: resource-id }) err-missing-resource-identifier))
    )
    ;; Validate resource existence and ownership authority
    (asserts! (resource-registered? resource-id) err-missing-resource-identifier)
    (asserts! (is-eq (get controlling-entity resource-record) tx-sender) err-operation-not-permitted)
    (asserts! (not (is-eq target-viewer tx-sender)) err-malformed-resource-label)

    ;; Execute access privilege removal
    (map-delete access-control-matrix { resource-identifier: resource-id, authorized-viewer: target-viewer })

    (ok true)
  )
)

;; Secure access point for authorized resource viewing
(define-public (access-protected-resource (resource-id uint))
  (let
    (
      (resource-record (unwrap! (map-get? protected-asset-vault { resource-identifier: resource-id }) err-missing-resource-identifier))
      (access-permission (map-get? access-control-matrix { resource-identifier: resource-id, authorized-viewer: tx-sender }))
    )
    ;; Verify resource existence in vault
    (asserts! (resource-registered? resource-id) err-missing-resource-identifier)

    ;; Comprehensive access validation check
    (asserts! (or 
                (is-eq (get controlling-entity resource-record) tx-sender)
                (is-some access-permission)
                (and (is-some access-permission) (get access-privilege (unwrap! access-permission err-permission-denied)))
              ) 
              err-permission-denied)

    ;; Provide authorized resource data
    (ok resource-record)
  )
)

;; =========================================================
;; ASSET LIFECYCLE MANAGEMENT: Creation and Modification
;; =========================================================

;; Initialize new protected asset with comprehensive metadata
(define-public (initialize-protected-asset 
                (asset-label (string-ascii 64)) 
                (dimensional-size uint) 
                (comprehensive-description (string-ascii 128)) 
                (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-resource-id (+ (var-get global-item-counter) u1))
    )
    ;; Comprehensive input validation sequence
    (asserts! (> (len asset-label) u0) err-malformed-resource-label)
    (asserts! (< (len asset-label) u65) err-malformed-resource-label)
    (asserts! (> dimensional-size u0) err-invalid-size-parameter)
    (asserts! (< dimensional-size u1000000000) err-invalid-size-parameter)
    (asserts! (> (len comprehensive-description) u0) err-malformed-resource-label)
    (asserts! (< (len comprehensive-description) u129) err-malformed-resource-label)
    (asserts! (validate-tag-collection classification-tags) err-category-validation-error)

    ;; Establish new asset record in protection vault
    (map-insert protected-asset-vault
      { resource-identifier: next-resource-id }
      {
        display-name: asset-label,
        controlling-entity: tx-sender,
        dimensional-measurement: dimensional-size,
        creation-timestamp: block-height,
        detailed-summary: comprehensive-description,
        category-tags: classification-tags
      }
    )

    ;; Establish default access privileges for asset owner
    (map-insert access-control-matrix
      { resource-identifier: next-resource-id, authorized-viewer: tx-sender }
      { access-privilege: true }
    )

    ;; Update global tracking counter
    (var-set global-item-counter next-resource-id)

    ;; Return newly assigned resource identifier
    (ok next-resource-id)
  )
)

;; Comprehensive asset metadata modification system
(define-public (modify-asset-metadata 
                (resource-id uint) 
                (updated-label (string-ascii 64)) 
                (updated-dimensions uint) 
                (updated-description (string-ascii 128)) 
                (updated-classifications (list 10 (string-ascii 32))))
  (let
    (
      (current-record (unwrap! (map-get? protected-asset-vault { resource-identifier: resource-id }) err-missing-resource-identifier))
    )
    ;; Verify asset existence and ownership permissions
    (asserts! (resource-registered? resource-id) err-missing-resource-identifier)
    (asserts! (is-eq (get controlling-entity current-record) tx-sender) err-operation-not-permitted)

    ;; Complete validation of updated parameters
    (asserts! (> (len updated-label) u0) err-malformed-resource-label)
    (asserts! (< (len updated-label) u65) err-malformed-resource-label)
    (asserts! (> updated-dimensions u0) err-invalid-size-parameter)
    (asserts! (< updated-dimensions u1000000000) err-invalid-size-parameter)
    (asserts! (> (len updated-description) u0) err-malformed-resource-label)
    (asserts! (< (len updated-description) u129) err-malformed-resource-label)
    (asserts! (validate-tag-collection updated-classifications) err-category-validation-error)

    ;; Apply comprehensive metadata updates
    (map-set protected-asset-vault
      { resource-identifier: resource-id }
      (merge current-record { 
        display-name: updated-label, 
        dimensional-measurement: updated-dimensions, 
        detailed-summary: updated-description, 
        category-tags: updated-classifications 
      })
    )

    (ok true)
  )
)

;; =========================================================
;; OWNERSHIP TRANSFER SYSTEM: Asset Control Management
;; =========================================================

;; Execute secure ownership transfer to designated recipient
(define-public (execute-ownership-transfer (resource-id uint) (designated-recipient principal))
  (let
    (
      (current-record (unwrap! (map-get? protected-asset-vault { resource-identifier: resource-id }) err-missing-resource-identifier))
    )
    ;; Validate resource existence and current ownership
    (asserts! (resource-registered? resource-id) err-missing-resource-identifier)
    (asserts! (is-eq (get controlling-entity current-record) tx-sender) err-operation-not-permitted)

    ;; Execute ownership transfer operation
    (map-set protected-asset-vault
      { resource-identifier: resource-id }
      (merge current-record { controlling-entity: designated-recipient })
    )

    (ok true)
  )
)

;; Permanent asset removal from protection system
(define-public (remove-protected-asset (resource-id uint))
  (let
    (
      (current-record (unwrap! (map-get? protected-asset-vault { resource-identifier: resource-id }) err-missing-resource-identifier))
    )
    ;; Verify asset existence and removal authority
    (asserts! (resource-registered? resource-id) err-missing-resource-identifier)
    (asserts! (is-eq (get controlling-entity current-record) tx-sender) err-operation-not-permitted)

    ;; Execute permanent asset removal
    (map-delete protected-asset-vault { resource-identifier: resource-id })

    (ok true)
  )
)

;; =========================================================
;; SPECIALIST VERIFICATION SYSTEM: Authentication Protocol
;; =========================================================

;; Professional verification service with detailed documentation
(define-public (conduct-professional-verification (resource-id uint) (detailed-analysis (string-ascii 256)))
  (let
    (
      (target-record (unwrap! (map-get? protected-asset-vault { resource-identifier: resource-id }) err-missing-resource-identifier))
      (specialist-credentials (unwrap! (map-get? specialist-registry { specialist-account: tx-sender }) err-operation-not-permitted))
    )
    ;; Validate target asset existence
    (asserts! (resource-registered? resource-id) err-missing-resource-identifier)

    ;; Verify specialist authorization credentials
    (asserts! (get operational-status specialist-credentials) err-operation-not-permitted)

    (ok true)
  )
)

