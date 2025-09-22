;; spectral-chronicle-hub control framework

;; Protocol Response Codes for System State Management
(define-constant VAULT_GUARDIAN_DENIED (err u305))        ;; Guardian access restriction encountered
(define-constant VAULT_ENTRY_MISSING (err u301))          ;; Requested entry not found in vault
(define-constant VAULT_ENTRY_DUPLICATE (err u302))        ;; Entry identifier already exists
(define-constant VAULT_LABEL_CORRUPT (err u307))          ;; Label format validation failed
(define-constant VAULT_PARAMETER_VIOLATION (err u303))    ;; Input parameter constraint violated
(define-constant VAULT_ACCESS_FORBIDDEN (err u308))       ;; Insufficient access privileges
(define-constant VAULT_VALUE_INVALID (err u304))          ;; Numerical value outside valid range
(define-constant VAULT_OWNER_MISMATCH (err u306))         ;; Ownership verification failed
(define-constant VAULT_AUTHORITY_NEEDED (err u300))       ;; Administrative authority required

;; Primary System Administrator Declaration
(define-constant quantum-guardian tx-sender)

;; Entry Generation Sequence Controller
(define-data-var ledger-sequence uint u0)

;; Access Permission Mapping Structure
(define-map permission-matrix
  { entry-id: uint, accessor-principal: principal }
  { access-granted: bool }
)

;; Primary Data Vault Repository
(define-map vault-repository
  { entry-id: uint }
  {
    primary-identifier: (string-ascii 64),
    owner-principal: principal,
    data-volume: uint,
    creation-timestamp: uint,
    metadata-description: (string-ascii 128),
    category-labels: (list 10 (string-ascii 32))
  }
)

;; Internal Validation and Utility Functions

;; Verify entry existence within vault repository
(define-private (entry-exists-check (entry-id uint))
  (is-some (map-get? vault-repository { entry-id: entry-id }))
)

;; Validate owner identity against stored records
(define-private (owner-validation-check (entry-id uint) (candidate-owner principal))
  (match (map-get? vault-repository { entry-id: entry-id })
    entry-record (is-eq (get owner-principal entry-record) candidate-owner)
    false
  )
)

;; Retrieve data volume from specified entry
(define-private (get-entry-volume (entry-id uint))
  (default-to u0
    (get data-volume
      (map-get? vault-repository { entry-id: entry-id })
    )
  )
)

;; Individual label structure validation
(define-private (single-label-check (label-item (string-ascii 32)))
  (and 
    (> (len label-item) u0)
    (< (len label-item) u33)
  )
)

;; Complete label collection validation
(define-private (label-collection-check (label-list (list 10 (string-ascii 32))))
  (and
    (> (len label-list) u0)
    (<= (len label-list) u10)
    (is-eq (len (filter single-label-check label-list)) (len label-list))
  )
)

;; Public Interface Functions

;; Access Control Management Functions

;; Authorize new accessor for specific entry
(define-public (authorize-entry-access (entry-id uint) (new-accessor principal))
  (let
    (
      (entry-record (unwrap! (map-get? vault-repository { entry-id: entry-id }) VAULT_ENTRY_MISSING))
    )
    (asserts! (entry-exists-check entry-id) VAULT_ENTRY_MISSING)
    (asserts! (is-eq (get owner-principal entry-record) tx-sender) VAULT_GUARDIAN_DENIED)
    (ok true)
  )
)

;; Remove access privileges from specified accessor
(define-public (revoke-entry-access (entry-id uint) (target-accessor principal))
  (let
    (
      (entry-record (unwrap! (map-get? vault-repository { entry-id: entry-id }) VAULT_ENTRY_MISSING))
    )
    (asserts! (entry-exists-check entry-id) VAULT_ENTRY_MISSING)
    (asserts! (is-eq (get owner-principal entry-record) tx-sender) VAULT_GUARDIAN_DENIED)
    (asserts! (not (is-eq target-accessor (get owner-principal entry-record))) VAULT_ACCESS_FORBIDDEN)

    (map-set permission-matrix
      { entry-id: entry-id, accessor-principal: target-accessor }
      { access-granted: false }
    )
    (ok true)
  )
)

;; Core Data Management Functions

;; Store new entry in quantum vault repository
(define-public (store-vault-entry 
  (primary-identifier (string-ascii 64))
  (data-volume uint)
  (metadata-description (string-ascii 128))
  (category-labels (list 10 (string-ascii 32)))
)
  (let
    (
      (entry-id (+ (var-get ledger-sequence) u1))
    )
    (asserts! (> (len primary-identifier) u0) VAULT_PARAMETER_VIOLATION)
    (asserts! (< (len primary-identifier) u65) VAULT_PARAMETER_VIOLATION)
    (asserts! (> data-volume u0) VAULT_VALUE_INVALID)
    (asserts! (< data-volume u1000000000) VAULT_VALUE_INVALID)
    (asserts! (> (len metadata-description) u0) VAULT_PARAMETER_VIOLATION)
    (asserts! (< (len metadata-description) u129) VAULT_PARAMETER_VIOLATION)
    (asserts! (label-collection-check category-labels) VAULT_LABEL_CORRUPT)

    (map-insert vault-repository
      { entry-id: entry-id }
      {
        primary-identifier: primary-identifier,
        owner-principal: tx-sender,
        data-volume: data-volume,
        creation-timestamp: block-height,
        metadata-description: metadata-description,
        category-labels: category-labels
      }
    )

    (map-insert permission-matrix
      { entry-id: entry-id, accessor-principal: tx-sender }
      { access-granted: true }
    )

    (var-set ledger-sequence entry-id)
    (ok entry-id)
  )
)

;; Update existing entry parameters
(define-public (update-vault-entry 
  (entry-id uint)
  (updated-identifier (string-ascii 64))
  (updated-volume uint)
  (updated-description (string-ascii 128))
  (updated-labels (list 10 (string-ascii 32)))
)
  (let
    (
      (entry-record (unwrap! (map-get? vault-repository { entry-id: entry-id }) VAULT_ENTRY_MISSING))
    )
    (asserts! (entry-exists-check entry-id) VAULT_ENTRY_MISSING)
    (asserts! (is-eq (get owner-principal entry-record) tx-sender) VAULT_GUARDIAN_DENIED)
    (asserts! (> (len updated-identifier) u0) VAULT_PARAMETER_VIOLATION)
    (asserts! (< (len updated-identifier) u65) VAULT_PARAMETER_VIOLATION)
    (asserts! (> updated-volume u0) VAULT_VALUE_INVALID)
    (asserts! (< updated-volume u1000000000) VAULT_VALUE_INVALID)
    (asserts! (> (len updated-description) u0) VAULT_PARAMETER_VIOLATION)
    (asserts! (< (len updated-description) u129) VAULT_PARAMETER_VIOLATION)
    (asserts! (label-collection-check updated-labels) VAULT_LABEL_CORRUPT)

    (map-set vault-repository
      { entry-id: entry-id }
      (merge entry-record { 
        primary-identifier: updated-identifier, 
        data-volume: updated-volume, 
        metadata-description: updated-description, 
        category-labels: updated-labels 
      })
    )
    (ok true)
  )
)

;; Transfer entry ownership to new principal
(define-public (transfer-entry-ownership (entry-id uint) (new-owner principal))
  (let
    (
      (entry-record (unwrap! (map-get? vault-repository { entry-id: entry-id }) VAULT_ENTRY_MISSING))
    )
    (asserts! (entry-exists-check entry-id) VAULT_ENTRY_MISSING)
    (asserts! (is-eq (get owner-principal entry-record) tx-sender) VAULT_GUARDIAN_DENIED)

    (map-set vault-repository
      { entry-id: entry-id }
      (merge entry-record { owner-principal: new-owner })
    )
    (ok true)
  )
)

;; Data Retrieval and Query Functions

;; Retrieve entry category labels
(define-public (get-entry-categories (entry-id uint))
  (let
    (
      (entry-record (unwrap! (map-get? vault-repository { entry-id: entry-id }) VAULT_ENTRY_MISSING))
    )
    (ok (get category-labels entry-record))
  )
)

;; Retrieve entry owner information
(define-public (get-entry-owner (entry-id uint))
  (let
    (
      (entry-record (unwrap! (map-get? vault-repository { entry-id: entry-id }) VAULT_ENTRY_MISSING))
    )
    (ok (get owner-principal entry-record))
  )
)

;; Retrieve entry creation timestamp
(define-public (get-entry-timestamp (entry-id uint))
  (let
    (
      (entry-record (unwrap! (map-get? vault-repository { entry-id: entry-id }) VAULT_ENTRY_MISSING))
    )
    (ok (get creation-timestamp entry-record))
  )
)

;; Get total number of stored entries
(define-public (get-total-entries)
  (ok (var-get ledger-sequence))
)

;; Retrieve entry data volume
(define-public (get-entry-data-volume (entry-id uint))
  (let
    (
      (entry-record (unwrap! (map-get? vault-repository { entry-id: entry-id }) VAULT_ENTRY_MISSING))
    )
    (ok (get data-volume entry-record))
  )
)

;; Retrieve entry metadata description
(define-public (get-entry-metadata (entry-id uint))
  (let
    (
      (entry-record (unwrap! (map-get? vault-repository { entry-id: entry-id }) VAULT_ENTRY_MISSING))
    )
    (ok (get metadata-description entry-record))
  )
)

;; Verify accessor permissions for entry
(define-public (verify-access-permission (entry-id uint) (accessor-principal principal))
  (let
    (
      (permission-record (unwrap! (map-get? permission-matrix { entry-id: entry-id, accessor-principal: accessor-principal }) VAULT_ACCESS_FORBIDDEN))
    )
    (ok (get access-granted permission-record))
  )
)

