;; consciousness-archive-system
;; hierarchical access control to intellectual resources

;; Error Response Definitions
(define-constant ERR_ACCESS_FORBIDDEN (err u100))
(define-constant ERR_INVALID_DATA_FORMAT (err u101))
(define-constant ERR_TIME_CONSTRAINT_FAILED (err u106))
(define-constant ERR_PERMISSION_LEVEL_UNKNOWN (err u107))
(define-constant ERR_CATEGORY_NAME_INVALID (err u108))
(define-constant PROTOCOL_ADMIN tx-sender)
(define-constant ERR_STORAGE_UNIT_MISSING (err u102))
(define-constant ERR_STORAGE_UNIT_EXISTS (err u103))
(define-constant ERR_METADATA_VALIDATION_FAILED (err u104))
(define-constant ERR_INSUFFICIENT_PRIVILEGES (err u105))

;; Permission Level Constants
(define-constant PERMISSION_VIEW_ONLY "read")
(define-constant PERMISSION_MODIFY_DATA "write")
(define-constant PERMISSION_FULL_CONTROL "admin")

;; Sequential ID tracker for storage units
(define-data-var next-storage-id uint u0)

;; Core storage mapping for knowledge units
(define-map knowledge-storage-units
    { storage-unit-id: uint }
    {
        unit-title: (string-ascii 50),
        unit-owner: principal,
        security-hash: (string-ascii 64),
        description-text: (string-ascii 200),
        creation-block: uint,
        last-update-block: uint,
        category-label: (string-ascii 20),
        metadata-tags: (list 5 (string-ascii 30))
    }
)

;; Access control mapping for collaborative features
(define-map user-access-permissions
    { storage-unit-id: uint, authorized-user: principal }
    {
        access-level: (string-ascii 10),
        granted-at-block: uint,
        expires-at-block: uint,
        can-modify-structure: bool
    }
)

;; Validation helper for title strings
(define-private (is-valid-title (title-input (string-ascii 50)))
    (and
        (> (len title-input) u0)
        (<= (len title-input) u50)
    )
)

;; Security hash validation function
(define-private (is-valid-security-hash (hash-input (string-ascii 64)))
    (and
        (is-eq (len hash-input) u64)
        (> (len hash-input) u0)
    )
)

;; Metadata tag list validation
(define-private (are-valid-metadata-tags (tag-list (list 5 (string-ascii 30))))
    (and
        (>= (len tag-list) u1)
        (<= (len tag-list) u5)
        (is-eq (len (filter is-valid-single-tag tag-list)) (len tag-list))
    )
)

;; Individual metadata tag validation
(define-private (is-valid-single-tag (single-tag (string-ascii 30)))
    (and
        (> (len single-tag) u0)
        (<= (len single-tag) u30)
    )
)

;; Description text validation
(define-private (is-valid-description (desc-input (string-ascii 200)))
    (and
        (>= (len desc-input) u1)
        (<= (len desc-input) u200)
    )
)

;; Category label validation
(define-private (is-valid-category-label (category-input (string-ascii 20)))
    (and
        (>= (len category-input) u1)
        (<= (len category-input) u20)
    )
)

;; Permission level validation
(define-private (is-valid-permission-level (permission-input (string-ascii 10)))
    (or
        (is-eq permission-input PERMISSION_VIEW_ONLY)
        (is-eq permission-input PERMISSION_MODIFY_DATA)
        (is-eq permission-input PERMISSION_FULL_CONTROL)
    )
)

;; Time duration validation within reasonable bounds
(define-private (is-valid-time-duration (duration-blocks uint))
    (and
        (> duration-blocks u0)
        (<= duration-blocks u52560)
    )
)

;; User authorization validation
(define-private (is-valid-target-user (target-user principal))
    (not (is-eq target-user tx-sender))
)

;; Ownership verification helper
(define-private (verify-unit-ownership (unit-id uint) (claimant principal))
    (match (map-get? knowledge-storage-units { storage-unit-id: unit-id })
        storage-record (is-eq (get unit-owner storage-record) claimant)
        false
    )
)

;; Storage unit existence check
(define-private (storage-unit-exists (unit-id uint))
    (is-some (map-get? knowledge-storage-units { storage-unit-id: unit-id }))
)

;; Boolean value validation
(define-private (is-valid-boolean-flag (flag-value bool))
    (or (is-eq flag-value true) (is-eq flag-value false))
)

;; Alternative storage mapping for enhanced query capabilities
(define-map indexed-knowledge-storage
    { storage-unit-id: uint }
    {
        unit-title: (string-ascii 50),
        unit-owner: principal,
        security-hash: (string-ascii 64),
        description-text: (string-ascii 200),
        creation-block: uint,
        last-update-block: uint,
        category-label: (string-ascii 20),
        metadata-tags: (list 5 (string-ascii 30))
    }
)

;; Primary storage unit creation function
(define-public (create-knowledge-storage-unit 
    (unit-title (string-ascii 50))
    (security-hash (string-ascii 64))
    (description-text (string-ascii 200))
    (category-label (string-ascii 20))
    (metadata-tags (list 5 (string-ascii 30)))
)
    (let
        (
            (new-unit-id (+ (var-get next-storage-id) u1))
            (current-block-height block-height)
        )
        ;; Input validation sequence
        (asserts! (is-valid-title unit-title) ERR_INVALID_DATA_FORMAT)
        (asserts! (is-valid-security-hash security-hash) ERR_INVALID_DATA_FORMAT)
        (asserts! (is-valid-description description-text) ERR_METADATA_VALIDATION_FAILED)
        (asserts! (is-valid-category-label category-label) ERR_CATEGORY_NAME_INVALID)
        (asserts! (are-valid-metadata-tags metadata-tags) ERR_METADATA_VALIDATION_FAILED)

        ;; Store new knowledge unit in primary mapping
        (map-set knowledge-storage-units
            { storage-unit-id: new-unit-id }
            {
                unit-title: unit-title,
                unit-owner: tx-sender,
                security-hash: security-hash,
                description-text: description-text,
                creation-block: current-block-height,
                last-update-block: current-block-height,
                category-label: category-label,
                metadata-tags: metadata-tags
            }
        )

        ;; Update global ID counter
        (var-set next-storage-id new-unit-id)
        (ok new-unit-id)
    )
)

;; Enhanced storage unit creation with dual indexing
(define-public (create-indexed-knowledge-unit
    (unit-title (string-ascii 50))
    (security-hash (string-ascii 64))
    (description-text (string-ascii 200))
    (category-label (string-ascii 20))
    (metadata-tags (list 5 (string-ascii 30)))
)
    (let
        (
            (new-unit-id (+ (var-get next-storage-id) u1))
            (current-block-height block-height)
            (unit-creator tx-sender)
        )
        ;; Comprehensive input validation
        (asserts! (is-valid-title unit-title) ERR_INVALID_DATA_FORMAT)
        (asserts! (is-valid-security-hash security-hash) ERR_INVALID_DATA_FORMAT)
        (asserts! (is-valid-description description-text) ERR_METADATA_VALIDATION_FAILED)
        (asserts! (is-valid-category-label category-label) ERR_CATEGORY_NAME_INVALID)
        (asserts! (are-valid-metadata-tags metadata-tags) ERR_METADATA_VALIDATION_FAILED)

        ;; Create entry in indexed storage mapping
        (map-set indexed-knowledge-storage
            { storage-unit-id: new-unit-id }
            {
                unit-title: unit-title,
                unit-owner: unit-creator,
                security-hash: security-hash,
                description-text: description-text,
                creation-block: current-block-height,
                last-update-block: current-block-height,
                category-label: category-label,
                metadata-tags: metadata-tags
            }
        )

        ;; Increment ID counter and return new unit ID
        (var-set next-storage-id new-unit-id)
        (ok new-unit-id)
    )
)

;; Knowledge unit modification function
(define-public (update-knowledge-storage-unit
    (unit-id uint)
    (new-unit-title (string-ascii 50))
    (new-security-hash (string-ascii 64))
    (new-description-text (string-ascii 200))
    (new-metadata-tags (list 5 (string-ascii 30)))
)
    (let
        (
            (existing-record (unwrap! (map-get? knowledge-storage-units { storage-unit-id: unit-id }) ERR_STORAGE_UNIT_MISSING))
        )
        ;; Verify ownership permissions
        (asserts! (verify-unit-ownership unit-id tx-sender) ERR_ACCESS_FORBIDDEN)

        ;; Validate all new data inputs
        (asserts! (is-valid-title new-unit-title) ERR_INVALID_DATA_FORMAT)
        (asserts! (is-valid-security-hash new-security-hash) ERR_INVALID_DATA_FORMAT)
        (asserts! (is-valid-description new-description-text) ERR_METADATA_VALIDATION_FAILED)
        (asserts! (are-valid-metadata-tags new-metadata-tags) ERR_METADATA_VALIDATION_FAILED)

        ;; Update storage unit with new information
        (map-set knowledge-storage-units
            { storage-unit-id: unit-id }
            (merge existing-record {
                unit-title: new-unit-title,
                security-hash: new-security-hash,
                description-text: new-description-text,
                last-update-block: block-height,
                metadata-tags: new-metadata-tags
            })
        )
        (ok true)
    )
)

;; Optimized update function with streamlined validation
(define-public (fast-update-storage-unit
    (unit-id uint)
    (new-unit-title (string-ascii 50))
    (new-security-hash (string-ascii 64))
    (new-description-text (string-ascii 200))
    (new-metadata-tags (list 5 (string-ascii 30)))
)
    (let
        (
            (existing-record (unwrap! (map-get? knowledge-storage-units { storage-unit-id: unit-id }) ERR_STORAGE_UNIT_MISSING))
        )
        ;; Verify ownership permissions
        (asserts! (verify-unit-ownership unit-id tx-sender) ERR_ACCESS_FORBIDDEN)

        ;; Apply updates directly with merged record
        (let
            (
                (updated-record (merge existing-record {
                    unit-title: new-unit-title,
                    security-hash: new-security-hash,
                    description-text: new-description-text,
                    metadata-tags: new-metadata-tags
                }))
            )
            ;; Commit updated record to storage
            (map-set knowledge-storage-units { storage-unit-id: unit-id } updated-record)
            (ok true)
        )
    )
)

;; Secure update with enhanced validation and timestamp tracking
(define-public (secure-update-storage-unit
    (unit-id uint)
    (new-unit-title (string-ascii 50))
    (new-security-hash (string-ascii 64))
    (new-description-text (string-ascii 200))
    (new-metadata-tags (list 5 (string-ascii 30)))
)
    (let
        (
            (existing-record (unwrap! (map-get? knowledge-storage-units { storage-unit-id: unit-id }) ERR_STORAGE_UNIT_MISSING))
            (record-owner (get unit-owner existing-record))
        )
        ;; Multi-layer ownership verification
        (asserts! (is-eq record-owner tx-sender) ERR_ACCESS_FORBIDDEN)
        (asserts! (verify-unit-ownership unit-id tx-sender) ERR_ACCESS_FORBIDDEN)

        ;; Complete input validation suite
        (asserts! (is-valid-title new-unit-title) ERR_INVALID_DATA_FORMAT)
        (asserts! (is-valid-security-hash new-security-hash) ERR_INVALID_DATA_FORMAT)
        (asserts! (is-valid-description new-description-text) ERR_METADATA_VALIDATION_FAILED)
        (asserts! (are-valid-metadata-tags new-metadata-tags) ERR_METADATA_VALIDATION_FAILED)

        ;; Apply secure update with timestamp
        (map-set knowledge-storage-units
            { storage-unit-id: unit-id }
            (merge existing-record {
                unit-title: new-unit-title,
                security-hash: new-security-hash,
                description-text: new-description-text,
                last-update-block: block-height,
                metadata-tags: new-metadata-tags
            })
        )
        (ok true)
    )
)

;; User permission granting function
(define-public (grant-user-access-permission
    (unit-id uint)
    (authorized-user principal)
    (access-level (string-ascii 10))
    (duration-blocks uint)
    (can-modify-structure bool)
)
    (let
        (
            (current-block-height block-height)
            (expiry-block (+ current-block-height duration-blocks))
        )
        ;; Validation of inputs and permissions
        (asserts! (storage-unit-exists unit-id) ERR_STORAGE_UNIT_MISSING)
        (asserts! (verify-unit-ownership unit-id tx-sender) ERR_ACCESS_FORBIDDEN)
        (asserts! (is-valid-target-user authorized-user) ERR_INVALID_DATA_FORMAT)
        (asserts! (is-valid-permission-level access-level) ERR_PERMISSION_LEVEL_UNKNOWN)
        (asserts! (is-valid-time-duration duration-blocks) ERR_TIME_CONSTRAINT_FAILED)
        (asserts! (is-valid-boolean-flag can-modify-structure) ERR_INVALID_DATA_FORMAT)

        ;; Create access permission record
        (map-set user-access-permissions
            { storage-unit-id: unit-id, authorized-user: authorized-user }
            {
                access-level: access-level,
                granted-at-block: current-block-height,
                expires-at-block: expiry-block,
                can-modify-structure: can-modify-structure
            }
        )
        (ok true)
    )
)

;; Enhanced permission granting with additional verification
(define-public (establish-enhanced-user-access
    (unit-id uint)
    (authorized-user principal)
    (access-level (string-ascii 10))
    (duration-blocks uint)
    (can-modify-structure bool)
)
    (let
        (
            (current-block-height block-height)
            (expiry-block (+ current-block-height duration-blocks))
            (unit-exists (storage-unit-exists unit-id))
        )
        ;; Comprehensive validation sequence
        (asserts! unit-exists ERR_STORAGE_UNIT_MISSING)
        (asserts! (verify-unit-ownership unit-id tx-sender) ERR_ACCESS_FORBIDDEN)
        (asserts! (is-valid-target-user authorized-user) ERR_INVALID_DATA_FORMAT)
        (asserts! (is-valid-permission-level access-level) ERR_PERMISSION_LEVEL_UNKNOWN)
        (asserts! (is-valid-time-duration duration-blocks) ERR_TIME_CONSTRAINT_FAILED)
        (asserts! (is-valid-boolean-flag can-modify-structure) ERR_INVALID_DATA_FORMAT)

        ;; Establish comprehensive access permission
        (map-set user-access-permissions
            { storage-unit-id: unit-id, authorized-user: authorized-user }
            {
                access-level: access-level,
                granted-at-block: current-block-height,
                expires-at-block: expiry-block,
                can-modify-structure: can-modify-structure
            }
        )
        (ok true)
    )
)

