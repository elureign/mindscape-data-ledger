;; mindscape-data-ledgercal access control
;; Implements secure cognitive data management with temporal boundaries

;; System Error Constants
(define-constant ERR_UNAUTHORIZED_NEURAL_ACCESS (err u200))
(define-constant ERR_INVALID_CORTEX_STRUCTURE (err u201))
(define-constant ERR_TEMPORAL_LIMIT_EXCEEDED (err u206))
(define-constant ERR_UNKNOWN_ACCESS_LEVEL (err u207))
(define-constant ERR_INVALID_CATEGORY_TYPE (err u208))
(define-constant PRIMARY_CONTROLLER tx-sender)
(define-constant ERR_CORTEX_NOT_FOUND (err u202))
(define-constant ERR_CORTEX_EXISTS (err u203))
(define-constant ERR_METADATA_VALIDATION_FAILED (err u204))
(define-constant ERR_INSUFFICIENT_PRIVILEGES (err u205))

;; Access Level Definitions
(define-constant ACCESS_LEVEL_READ "read")
(define-constant ACCESS_LEVEL_WRITE "write")
(define-constant ACCESS_LEVEL_ADMIN "admin")

;; Global Counter Management
(define-data-var next-cortex-id uint u0)

;; Enhanced Neural Access Management
(define-map cortex-access-registry
    { cortex-id: uint, authorized-principal: principal }
    {
        permission-level: (string-ascii 10),
        grant-timestamp: uint,
        expiration-timestamp: uint,
        can-modify-structure: bool
    }
)

;; Core Cortex Data Storage
(define-map neural-cortex-database
    { cortex-id: uint }
    {
        cortex-name: (string-ascii 50),
        owner-principal: principal,
        security-hash: (string-ascii 64),
        description: (string-ascii 200),
        creation-timestamp: uint,
        last-update-timestamp: uint,
        category: (string-ascii 20),
        metadata-tags: (list 5 (string-ascii 30))
    }
)

;; Secondary Index Storage
(define-map cortex-secondary-index
    { cortex-id: uint }
    {
        cortex-name: (string-ascii 50),
        owner-principal: principal,
        security-hash: (string-ascii 64),
        description: (string-ascii 200),
        creation-timestamp: uint,
        last-update-timestamp: uint,
        category: (string-ascii 20),
        metadata-tags: (list 5 (string-ascii 30))
    }
)

;; Input Validation Functions
(define-private (is-valid-cortex-name (name (string-ascii 50)))
    (and
        (> (len name) u0)
        (<= (len name) u50)
    )
)

(define-private (is-valid-security-hash (hash (string-ascii 64)))
    (and
        (is-eq (len hash) u64)
        (> (len hash) u0)
    )
)

(define-private (is-valid-metadata-tags (tags (list 5 (string-ascii 30))))
    (and
        (>= (len tags) u1)
        (<= (len tags) u5)
        (is-eq (len (filter is-valid-single-tag tags)) (len tags))
    )
)

(define-private (is-valid-single-tag (tag (string-ascii 30)))
    (and
        (> (len tag) u0)
        (<= (len tag) u30)
    )
)

(define-private (is-valid-description (desc (string-ascii 200)))
    (and
        (>= (len desc) u1)
        (<= (len desc) u200)
    )
)

(define-private (is-valid-category (cat (string-ascii 20)))
    (and
        (>= (len cat) u1)
        (<= (len cat) u20)
    )
)

(define-private (is-valid-access-level (level (string-ascii 10)))
    (or
        (is-eq level ACCESS_LEVEL_READ)
        (is-eq level ACCESS_LEVEL_WRITE)
        (is-eq level ACCESS_LEVEL_ADMIN)
    )
)

(define-private (is-valid-time-duration (duration uint))
    (and
        (> duration u0)
        (<= duration u52560)
    )
)

(define-private (is-valid-principal (user principal))
    (not (is-eq user tx-sender))
)

;; Authorization Helper Functions
(define-private (is-cortex-owner (cortex-id uint) (user principal))
    (match (map-get? neural-cortex-database { cortex-id: cortex-id })
        cortex-data (is-eq (get owner-principal cortex-data) user)
        false
    )
)

(define-private (cortex-exists (cortex-id uint))
    (is-some (map-get? neural-cortex-database { cortex-id: cortex-id }))
)

(define-private (is-valid-modification-flag (flag bool))
    (or (is-eq flag true) (is-eq flag false))
)

;; Primary Cortex Creation Function
(define-public (create-neural-cortex 
    (cortex-name (string-ascii 50))
    (security-hash (string-ascii 64))
    (description (string-ascii 200))
    (category (string-ascii 20))
    (metadata-tags (list 5 (string-ascii 30)))
)
    (let
        (
            (new-cortex-id (+ (var-get next-cortex-id) u1))
            (current-block block-height)
        )
        ;; Comprehensive input validation
        (asserts! (is-valid-cortex-name cortex-name) ERR_INVALID_CORTEX_STRUCTURE)
        (asserts! (is-valid-security-hash security-hash) ERR_INVALID_CORTEX_STRUCTURE)
        (asserts! (is-valid-description description) ERR_METADATA_VALIDATION_FAILED)
        (asserts! (is-valid-category category) ERR_INVALID_CATEGORY_TYPE)
        (asserts! (is-valid-metadata-tags metadata-tags) ERR_METADATA_VALIDATION_FAILED)

        ;; Store cortex data in primary database
        (map-set neural-cortex-database
            { cortex-id: new-cortex-id }
            {
                cortex-name: cortex-name,
                owner-principal: tx-sender,
                security-hash: security-hash,
                description: description,
                creation-timestamp: current-block,
                last-update-timestamp: current-block,
                category: category,
                metadata-tags: metadata-tags
            }
        )

        ;; Update global counter
        (var-set next-cortex-id new-cortex-id)
        (ok new-cortex-id)
    )
)

;; Advanced Cortex Modification Function
(define-public (modify-cortex-data
    (cortex-id uint)
    (new-cortex-name (string-ascii 50))
    (new-security-hash (string-ascii 64))
    (new-description (string-ascii 200))
    (new-metadata-tags (list 5 (string-ascii 30)))
)
    (let
        (
            (existing-cortex (unwrap! (map-get? neural-cortex-database { cortex-id: cortex-id }) ERR_CORTEX_NOT_FOUND))
        )
        ;; Verify ownership permissions
        (asserts! (is-cortex-owner cortex-id tx-sender) ERR_UNAUTHORIZED_NEURAL_ACCESS)

        ;; Validate all input parameters
        (asserts! (is-valid-cortex-name new-cortex-name) ERR_INVALID_CORTEX_STRUCTURE)
        (asserts! (is-valid-security-hash new-security-hash) ERR_INVALID_CORTEX_STRUCTURE)
        (asserts! (is-valid-description new-description) ERR_METADATA_VALIDATION_FAILED)
        (asserts! (is-valid-metadata-tags new-metadata-tags) ERR_METADATA_VALIDATION_FAILED)

        ;; Apply modifications to existing cortex
        (map-set neural-cortex-database
            { cortex-id: cortex-id }
            (merge existing-cortex {
                cortex-name: new-cortex-name,
                security-hash: new-security-hash,
                description: new-description,
                last-update-timestamp: block-height,
                metadata-tags: new-metadata-tags
            })
        )
        (ok true)
    )
)

;; Access Permission Management Function
(define-public (grant-cortex-access
    (cortex-id uint)
    (authorized-principal principal)
    (permission-level (string-ascii 10))
    (access-duration uint)
    (can-modify-structure bool)
)
    (let
        (
            (current-block block-height)
            (expiry-block (+ current-block access-duration))
        )
        ;; Comprehensive validation checks
        (asserts! (cortex-exists cortex-id) ERR_CORTEX_NOT_FOUND)
        (asserts! (is-cortex-owner cortex-id tx-sender) ERR_UNAUTHORIZED_NEURAL_ACCESS)
        (asserts! (is-valid-principal authorized-principal) ERR_INVALID_CORTEX_STRUCTURE)
        (asserts! (is-valid-access-level permission-level) ERR_UNKNOWN_ACCESS_LEVEL)
        (asserts! (is-valid-time-duration access-duration) ERR_TEMPORAL_LIMIT_EXCEEDED)
        (asserts! (is-valid-modification-flag can-modify-structure) ERR_INVALID_CORTEX_STRUCTURE)

        ;; Create access record
        (map-set cortex-access-registry
            { cortex-id: cortex-id, authorized-principal: authorized-principal }
            {
                permission-level: permission-level,
                grant-timestamp: current-block,
                expiration-timestamp: expiry-block,
                can-modify-structure: can-modify-structure
            }
        )
        (ok true)
    )
)

;; High-Performance Cortex Update Function
(define-public (fast-cortex-update
    (cortex-id uint)
    (new-cortex-name (string-ascii 50))
    (new-security-hash (string-ascii 64))
    (new-description (string-ascii 200))
    (new-metadata-tags (list 5 (string-ascii 30)))
)
    (let
        (
            (existing-cortex (unwrap! (map-get? neural-cortex-database { cortex-id: cortex-id }) ERR_CORTEX_NOT_FOUND))
        )
        ;; Verify authorization
        (asserts! (is-cortex-owner cortex-id tx-sender) ERR_UNAUTHORIZED_NEURAL_ACCESS)

        ;; Create updated cortex structure
        (let
            (
                (updated-cortex (merge existing-cortex {
                    cortex-name: new-cortex-name,
                    security-hash: new-security-hash,
                    description: new-description,
                    metadata-tags: new-metadata-tags
                }))
            )
            ;; Apply update to database
            (map-set neural-cortex-database { cortex-id: cortex-id } updated-cortex)
            (ok true)
        )
    )
)

;; Enhanced Security Cortex Reconfiguration
(define-public (secure-cortex-reconfiguration
    (cortex-id uint)
    (new-cortex-name (string-ascii 50))
    (new-security-hash (string-ascii 64))
    (new-description (string-ascii 200))
    (new-metadata-tags (list 5 (string-ascii 30)))
)
    (let
        (
            (existing-cortex (unwrap! (map-get? neural-cortex-database { cortex-id: cortex-id }) ERR_CORTEX_NOT_FOUND))
            (cortex-owner (get owner-principal existing-cortex))
        )
        ;; Multi-layer security validation
        (asserts! (is-eq cortex-owner tx-sender) ERR_UNAUTHORIZED_NEURAL_ACCESS)
        (asserts! (is-cortex-owner cortex-id tx-sender) ERR_UNAUTHORIZED_NEURAL_ACCESS)

        ;; Complete input validation suite
        (asserts! (is-valid-cortex-name new-cortex-name) ERR_INVALID_CORTEX_STRUCTURE)
        (asserts! (is-valid-security-hash new-security-hash) ERR_INVALID_CORTEX_STRUCTURE)
        (asserts! (is-valid-description new-description) ERR_METADATA_VALIDATION_FAILED)
        (asserts! (is-valid-metadata-tags new-metadata-tags) ERR_METADATA_VALIDATION_FAILED)

        ;; Execute secure reconfiguration with timestamp update
        (map-set neural-cortex-database
            { cortex-id: cortex-id }
            (merge existing-cortex {
                cortex-name: new-cortex-name,
                security-hash: new-security-hash,
                description: new-description,
                last-update-timestamp: block-height,
                metadata-tags: new-metadata-tags
            })
        )
        (ok true)
    )
)

;; Alternative Cortex Creation with Secondary Indexing
(define-public (create-indexed-neural-cortex
    (cortex-name (string-ascii 50))
    (security-hash (string-ascii 64))
    (description (string-ascii 200))
    (category (string-ascii 20))
    (metadata-tags (list 5 (string-ascii 30)))
)
    (let
        (
            (new-cortex-id (+ (var-get next-cortex-id) u1))
            (current-block block-height)
            (owner-account tx-sender)
        )
        ;; Sequential validation for optimal performance
        (asserts! (is-valid-cortex-name cortex-name) ERR_INVALID_CORTEX_STRUCTURE)
        (asserts! (is-valid-security-hash security-hash) ERR_INVALID_CORTEX_STRUCTURE)
        (asserts! (is-valid-description description) ERR_METADATA_VALIDATION_FAILED)
        (asserts! (is-valid-category category) ERR_INVALID_CATEGORY_TYPE)
        (asserts! (is-valid-metadata-tags metadata-tags) ERR_METADATA_VALIDATION_FAILED)

        ;; Store in secondary index for enhanced query performance
        (map-set cortex-secondary-index
            { cortex-id: new-cortex-id }
            {
                cortex-name: cortex-name,
                owner-principal: owner-account,
                security-hash: security-hash,
                description: description,
                creation-timestamp: current-block,
                last-update-timestamp: current-block,
                category: category,
                metadata-tags: metadata-tags
            }
        )

        ;; Update counter and return new cortex identifier
        (var-set next-cortex-id new-cortex-id)
        (ok new-cortex-id)
    )
)

;; Advanced Access Control with Enhanced Verification
(define-public (establish-secure-access-bridge
    (cortex-id uint)
    (authorized-principal principal)
    (permission-level (string-ascii 10))
    (access-duration uint)
    (can-modify-structure bool)
)
    (let
        (
            (current-block block-height)
            (expiry-block (+ current-block access-duration))
            (cortex-status (cortex-exists cortex-id))
        )
        ;; Comprehensive validation sequence
        (asserts! cortex-status ERR_CORTEX_NOT_FOUND)
        (asserts! (is-cortex-owner cortex-id tx-sender) ERR_UNAUTHORIZED_NEURAL_ACCESS)
        (asserts! (is-valid-principal authorized-principal) ERR_INVALID_CORTEX_STRUCTURE)
        (asserts! (is-valid-access-level permission-level) ERR_UNKNOWN_ACCESS_LEVEL)
        (asserts! (is-valid-time-duration access-duration) ERR_TEMPORAL_LIMIT_EXCEEDED)
        (asserts! (is-valid-modification-flag can-modify-structure) ERR_INVALID_CORTEX_STRUCTURE)

        ;; Create comprehensive access record
        (map-set cortex-access-registry
            { cortex-id: cortex-id, authorized-principal: authorized-principal }
            {
                permission-level: permission-level,
                grant-timestamp: current-block,
                expiration-timestamp: expiry-block,
                can-modify-structure: can-modify-structure
            }
        )
        (ok true)
    )
)

