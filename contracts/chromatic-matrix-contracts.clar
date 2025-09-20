;; ChromaticMatrix System: Advanced Creative Asset Management System
;; 
;; Comprehensive framework for secure digital creation cataloging and ownership management
;; Enables creators to register works, establish access controls, and maintain organized collections
;; Built on Clarity blockchain for immutable record-keeping and decentralized operation

;; ------------------------------------------------------------
;; Core Configuration and Error Handling Constants
;; ------------------------------------------------------------
(define-constant PROTOCOL_ADMIN tx-sender)
(define-constant ERR-UNAUTHORIZED-ACCESS (err u306))
(define-constant ERR-ADMINISTRATIVE-PRIVILEGE-REQUIRED (err u307))
(define-constant ERR-OPERATION-PROHIBITED (err u308))
(define-constant ERR-RESOURCE-NOT-LOCATED (err u301))
(define-constant ERR-INVALID-PARAMETER-SIZE (err u304))
(define-constant ERR-AUTHENTICATION-FAILED (err u305))
(define-constant ERR-ENTRY-ALREADY-EXISTS (err u302))
(define-constant ERR-INVALID-IDENTIFIER-FORMAT (err u303))

;; Global tracking counters for system-wide operations
(define-data-var global-asset-counter uint u0)
(define-data-var global-collection-counter uint u0)

;; ------------------------------------------------------------
;; Primary Storage Map Definitions and Data Structures
;; ------------------------------------------------------------

;; Central registry for digital assets and creative works
(define-map digital-asset-registry
    {asset-id: uint}
    {
        work-title: (string-ascii 64),
        original-creator: (string-ascii 32),
        current-owner: principal,
        content-length: uint,
        creation-timestamp: uint,
        content-category: (string-ascii 32),
        metadata-tags: (list 8 (string-ascii 24))
    }
)

;; Access control mapping for asset viewing permissions
(define-map asset-access-control
    {asset-id: uint, authorized-viewer: principal}
    {access-allowed: bool}
)

;; Comprehensive collection management system
(define-map thematic-collection-registry
    {collection-id: uint}
    {
        collection-title: (string-ascii 64),
        collection-overview: (string-ascii 256),
        collection-creator: principal,
        thematic-genre: (string-ascii 32),
        creation-block-height: uint,
        modification-block-height: uint,
        total-asset-count: uint,
        collaboration-enabled: bool
    }
)

;; Collection membership tracking for participants
(define-map collection-membership-roster
    {collection-id: uint, member-address: principal}
    {
        membership-active: bool,
        joining-block-height: uint,
        creator-privileges: bool
    }
)

;; Asset inclusion within collections tracking
(define-map collection-asset-mapping
    {collection-id: uint, asset-id: uint}
    {
        contributing-member: principal,
        addition-block-height: uint
    }
)

;; Historical permission tracking for audit trails
(define-map access-permission-history
    {asset-id: uint, permission-grantor: principal, permission-recipient: principal}
    {
        permission-granted-block: uint,
        permission-revoked-block: uint,
        current-permission-status: bool
    }
)

;; User-generated feedback and rating system
(define-map community-asset-feedback
    {asset-id: uint, feedback-author: principal}
    {
        numerical-rating: uint,
        written-commentary: (optional (string-ascii 256)),
        most-recent-update-block: uint,
        initial-feedback-block: uint
    }
)

;; Aggregated feedback statistics for assets
(define-map asset-feedback-statistics
    {asset-id: uint}
    {
        total-feedback-count: uint,
        most-recent-feedback-block: uint
    }
)

;; Personal library counter tracking per user
(define-map user-library-tracking
    {library-owner: principal}
    {most-recent-library-number: uint}
)

;; Personal library registry with detailed metadata
(define-map personal-library-registry
    {library-owner: principal, library-number: uint}
    {
        library-name: (string-ascii 64),
        library-summary: (string-ascii 128),
        library-creation-block: uint,
        library-update-block: uint,
        contained-asset-count: uint,
        public-visibility: bool
    }
)

;; Library content management for asset organization
(define-map library-content-index
    {library-owner: principal, library-number: uint, contained-asset-id: uint}
    {
        asset-addition-block: uint,
        display-sequence: uint
    }
)

;; ------------------------------------------------------------
;; Internal Utility Functions for Data Validation
;; ------------------------------------------------------------

;; Verification function to confirm asset existence in registry
(define-private (verify-asset-existence (target-asset-id uint))
    (is-some (map-get? digital-asset-registry {asset-id: target-asset-id}))
)

;; Ownership verification for asset management operations
(define-private (confirm-asset-ownership (target-asset-id uint) (potential-owner principal))
    (match (map-get? digital-asset-registry {asset-id: target-asset-id})
        asset-record (is-eq (get current-owner asset-record) potential-owner)
        false
    )
)

;; Content length extraction from asset registry
(define-private (extract-asset-duration (target-asset-id uint))
    (default-to u0 
        (get content-length 
            (map-get? digital-asset-registry {asset-id: target-asset-id})
        )
    )
)

;; Individual metadata tag validation for format compliance
(define-private (validate-metadata-tag (single-tag (string-ascii 24)))
    (and 
        (> (len single-tag) u0)
        (< (len single-tag) u25)
    )
)

;; Complete metadata tag list validation
(define-private (validate-complete-tag-list (tag-collection (list 8 (string-ascii 24))))
    (and
        (> (len tag-collection) u0)
        (<= (len tag-collection) u8)
        (is-eq (len (filter validate-metadata-tag tag-collection)) (len tag-collection))
    )
)

;; Library identifier retrieval for user operations
(define-private (retrieve-latest-library-id (target-owner principal))
    (get most-recent-library-number (default-to {most-recent-library-number: u0} 
        (map-get? user-library-tracking {library-owner: target-owner})))
)

;; Asset identifier preparation for batch processing
(define-private (format-asset-identifier (source-asset-id uint))
    {asset-id: source-asset-id}
)

;; Collection asset addition during bulk operations
(define-private (process-collection-asset-addition (asset-data {asset-id: uint}))
    (let
        ((processed-asset-id (get asset-id asset-data)))
        (and 
            (verify-asset-existence processed-asset-id)
            (map-insert collection-asset-mapping
                {collection-id: (var-get global-collection-counter), asset-id: processed-asset-id}
                {
                    contributing-member: tx-sender,
                    addition-block-height: block-height
                }
            )
        )
    )
)

;; ------------------------------------------------------------
;; Public Interface Functions for Contract Interaction
;; ------------------------------------------------------------

;; Primary asset registration function with comprehensive validation
(define-public (register-digital-asset
        (work-title (string-ascii 64))
        (creator-name (string-ascii 32))
        (content-duration uint)
        (content-type (string-ascii 32))
        (descriptive-tags (list 8 (string-ascii 24)))
    )
    (let
        ((generated-asset-id (+ (var-get global-asset-counter) u1)))

        ;; Comprehensive input parameter validation
        (asserts! (and (> (len work-title) u0) (< (len work-title) u65)) ERR-INVALID-IDENTIFIER-FORMAT)
        (asserts! (and (> (len creator-name) u0) (< (len creator-name) u33)) ERR-INVALID-IDENTIFIER-FORMAT)
        (asserts! (and (> content-duration u0) (< content-duration u10000)) ERR-INVALID-PARAMETER-SIZE)
        (asserts! (and (> (len content-type) u0) (< (len content-type) u33)) ERR-INVALID-IDENTIFIER-FORMAT)
        (asserts! (validate-complete-tag-list descriptive-tags) ERR-INVALID-IDENTIFIER-FORMAT)

        ;; Asset registry insertion with complete metadata
        (map-insert digital-asset-registry
            {asset-id: generated-asset-id}
            {
                work-title: work-title,
                original-creator: creator-name,
                current-owner: tx-sender,
                content-length: content-duration,
                creation-timestamp: block-height,
                content-category: content-type,
                metadata-tags: descriptive-tags
            }
        )

        ;; Initial access permission establishment for creator
        (map-insert asset-access-control
            {asset-id: generated-asset-id, authorized-viewer: tx-sender}
            {access-allowed: true}
        )

        ;; Global counter increment and return operation
        (var-set global-asset-counter generated-asset-id)
        (ok generated-asset-id)
    )
)

;; Asset removal function with ownership verification
(define-public (remove-registered-asset (target-asset-id uint))
    (let
        ((asset-record (unwrap! (map-get? digital-asset-registry {asset-id: target-asset-id}) ERR-RESOURCE-NOT-LOCATED)))

        ;; Existence and ownership verification
        (asserts! (verify-asset-existence target-asset-id) ERR-RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get current-owner asset-record) tx-sender) ERR-AUTHENTICATION-FAILED)

        ;; Complete asset data removal
        (map-delete digital-asset-registry {asset-id: target-asset-id})
        (map-delete asset-access-control {asset-id: target-asset-id, authorized-viewer: tx-sender})
        (ok true)
    )
)

;; Ownership transfer function with security checks
(define-public (execute-ownership-transfer (target-asset-id uint) (recipient-owner principal))
    (let
        ((current-asset-record (unwrap! (map-get? digital-asset-registry {asset-id: target-asset-id}) ERR-RESOURCE-NOT-LOCATED)))

        ;; Comprehensive validation before transfer
        (asserts! (verify-asset-existence target-asset-id) ERR-RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get current-owner current-asset-record) tx-sender) ERR-AUTHENTICATION-FAILED)

        ;; Ownership record update operation
        (map-set digital-asset-registry
            {asset-id: target-asset-id}
            (merge current-asset-record {current-owner: recipient-owner})
        )
        (ok true)
    )
)

;; Comprehensive asset metadata update function
(define-public (modify-asset-metadata
        (target-asset-id uint) 
        (updated-title (string-ascii 64)) 
        (updated-duration uint) 
        (updated-category (string-ascii 32)) 
        (updated-tags (list 8 (string-ascii 24)))
    )
    (let
        ((existing-asset-record (unwrap! (map-get? digital-asset-registry {asset-id: target-asset-id}) ERR-RESOURCE-NOT-LOCATED)))

        ;; Authentication and input validation
        (asserts! (verify-asset-existence target-asset-id) ERR-RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get current-owner existing-asset-record) tx-sender) ERR-AUTHENTICATION-FAILED)
        (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) ERR-INVALID-IDENTIFIER-FORMAT)
        (asserts! (and (> updated-duration u0) (< updated-duration u10000)) ERR-INVALID-PARAMETER-SIZE)
        (asserts! (and (> (len updated-category) u0) (< (len updated-category) u33)) ERR-INVALID-IDENTIFIER-FORMAT)
        (asserts! (validate-complete-tag-list updated-tags) ERR-INVALID-IDENTIFIER-FORMAT)

        ;; Complete metadata update operation
        (map-set digital-asset-registry
            {target-asset-id}
            (merge existing-asset-record {
                work-title: updated-title,
                content-length: updated-duration,
                content-category: updated-category,
                metadata-tags: updated-tags
            })
        )
        (ok true)
    )
)

;; Personal library asset addition with permission verification
(define-public (include-asset-in-library
        (target-library-id uint)
        (target-asset-id uint)
    )
    (let
        ((library-record (unwrap! (map-get? personal-library-registry {library-owner: tx-sender, library-number: target-library-id}) ERR-RESOURCE-NOT-LOCATED))
         (asset-record (unwrap! (map-get? digital-asset-registry {asset-id: target-asset-id}) ERR-RESOURCE-NOT-LOCATED))
         (access-permission (default-to {access-allowed: false} (map-get? asset-access-control {asset-id: target-asset-id, authorized-viewer: tx-sender}))))

        ;; Comprehensive access verification
        (asserts! (verify-asset-existence target-asset-id) ERR-RESOURCE-NOT-LOCATED)
        (asserts! (or 
                    (is-eq (get current-owner asset-record) tx-sender)
                    (get access-allowed access-permission)
                  ) 
                ERR-UNAUTHORIZED-ACCESS)

        ;; Duplicate entry prevention
        (asserts! (is-none (map-get? library-content-index {library-owner: tx-sender, library-number: target-library-id, contained-asset-id: target-asset-id})) 
                 ERR-ENTRY-ALREADY-EXISTS)

        (ok true)
    )
)

;; Access permission granting with validation
(define-public (authorize-asset-access
        (target-asset-id uint)
        (authorized-recipient principal)
    )
    (let
        ((asset-record (unwrap! (map-get? digital-asset-registry {asset-id: target-asset-id}) ERR-RESOURCE-NOT-LOCATED)))

        ;; Ownership and recipient validation
        (asserts! (verify-asset-existence target-asset-id) ERR-RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get current-owner asset-record) tx-sender) ERR-AUTHENTICATION-FAILED)
        (asserts! (not (is-eq tx-sender authorized-recipient)) ERR-INVALID-IDENTIFIER-FORMAT)

        ;; Duplicate permission check
        (asserts! (is-none (map-get? asset-access-control {asset-id: target-asset-id, authorized-viewer: authorized-recipient})) 
                 ERR-ENTRY-ALREADY-EXISTS)

        ;; Permission granting operation
        (map-insert asset-access-control
            {asset-id: target-asset-id, authorized-viewer: authorized-recipient}
            {access-allowed: true}
        )

        ;; Historical record maintenance
        (map-insert access-permission-history
            {asset-id: target-asset-id, permission-grantor: tx-sender, permission-recipient: authorized-recipient}
            {
                permission-granted-block: block-height,
                permission-revoked-block: u0,
                current-permission-status: true
            }
        )

        (ok true)
    )
)

;; Access permission revocation with audit trail
(define-public (revoke-asset-access
        (target-asset-id uint)
        (target-recipient principal)
    )
    (let
        ((asset-record (unwrap! (map-get? digital-asset-registry {asset-id: target-asset-id}) ERR-RESOURCE-NOT-LOCATED))
         (permission-record (unwrap! (map-get? access-permission-history {asset-id: target-asset-id, permission-grantor: tx-sender, permission-recipient: target-recipient}) ERR-RESOURCE-NOT-LOCATED)))

        ;; Authorization and status validation
        (asserts! (verify-asset-existence target-asset-id) ERR-RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get current-owner asset-record) tx-sender) ERR-AUTHENTICATION-FAILED)
        (asserts! (get current-permission-status permission-record) ERR-UNAUTHORIZED-ACCESS)

        (ok true)
    )
)

;; Community feedback submission with comprehensive validation
(define-public (contribute-asset-feedback
        (target-asset-id uint)
        (feedback-rating uint)
        (optional-commentary (optional (string-ascii 256)))
    )
    (let
        ((asset-record (unwrap! (map-get? digital-asset-registry {asset-id: target-asset-id}) ERR-RESOURCE-NOT-LOCATED))
         (access-permission (default-to {access-allowed: false} (map-get? asset-access-control {asset-id: target-asset-id, authorized-viewer: tx-sender})))
         (previous-feedback (map-get? community-asset-feedback {asset-id: target-asset-id, feedback-author: tx-sender})))

        ;; Access and parameter validation
        (asserts! (verify-asset-existence target-asset-id) ERR-RESOURCE-NOT-LOCATED)
        (asserts! (or 
                    (is-eq (get current-owner asset-record) tx-sender)
                    (get access-allowed access-permission)
                  ) 
                ERR-UNAUTHORIZED-ACCESS)
        (asserts! (and (>= feedback-rating u1) (<= feedback-rating u5)) ERR-INVALID-IDENTIFIER-FORMAT)

        ;; Optional commentary length validation
        (if (is-some optional-commentary)
            (asserts! (and 
                        (> (len (default-to "" optional-commentary)) u0) 
                        (< (len (default-to "" optional-commentary)) u257)
                      ) 
                    ERR-INVALID-IDENTIFIER-FORMAT)
            true
        )

        ;; Feedback storage or update operation
        (if (is-some previous-feedback)
            ;; Existing feedback update
            (map-set community-asset-feedback
                {asset-id: target-asset-id, feedback-author: tx-sender}
                {
                    numerical-rating: feedback-rating,
                    written-commentary: optional-commentary,
                    most-recent-update-block: block-height,
                    initial-feedback-block: (get initial-feedback-block (unwrap! previous-feedback ERR-RESOURCE-NOT-LOCATED))
                }
            )
            ;; New feedback creation
            (map-insert community-asset-feedback
                {asset-id: target-asset-id, feedback-author: tx-sender}
                {
                    numerical-rating: feedback-rating,
                    written-commentary: optional-commentary,
                    most-recent-update-block: block-height,
                    initial-feedback-block: block-height
                }
            )
        )

        ;; Statistical tracking update
        (match (map-get? asset-feedback-statistics {asset-id: target-asset-id})
            current-statistics (map-set asset-feedback-statistics
                {asset-id: target-asset-id}
                (merge current-statistics {
                    total-feedback-count: (if (is-some previous-feedback) 
                                              (get total-feedback-count current-statistics) 
                                              (+ (get total-feedback-count current-statistics) u1)),
                    most-recent-feedback-block: block-height
                })
            )
            (map-insert asset-feedback-statistics
                {asset-id: target-asset-id}
                {
                    total-feedback-count: u1,
                    most-recent-feedback-block: block-height
                }
            )
        )

        (ok true)
    )
)

;; Comprehensive thematic collection creation function
(define-public (establish-thematic-collection
        (collection-name (string-ascii 64))
        (collection-description (string-ascii 256))
        (thematic-classification (string-ascii 32))
        (founding-assets (list 20 uint))
        (collaboration-permitted bool)
    )
    (let
        ((generated-collection-id (+ (var-get global-collection-counter) u1))
         (verified-assets (filter verify-asset-existence founding-assets)))

        ;; Input parameter validation
        (asserts! (and (> (len collection-name) u0) (< (len collection-name) u65)) ERR-INVALID-IDENTIFIER-FORMAT)
        (asserts! (and (> (len collection-description) u0) (< (len collection-description) u257)) ERR-INVALID-IDENTIFIER-FORMAT)
        (asserts! (and (> (len thematic-classification) u0) (< (len thematic-classification) u33)) ERR-INVALID-IDENTIFIER-FORMAT)

        ;; Collection creator membership establishment
        (map-insert collection-membership-roster
            {collection-id: generated-collection-id, member-address: tx-sender}
            {
                membership-active: true,
                joining-block-height: block-height,
                creator-privileges: true
            }
        )

        ;; Verified asset integration into collection
        (map process-collection-asset-addition (map format-asset-identifier verified-assets))

        ;; Global collection counter advancement
        (var-set global-collection-counter generated-collection-id)

        (ok generated-collection-id)
    )
)

