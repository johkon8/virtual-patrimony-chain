;; virtual-patrimony-chain
;; Engineered for secure handling of unique digital artifacts with granular access control mechanisms

;; Operational result constants for system feedback
(define-constant ERR-ASSET-NOT-FOUND (err u301))
(define-constant ERR-INVALID-VALUE-RANGE (err u304))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u305))
(define-constant ERR-MALFORMED-IDENTIFIER (err u303))
(define-constant ERR-INVALID-RECIPIENT (err u306))
(define-constant ERR-OPERATION-FORBIDDEN (err u307))
(define-constant ERR-ACCESS-DENIED (err u308))
(define-constant ERR-DUPLICATE-ENTRY (err u302))

;; System authority designation established at contract initialization
(define-constant PROTOCOL-OWNER tx-sender)

;; Data storage architecture for asset management
(define-data-var total-registered-assets uint u0)

;; Comprehensive asset metadata repository with structured information storage
(define-map digital-asset-vault
  { asset-id: uint }
  {
    asset-name: (string-ascii 64),
    owner-address: principal,
    value-rating: uint,
    creation-height: uint,
    description: (string-ascii 128),
    category-tags: (list 10 (string-ascii 32))
  }
)

;; Access control matrix for viewing permissions management
(define-map viewer-access-registry
  { asset-id: uint, viewer-address: principal }
  { has-access: bool }
)

;; Internal validation functions for data integrity assurance

;; Asset existence verification in the vault system
(define-private (does-asset-exist (asset-id uint))
  (is-some (map-get? digital-asset-vault { asset-id: asset-id }))
)

;; Category tag validation for structural compliance
(define-private (is-tag-structure-valid (tag-entry (string-ascii 32)))
  (and 
    (> (len tag-entry) u0)
    (< (len tag-entry) u33)
  )
)

;; Complete tag set validation for category assignment
(define-private (validate-tag-collection (tag-set (list 10 (string-ascii 32))))
  (and
    (> (len tag-set) u0)
    (<= (len tag-set) u10)
    (is-eq (len (filter is-tag-structure-valid tag-set)) (len tag-set))
  )
)

;; String length boundary verification utility
(define-private (check-string-limits (text-content (string-ascii 64)) (min-chars uint) (max-chars uint))
  (and 
    (>= (len text-content) min-chars)
    (<= (len text-content) max-chars)
  )
)

;; Ownership verification for asset management operations
(define-private (verify-asset-ownership (asset-id uint) (claimant principal))
  (match (map-get? digital-asset-vault { asset-id: asset-id })
    asset-record (is-eq (get owner-address asset-record) claimant)
    false
  )
)

;; Value rating extraction from asset records
(define-private (get-asset-value-rating (asset-id uint))
  (default-to u0 
    (get value-rating 
      (map-get? digital-asset-vault { asset-id: asset-id })
    )
  )
)

;; Asset counter increment mechanism
(define-private (increment-asset-counter)
  (let ((current-count (var-get total-registered-assets)))
    (var-set total-registered-assets (+ current-count u1))
    (ok current-count)
  )
)

;; Public interface functions for external contract interaction

;; Asset registration with comprehensive validation pipeline
(define-public (create-new-asset (name (string-ascii 64)) (rating uint) (desc (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-asset-id (+ (var-get total-registered-assets) u1))
    )
    ;; Multi-layer input validation process
    (asserts! (and (> (len name) u0) (< (len name) u65)) ERR-MALFORMED-IDENTIFIER)
    (asserts! (and (> rating u0) (< rating u1000000000)) ERR-INVALID-VALUE-RANGE)
    (asserts! (and (> (len desc) u0) (< (len desc) u129)) ERR-MALFORMED-IDENTIFIER)
    (asserts! (validate-tag-collection tags) ERR-MALFORMED-IDENTIFIER)

    ;; Asset record creation and storage
    (map-insert digital-asset-vault
      { asset-id: next-asset-id }
      {
        asset-name: name,
        owner-address: tx-sender,
        value-rating: rating,
        creation-height: block-height,
        description: desc,
        category-tags: tags
      }
    )

    ;; Initial access permission setup
    (map-insert viewer-access-registry
      { asset-id: next-asset-id, viewer-address: tx-sender }
      { has-access: true }
    )

    ;; Counter update and return
    (var-set total-registered-assets next-asset-id)
    (ok next-asset-id)
  )
)

;; Asset ownership transfer with authorization verification
(define-public (transfer-asset-ownership (asset-id uint) (new-owner principal))
  (let
    (
      (current-asset-data (unwrap! (map-get? digital-asset-vault { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (does-asset-exist asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get owner-address current-asset-data) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Ownership record update
    (map-set digital-asset-vault
      { asset-id: asset-id }
      (merge current-asset-data { owner-address: new-owner })
    )
    (ok true)
  )
)

;; Complete asset record modification with validation
(define-public (modify-asset-details (asset-id uint) (new-name (string-ascii 64)) (new-rating uint) (new-desc (string-ascii 128)) (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (existing-data (unwrap! (map-get? digital-asset-vault { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (does-asset-exist asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get owner-address existing-data) tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (and (> (len new-name) u0) (< (len new-name) u65)) ERR-MALFORMED-IDENTIFIER)
    (asserts! (and (> new-rating u0) (< new-rating u1000000000)) ERR-INVALID-VALUE-RANGE)
    (asserts! (and (> (len new-desc) u0) (< (len new-desc) u129)) ERR-MALFORMED-IDENTIFIER)
    (asserts! (validate-tag-collection new-tags) ERR-MALFORMED-IDENTIFIER)

    ;; Record update with new information
    (map-set digital-asset-vault
      { asset-id: asset-id }
      (merge existing-data { 
        asset-name: new-name, 
        value-rating: new-rating, 
        description: new-desc, 
        category-tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Asset removal from vault system
(define-public (remove-asset-from-vault (asset-id uint))
  (let
    (
      (target-asset (unwrap! (map-get? digital-asset-vault { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (does-asset-exist asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get owner-address target-asset) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Asset record deletion
    (map-delete digital-asset-vault { asset-id: asset-id })
    (ok true)
  )
)

;; Asset description retrieval function
(define-public (get-asset-description (asset-id uint))
  (let
    (
      (asset-info (unwrap! (map-get? digital-asset-vault { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (get description asset-info))
  )
)

;; Category tag count determination
(define-public (count-asset-categories (asset-id uint))
  (let
    (
      (asset-info (unwrap! (map-get? digital-asset-vault { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (len (get category-tags asset-info)))
  )
)

;; Name format validation checker
(define-public (verify-name-format (name-input (string-ascii 64)))
  (ok (and (> (len name-input) u0) (<= (len name-input) u64)))
)

