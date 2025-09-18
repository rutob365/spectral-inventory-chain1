;; spectral-inventory-chain

;; -----------------------------
;; CORE PROTOCOL CONSTANTS
;; -----------------------------
(define-constant PROTOCOL-OWNER tx-sender)

;; System response error codes for operation feedback
(define-constant ERR-ASSET-NOT-FOUND (err u301))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u307)) 
(define-constant ERR-DUPLICATE-ENTRY (err u302))
(define-constant ERR-INVALID-IDENTIFIER (err u303))
(define-constant ERR-DIMENSION-OUT-OF-BOUNDS (err u304))
(define-constant ERR-PERMISSION-DENIED (err u305))
(define-constant ERR-INVALID-RECIPIENT (err u306))
(define-constant ERR-VIEW-ACCESS-DENIED (err u308))

;; -----------------------------
;; STATE MANAGEMENT VARIABLES
;; -----------------------------
;; Global counter tracking total registered digital assets
(define-data-var total-vault-entries uint u0)

;; -----------------------------
;; PRIMARY DATA MAPPINGS
;; -----------------------------
;; Core asset storage mapping with comprehensive metadata
(define-map digital-vault-storage
  { vault-entry-id: uint }
  {
    asset-title: (string-ascii 64),
    original-creator: principal,
    spatial-value: uint,
    creation-block-height: uint,
    extended-metadata: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control mapping for vault entry permissions
(define-map vault-access-control
  { vault-entry-id: uint, authorized-user: principal }
  { viewing-permitted: bool }
)

;; -----------------------------
;; INTERNAL VALIDATION HELPERS
;; -----------------------------
;; Confirms presence of vault entry in storage system
(define-private (vault-entry-present? (entry-id uint))
  (is-some (map-get? digital-vault-storage { vault-entry-id: entry-id }))
)

;; Verifies creator ownership of specified vault entry
(define-private (verify-creator-ownership (entry-id uint) (creator-address principal))
  (match (map-get? digital-vault-storage { vault-entry-id: entry-id })
    vault-data (is-eq (get original-creator vault-data) creator-address)
    false
  )
)

;; Extracts spatial dimension value from vault entry
(define-private (extract-spatial-dimension (entry-id uint))
  (default-to u0 
    (get spatial-value 
      (map-get? digital-vault-storage { vault-entry-id: entry-id })
    )
  )
)

;; Validates individual classification tag format compliance
(define-private (valid-classification-tag? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Performs batch validation on classification tag collection
(define-private (validate-tag-collection (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter valid-classification-tag? tag-list)) (len tag-list))
  )
)

;; String length boundary verification utility
(define-private (check-string-boundaries (input-string (string-ascii 64)) (min-bound uint) (max-bound uint))
  (and 
    (>= (len input-string) min-bound)
    (<= (len input-string) max-bound)
  )
)

;; Atomically increments vault counter and returns previous state
(define-private (advance-vault-counter)
  (let ((previous-count (var-get total-vault-entries)))
    (var-set total-vault-entries (+ previous-count u1))
    (ok previous-count)
  )
)

;; -----------------------------
;; PUBLIC PROTOCOL FUNCTIONS
;; -----------------------------
;; Registers new digital asset in quantum vault system
(define-public (create-vault-entry (title (string-ascii 64)) (spatial-dimension uint) (metadata (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-entry-id (+ (var-get total-vault-entries) u1))
    )
    ;; Comprehensive input validation protocol
    (asserts! (and (> (len title) u0) (< (len title) u65)) ERR-INVALID-IDENTIFIER)
    (asserts! (and (> spatial-dimension u0) (< spatial-dimension u1000000000)) ERR-DIMENSION-OUT-OF-BOUNDS)
    (asserts! (and (> (len metadata) u0) (< (len metadata) u129)) ERR-INVALID-IDENTIFIER)
    (asserts! (validate-tag-collection tags) ERR-INVALID-IDENTIFIER)

    ;; Create new vault entry record
    (map-insert digital-vault-storage
      { vault-entry-id: next-entry-id }
      {
        asset-title: title,
        original-creator: tx-sender,
        spatial-value: spatial-dimension,
        creation-block-height: block-height,
        extended-metadata: metadata,
        classification-tags: tags
      }
    )

    ;; Establish creator access privileges
    (map-insert vault-access-control
      { vault-entry-id: next-entry-id, authorized-user: tx-sender }
      { viewing-permitted: true }
    )

    ;; Update global vault counter
    (var-set total-vault-entries next-entry-id)
    (ok next-entry-id)
  )
)

;; Retrieves extended metadata from specified vault entry
(define-public (get-vault-metadata (entry-id uint))
  (let
    (
      (vault-record (unwrap! (map-get? digital-vault-storage { vault-entry-id: entry-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (get extended-metadata vault-record))
  )
)

;; Validates user access authorization for vault entry
(define-public (check-access-rights (entry-id uint) (user-principal principal))
  (let
    (
      (access-record (map-get? vault-access-control { vault-entry-id: entry-id, authorized-user: user-principal }))
    )
    (ok (is-some access-record))
  )
)

;; Calculates total classification tags for vault entry
(define-public (calculate-tag-count (entry-id uint))
  (let
    (
      (vault-record (unwrap! (map-get? digital-vault-storage { vault-entry-id: entry-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (len (get classification-tags vault-record)))
  )
)

;; Verifies title format against protocol specifications
(define-public (verify-title-compliance (title (string-ascii 64)))
  (ok (and (> (len title) u0) (<= (len title) u64)))
)

;; Executes ownership transfer protocol for vault entries
(define-public (execute-ownership-transfer (entry-id uint) (recipient-principal principal))
  (let
    (
      (current-vault-data (unwrap! (map-get? digital-vault-storage { vault-entry-id: entry-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (vault-entry-present? entry-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get original-creator current-vault-data) tx-sender) ERR-PERMISSION-DENIED)

    ;; Update ownership record in vault storage
    (map-set digital-vault-storage
      { vault-entry-id: entry-id }
      (merge current-vault-data { original-creator: recipient-principal })
    )
    (ok true)
  )
)

;; Updates comprehensive vault entry metadata
(define-public (update-vault-metadata (entry-id uint) (updated-title (string-ascii 64)) (updated-spatial uint) (updated-metadata (string-ascii 128)) (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (existing-vault-data (unwrap! (map-get? digital-vault-storage { vault-entry-id: entry-id }) ERR-ASSET-NOT-FOUND))
    )
    ;; Multi-layer validation sequence
    (asserts! (vault-entry-present? entry-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get original-creator existing-vault-data) tx-sender) ERR-PERMISSION-DENIED)
    (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) ERR-INVALID-IDENTIFIER)
    (asserts! (and (> updated-spatial u0) (< updated-spatial u1000000000)) ERR-DIMENSION-OUT-OF-BOUNDS)
    (asserts! (and (> (len updated-metadata) u0) (< (len updated-metadata) u129)) ERR-INVALID-IDENTIFIER)
    (asserts! (validate-tag-collection updated-tags) ERR-INVALID-IDENTIFIER)

    ;; Apply comprehensive metadata updates
    (map-set digital-vault-storage
      { vault-entry-id: entry-id }
      (merge existing-vault-data { 
        asset-title: updated-title, 
        spatial-value: updated-spatial, 
        extended-metadata: updated-metadata, 
        classification-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Executes permanent vault entry deletion protocol
(define-public (delete-vault-entry (entry-id uint))
  (let
    (
      (target-vault-data (unwrap! (map-get? digital-vault-storage { vault-entry-id: entry-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (vault-entry-present? entry-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get original-creator target-vault-data) tx-sender) ERR-PERMISSION-DENIED)

    ;; Execute vault entry removal
    (map-delete digital-vault-storage { vault-entry-id: entry-id })
    (ok true)
  )
)

