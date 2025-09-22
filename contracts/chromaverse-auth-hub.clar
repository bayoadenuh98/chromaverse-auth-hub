;; ChromaVerse Authentication Hub

;; ========================================
;; SYSTEM CONSTANTS & ERROR HANDLERS
;; ========================================

;; Master operator of the registry system
(define-constant REGISTRY-MASTER tx-sender)

;; Error response codes for system failures
(define-constant ERR-ACCESS-VIOLATION (err u305)) 
(define-constant ERR-INVALID-TARGET (err u306))  
(define-constant ERR-ASSET-NOT-FOUND (err u301))
(define-constant ERR-DUPLICATE-ASSET (err u302))  
(define-constant ERR-INVALID-LABEL (err u303)) 
(define-constant ERR-SIZE-BOUNDS-ERROR (err u304)) 
(define-constant ERR-OPERATOR-ONLY (err u307))    
(define-constant ERR-ACCESS-DENIED (err u308))  

;; ========================================
;; DATA STRUCTURE DECLARATIONS
;; ========================================

;; Activity logging system for asset operations
(define-map operation-history
  { asset-identifier: uint, sequence-number: uint }
  {
    operation-category: (string-ascii 32),
    executor: principal,
    block-timestamp: uint,
    former-state: (string-ascii 128),
    updated-state: (string-ascii 128)
  }
)

;; Sequential numbering for operation tracking
(define-data-var sequence-tracker uint u0)

;; Asset access control management system
(define-map access-control-grid
  { asset-identifier: uint, requester: principal }
  { access-granted: bool }
)

;; Global counter for registered digital assets
(define-data-var asset-inventory-count uint u0)

;; Core asset information storage vault
(define-map digital-asset-vault
  { asset-identifier: uint }
  {
    asset-label: (string-ascii 64),
    creator-principal: principal,
    file-dimensions: uint,
    creation-block: uint,
    descriptive-text: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; ========================================
;; INTERNAL VALIDATION MECHANISMS
;; ========================================

;; Boundary checking for text field lengths
(define-private (check-string-limits (input-text (string-ascii 64)) (lower-bound uint) (upper-bound uint))
  (and 
    (>= (len input-text) lower-bound)
    (<= (len input-text) upper-bound)
  )
)

;; Individual tag format verification
(define-private (verify-tag-structure (tag-content (string-ascii 32)))
  (and 
    (> (len tag-content) u0)
    (< (len tag-content) u33)
  )
)

;; Complete tag collection validation
(define-private (validate-tag-array (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter verify-tag-structure tag-collection)) (len tag-collection))
  )
)

;; Asset existence verification in registry
(define-private (asset-exists-check (asset-identifier uint))
  (is-some (map-get? digital-asset-vault { asset-identifier: asset-identifier }))
)

;; Creator identity verification
(define-private (confirm-asset-creator (asset-identifier uint) (creator-principal principal))
  (match (map-get? digital-asset-vault { asset-identifier: asset-identifier })
    asset-data (is-eq (get creator-principal asset-data) creator-principal)
    false
  )
)

;; File size extraction utility
(define-private (get-asset-filesize (asset-identifier uint))
  (default-to u0 
    (get file-dimensions 
      (map-get? digital-asset-vault { asset-identifier: asset-identifier })
    )
  )
)

;; Asset counter increment mechanism
(define-private (increment-asset-counter)
  (let ((current-total (var-get asset-inventory-count)))
    (var-set asset-inventory-count (+ current-total u1))
    (ok current-total)
  )
)

;; ========================================
;; EXTERNAL INTERFACE FUNCTIONS
;; ========================================

;; Asset registration endpoint for new entries
(define-public (create-digital-asset (asset-label (string-ascii 64)) (file-dimensions uint) (descriptive-text (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-asset-id (+ (var-get asset-inventory-count) u1))
    )
    ;; Input parameter validation sequence
    (asserts! (and (> (len asset-label) u0) (< (len asset-label) u65)) ERR-INVALID-LABEL)
    (asserts! (and (> file-dimensions u0) (< file-dimensions u1000000000)) ERR-SIZE-BOUNDS-ERROR)
    (asserts! (and (> (len descriptive-text) u0) (< (len descriptive-text) u129)) ERR-INVALID-LABEL)
    (asserts! (validate-tag-array classification-tags) ERR-INVALID-LABEL)

    ;; Asset data insertion into registry
    (map-insert digital-asset-vault
      { asset-identifier: next-asset-id }
      {
        asset-label: asset-label,
        creator-principal: tx-sender,
        file-dimensions: file-dimensions,
        creation-block: block-height,
        descriptive-text: descriptive-text,
        classification-tags: classification-tags
      }
    )

    ;; Creator permission initialization
    (map-insert access-control-grid
      { asset-identifier: next-asset-id, requester: tx-sender }
      { access-granted: true }
    )

    ;; Inventory counter update and return
    (var-set asset-inventory-count next-asset-id)
    (ok next-asset-id)
  )
)

;; Asset metadata retrieval function
(define-public (retrieve-asset-details (asset-identifier uint))
  (let
    (
      (asset-data (unwrap! (map-get? digital-asset-vault { asset-identifier: asset-identifier }) ERR-ASSET-NOT-FOUND))
    )
    (ok (get descriptive-text asset-data))
  )
)

;; Permission status verification system
(define-public (check-access-status (asset-identifier uint) (requester principal))
  (let
    (
      (access-record (map-get? access-control-grid { asset-identifier: asset-identifier, requester: requester }))
    )
    (ok (is-some access-record))
  )
)

;; Tag quantity calculation for assets
(define-public (calculate-tag-count (asset-identifier uint))
  (let
    (
      (asset-data (unwrap! (map-get? digital-asset-vault { asset-identifier: asset-identifier }) ERR-ASSET-NOT-FOUND))
    )
    (ok (len (get classification-tags asset-data)))
  )
)

;; Label format validation utility
(define-public (verify-label-format (asset-label (string-ascii 64)))
  (ok (and (> (len asset-label) u0) (<= (len asset-label) u64)))
)

;; Asset metadata modification system
(define-public (update-asset-information (asset-identifier uint) (new-label (string-ascii 64)) (new-dimensions uint) (new-description (string-ascii 128)) (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (current-asset (unwrap! (map-get? digital-asset-vault { asset-identifier: asset-identifier }) ERR-ASSET-NOT-FOUND))
    )
    ;; Security and validation checks
    (asserts! (asset-exists-check asset-identifier) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator-principal current-asset) tx-sender) ERR-ACCESS-VIOLATION)
    (asserts! (and (> (len new-label) u0) (< (len new-label) u65)) ERR-INVALID-LABEL)
    (asserts! (and (> new-dimensions u0) (< new-dimensions u1000000000)) ERR-SIZE-BOUNDS-ERROR)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERR-INVALID-LABEL)
    (asserts! (validate-tag-array new-tags) ERR-INVALID-LABEL)

    ;; Registry update with merged data
    (map-set digital-asset-vault
      { asset-identifier: asset-identifier }
      (merge current-asset { 
        asset-label: new-label, 
        file-dimensions: new-dimensions, 
        descriptive-text: new-description, 
        classification-tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Asset removal from registry system
(define-public (delete-digital-asset (asset-identifier uint))
  (let
    (
      (target-asset (unwrap! (map-get? digital-asset-vault { asset-identifier: asset-identifier }) ERR-ASSET-NOT-FOUND))
    )
    ;; Authorization verification
    (asserts! (asset-exists-check asset-identifier) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator-principal target-asset) tx-sender) ERR-ACCESS-VIOLATION)

    ;; Registry entry deletion
    (map-delete digital-asset-vault { asset-identifier: asset-identifier })
    (ok true)
  )
)

;; Ownership transfer mechanism
(define-public (reassign-asset-ownership (asset-identifier uint) (recipient-principal principal))
  (let
    (
      (current-asset (unwrap! (map-get? digital-asset-vault { asset-identifier: asset-identifier }) ERR-ASSET-NOT-FOUND))
    )
    ;; Security validation protocol
    (asserts! (asset-exists-check asset-identifier) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator-principal current-asset) tx-sender) ERR-ACCESS-VIOLATION)

    ;; Ownership record update
    (map-set digital-asset-vault
      { asset-identifier: asset-identifier }
      (merge current-asset { creator-principal: recipient-principal })
    )
    (ok true)
  )
)

;; Comprehensive authenticity verification protocol
(define-public (authenticate-asset-integrity (asset-identifier uint) (expected-creator principal) (expected-filesize uint))
  (let
    (
      (asset-record (unwrap! (map-get? digital-asset-vault { asset-identifier: asset-identifier }) ERR-ASSET-NOT-FOUND))
      (verified-creator (get creator-principal asset-record))
      (verified-filesize (get file-dimensions asset-record))
      (asset-creation-block (get creation-block asset-record))
      (has-access (is-some (map-get? access-control-grid { asset-identifier: asset-identifier, requester: tx-sender })))
    )
    ;; Multi-layer validation system
    (asserts! (asset-exists-check asset-identifier) ERR-ASSET-NOT-FOUND)
    (asserts! (or has-access (is-eq tx-sender verified-creator)) ERR-ACCESS-DENIED)
    (asserts! (is-eq verified-creator expected-creator) ERR-ACCESS-VIOLATION)
    (asserts! (is-eq verified-filesize expected-filesize) ERR-SIZE-BOUNDS-ERROR)
    (asserts! (> asset-creation-block u0) ERR-ASSET-NOT-FOUND)

    ;; Authentication result with blockchain proof
    (ok {
      verified: true,
      creation-block: asset-creation-block,
      current-block: block-height,
      age-in-blocks: (- block-height asset-creation-block)
    })
  )
)

;; Single user permission granting system
(define-public (authorize-asset-access (asset-identifier uint) (target-principal principal))
  (let
    (
      (asset-record (unwrap! (map-get? digital-asset-vault { asset-identifier: asset-identifier }) ERR-ASSET-NOT-FOUND))
      (current-permission (map-get? access-control-grid { asset-identifier: asset-identifier, requester: target-principal }))
    )
    ;; Permission validation checks
    (asserts! (asset-exists-check asset-identifier) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator-principal asset-record) tx-sender) ERR-ACCESS-VIOLATION)
    (asserts! (not (is-eq target-principal tx-sender)) ERR-INVALID-TARGET)
    (asserts! (is-none current-permission) ERR-DUPLICATE-ASSET)

    ;; Access permission creation
    (map-insert access-control-grid
      { asset-identifier: asset-identifier, requester: target-principal }
      { access-granted: true }
    )
    (ok true)
  )
)

;; Bulk permission management system
(define-public (process-bulk-permissions (asset-identifier uint) (principal-list (list 20 principal)) (permission-grant bool))
  (let
    (
      (asset-record (unwrap! (map-get? digital-asset-vault { asset-identifier: asset-identifier }) ERR-ASSET-NOT-FOUND))
    )
    ;; Batch operation validation
    (asserts! (asset-exists-check asset-identifier) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator-principal asset-record) tx-sender) ERR-ACCESS-VIOLATION)
    (asserts! (> (len principal-list) u0) ERR-INVALID-TARGET)
    (asserts! (<= (len principal-list) u20) ERR-INVALID-TARGET)

    ;; Individual permission processing
    (fold handle-permission-update principal-list { asset-identifier: asset-identifier, permission-grant: permission-grant, processed-count: u0 })
    (ok true)
  )
)

;; Permission update processor for bulk operations
(define-private (handle-permission-update (target-principal principal) (operation-context { asset-identifier: uint, permission-grant: bool, processed-count: uint }))
  (let
    (
      (asset-id (get asset-identifier operation-context))
      (grant-permission (get permission-grant operation-context))
    )
    (if grant-permission
      ;; Permission granting branch
      (begin
        (map-set access-control-grid
          { asset-identifier: asset-id, requester: target-principal }
          { access-granted: true }
        )
        (merge operation-context { processed-count: (+ (get processed-count operation-context) u1) })
      )
      ;; Permission revocation branch
      (begin
        (map-delete access-control-grid { asset-identifier: asset-id, requester: target-principal })
        (merge operation-context { processed-count: (+ (get processed-count operation-context) u1) })
      )
    )
  )
)

;; Activity logging system for asset operations
(define-public (log-asset-activity (asset-identifier uint) (operation-type (string-ascii 32)) (prior-value (string-ascii 128)) (current-value (string-ascii 128)))
  (let
    (
      (asset-record (unwrap! (map-get? digital-asset-vault { asset-identifier: asset-identifier }) ERR-ASSET-NOT-FOUND))
      (next-sequence (+ (var-get sequence-tracker) u1))
      (creator-match (is-eq tx-sender (get creator-principal asset-record)))
      (admin-privileges (is-eq tx-sender REGISTRY-MASTER))
    )
    ;; Activity logging validation
    (asserts! (asset-exists-check asset-identifier) ERR-ASSET-NOT-FOUND)
    (asserts! (or creator-match admin-privileges) ERR-ACCESS-VIOLATION)
    (asserts! (and (> (len operation-type) u0) (<= (len operation-type) u32)) ERR-INVALID-LABEL)
    (asserts! (<= (len prior-value) u128) ERR-INVALID-LABEL)
    (asserts! (<= (len current-value) u128) ERR-INVALID-LABEL)

    ;; Activity record creation
    (map-insert operation-history
      { asset-identifier: asset-identifier, sequence-number: next-sequence }
      {
        operation-category: operation-type,
        executor: tx-sender,
        block-timestamp: block-height,
        former-state: prior-value,
        updated-state: current-value
      }
    )

    ;; Sequence counter advancement
    (var-set sequence-tracker next-sequence)
    (ok next-sequence)
  )
)

;; Activity record retrieval by sequence identifier
(define-read-only (fetch-activity-record (asset-identifier uint) (sequence-number uint))
  (map-get? operation-history { asset-identifier: asset-identifier, sequence-number: sequence-number })
)

