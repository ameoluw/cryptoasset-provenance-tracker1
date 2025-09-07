;; cryptoasset-provenance-tracker

;; -----------------------------
;; Core Configuration Parameters
;; -----------------------------

;; Establish contract deployer as system controller
(define-constant SYSTEM-CONTROLLER tx-sender)

;; System Response Codes
(define-constant ERR-ASSET-NOT-FOUND (err u301))
(define-constant ERR-DUPLICATE-ASSET-ID (err u302))  
(define-constant ERR-CONTROLLER-ACCESS-ONLY (err u307))
(define-constant ERR-INSUFFICIENT-PERMISSIONS (err u308))
(define-constant ERR-TITLE-FORMAT-VIOLATION (err u303))
(define-constant ERR-SIZE-PARAMETER-INVALID (err u304))
(define-constant ERR-AUTHORIZATION-DENIED (err u305))
(define-constant ERR-DESTINATION-INVALID (err u306))

;; -----------------------------
;; Storage Architecture
;; -----------------------------

;; Global asset counter tracking
(define-data-var total-assets-registered uint u0)

;; Core asset registry database
(define-map asset-registry
  { asset-id: uint }
  {
    asset-title: (string-ascii 64),
    current-holder: principal,
    size-metrics: uint,
    creation-height: uint,
    descriptive-text: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control matrix
(define-map access-control-matrix
  { asset-id: uint, authorized-party: principal }
  { permission-active: bool }
)

;; -----------------------------
;; Internal Validation Logic
;; -----------------------------

;; Check asset existence in registry
(define-private (asset-record-exists? (asset-id uint))
  (is-some (map-get? asset-registry { asset-id: asset-id }))
)

;; Confirm ownership authorization
(define-private (confirm-asset-ownership? (asset-id uint) (claimant principal))
  (match (map-get? asset-registry { asset-id: asset-id })
    asset-record (is-eq (get current-holder asset-record) claimant)
    false
  )
)

;; Increment asset counter and return previous value
(define-private (advance-asset-counter)
  (let ((previous-count (var-get total-assets-registered)))
    (var-set total-assets-registered (+ previous-count u1))
    (ok previous-count)
  )
)

;; Extract size specification from asset record
(define-private (get-asset-size-specification (asset-id uint))
  (default-to u0 
    (get size-metrics 
      (map-get? asset-registry { asset-id: asset-id })
    )
  )
)

;; Validate classification tag structure
(define-private (validate-tag-structure? (tag-value (string-ascii 32)))
  (and 
    (> (len tag-value) u0)
    (< (len tag-value) u33)
  )
)

;; Comprehensive tag collection validation
(define-private (validate-tag-collection-integrity? (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter validate-tag-structure? tag-collection)) (len tag-collection))
  )
)

;; String length constraint verification
(define-private (verify-string-constraints (input-string (string-ascii 64)) (min-chars uint) (max-chars uint))
  (and 
    (>= (len input-string) min-chars)
    (<= (len input-string) max-chars)
  )
)

;; -----------------------------
;; External Interface Methods
;; -----------------------------

;; Asset title format compliance check
(define-public (check-title-compliance (asset-title (string-ascii 64)))
  (ok (and (> (len asset-title) u0) (<= (len asset-title) u64)))
)

;; Access permission verification service
(define-public (check-access-authorization (asset-id uint) (requesting-party principal))
  (let
    (
      (access-record (map-get? access-control-matrix { asset-id: asset-id, authorized-party: requesting-party }))
    )
    (ok (is-some access-record))
  )
)

;; Classification tag counting utility
(define-public (enumerate-asset-classifications (asset-id uint))
  (let
    (
      (asset-record (unwrap! (map-get? asset-registry { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (len (get classification-tags asset-record)))
  )
)

;; Asset description retrieval service
(define-public (fetch-asset-description (asset-id uint))
  (let
    (
      (asset-record (unwrap! (map-get? asset-registry { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (get descriptive-text asset-record))
  )
)

;; Asset registration workflow
(define-public (create-asset-record (asset-title (string-ascii 64)) (size-metrics uint) (descriptive-text (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-asset-id (+ (var-get total-assets-registered) u1))
    )
    ;; Pre-registration validation suite
    (asserts! (and (> (len asset-title) u0) (< (len asset-title) u65)) ERR-TITLE-FORMAT-VIOLATION)
    (asserts! (and (> size-metrics u0) (< size-metrics u1000000000)) ERR-SIZE-PARAMETER-INVALID)
    (asserts! (and (> (len descriptive-text) u0) (< (len descriptive-text) u129)) ERR-TITLE-FORMAT-VIOLATION)
    (asserts! (validate-tag-collection-integrity? classification-tags) ERR-TITLE-FORMAT-VIOLATION)

    ;; Create new asset entry
    (map-insert asset-registry
      { asset-id: next-asset-id }
      {
        asset-title: asset-title,
        current-holder: tx-sender,
        size-metrics: size-metrics,
        creation-height: block-height,
        descriptive-text: descriptive-text,
        classification-tags: classification-tags
      }
    )

    ;; Establish initial access permissions
    (map-insert access-control-matrix
      { asset-id: next-asset-id, authorized-party: tx-sender }
      { permission-active: true }
    )

    ;; Update global counter
    (var-set total-assets-registered next-asset-id)
    (ok next-asset-id)
  )
)

;; Ownership transfer protocol
(define-public (execute-ownership-transfer (asset-id uint) (destination-holder principal))
  (let
    (
      (current-record (unwrap! (map-get? asset-registry { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-record-exists? asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get current-holder current-record) tx-sender) ERR-AUTHORIZATION-DENIED)

    ;; Execute ownership modification
    (map-set asset-registry
      { asset-id: asset-id }
      (merge current-record { current-holder: destination-holder })
    )
    (ok true)
  )
)

;; Asset removal from active registry
(define-public (remove-asset-from-registry (asset-id uint))
  (let
    (
      (target-record (unwrap! (map-get? asset-registry { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-record-exists? asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get current-holder target-record) tx-sender) ERR-AUTHORIZATION-DENIED)

    ;; Execute asset removal
    (map-delete asset-registry { asset-id: asset-id })
    (ok true)
  )
)

