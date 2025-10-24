;; testament-shepherd-vault - Will and guidance preservation

;; ========================================
;; STATE VARIABLES
;; ========================================
(define-data-var record-identifier-index uint u0)

;; ========================================
;; DATA MAPS
;; ========================================

;; Chronicle item storage system
(define-map chronicle-records
  { record-id: uint }
  {
    record-label: (string-ascii 64),
    steward: principal,
    metric-value: uint,
    block-registered: uint,
    location-tag: (string-ascii 32),
    metadata-notes: (string-ascii 128),
    descriptor-list: (list 10 (string-ascii 32))
  }
)

;; ========================================
;; ERROR CODE DEFINITIONS
;; ========================================
(define-constant ERR_RECORD_NONEXISTENT (err u301))
(define-constant ERR_RECORD_EXISTS (err u302))
(define-constant ERR_LABEL_INVALID (err u303))
(define-constant ERR_METRIC_RANGE (err u304))
(define-constant ERR_UNAUTHORIZED (err u305))
(define-constant ERR_LOCATION_INVALID (err u306))
(define-constant ERR_UNAVAILABLE (err u307))
(define-constant ERR_VIEW_BLOCKED (err u308))
(define-constant ERR_TOKEN_INVALID (err u309))
(define-constant ERR_ADDRESS_INVALID (err u310))
(define-constant ERR_BOOKMARK_EXISTS (err u311))
(define-constant ERR_BOOKMARK_NONE (err u312))

;; ========================================
;; ADMINISTRATIVE CONSTANTS
;; ========================================
(define-constant CONTRACT_DEPLOYER tx-sender)

;; Steward preference tracking
(define-map preference-bookmarks
  { steward: principal, record-id: uint }
  {
    bookmark-block: uint,
    bookmark-updated: uint
  }
)

;; Access control mapping
(define-map view-permissions
  { record-id: uint, viewer: principal }
  { 
    can-view: bool,
    granted-by: principal,
    granted-block: uint
  }
)

;; ========================================
;; PRIVATE VALIDATION HELPERS
;; ========================================

;; Validate that metric value is within acceptable range
(define-private (is-metric-valid (value uint))
  (and (> value u0) (< value u1000000000))
)

;; Check if record identifier exists
(define-private (record-exists (id uint))
  (is-some (map-get? chronicle-records { record-id: id }))
)

;; Verify caller is steward of record
(define-private (is-record-steward (id uint) (caller principal))
  (match (map-get? chronicle-records { record-id: id })
    entry (is-eq (get steward entry) caller)
    false
  )
)

;; Check if principal address is valid
(define-private (is-valid-address (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

;; Check if viewer has access to record
(define-private (has-view-access (id uint) (viewer principal))
  (match (map-get? view-permissions { record-id: id, viewer: viewer })
    permission (get can-view permission)
    false
  )
)

;; Check if record is bookmarked
(define-private (is-bookmarked (id uint) (steward principal))
  (is-some (map-get? preference-bookmarks { steward: steward, record-id: id }))
)

;; Get metric value from record
(define-private (get-record-metric (id uint))
  (default-to u0 
    (get metric-value 
      (map-get? chronicle-records { record-id: id })
    )
  )
)

;; ========================================
;; DESCRIPTOR VALIDATION
;; ========================================

;; Check single descriptor validity
(define-private (is-descriptor-valid (desc (string-ascii 32)))
  (and 
    (> (len desc) u0)
    (< (len desc) u33)
  )
)

;; Validate entire descriptor list
(define-private (validate-descriptors (desc-list (list 10 (string-ascii 32))))
  (and
    (> (len desc-list) u0)
    (<= (len desc-list) u10)
    (is-eq (len (filter is-descriptor-valid desc-list)) (len desc-list))
  )
)

;; ========================================
;; PUBLIC CHRONICLE FUNCTIONS
;; ========================================

;; Create new chronicle record
(define-public (create-chronicle-record (label (string-ascii 64)) (metric uint) (location (string-ascii 32)) 
                                       (notes (string-ascii 128)) (descriptors (list 10 (string-ascii 32))))
  (let
    (
      (new-id (+ (var-get record-identifier-index) u1))
    )
    (asserts! (> (len label) u0) ERR_LABEL_INVALID)
    (asserts! (< (len label) u65) ERR_LABEL_INVALID)
    (asserts! (is-metric-valid metric) ERR_METRIC_RANGE)
    (asserts! (> (len location) u0) ERR_LOCATION_INVALID)
    (asserts! (< (len location) u33) ERR_LOCATION_INVALID)
    (asserts! (> (len notes) u0) ERR_LABEL_INVALID)
    (asserts! (< (len notes) u129) ERR_LABEL_INVALID)
    (asserts! (validate-descriptors descriptors) ERR_LABEL_INVALID)

    (map-insert chronicle-records
      { record-id: new-id }
      {
        record-label: label,
        steward: tx-sender,
        metric-value: metric,
        block-registered: block-height,
        location-tag: location,
        metadata-notes: notes,
        descriptor-list: descriptors
      }
    )

    (map-insert view-permissions
      { record-id: new-id, viewer: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-block: block-height
      }
    )

    (var-set record-identifier-index new-id)
    (ok new-id)
  )
)

;; ========================================
;; RECORD MODIFICATION FUNCTIONS
;; ========================================

;; Update existing chronicle record
(define-public (update-chronicle-record (id uint) (label (string-ascii 64)) (metric uint) 
                                       (location (string-ascii 32)) (notes (string-ascii 128)) 
                                       (descriptors (list 10 (string-ascii 32))))
  (let
    (
      (current-record (unwrap! (map-get? chronicle-records { record-id: id }) ERR_RECORD_NONEXISTENT))
    )
    (asserts! (record-exists id) ERR_RECORD_NONEXISTENT)
    (asserts! (is-eq (get steward current-record) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> (len label) u0) ERR_LABEL_INVALID)
    (asserts! (< (len label) u65) ERR_LABEL_INVALID)
    (asserts! (is-metric-valid metric) ERR_METRIC_RANGE)
    (asserts! (> (len location) u0) ERR_LOCATION_INVALID)
    (asserts! (< (len location) u33) ERR_LOCATION_INVALID)
    (asserts! (> (len notes) u0) ERR_LABEL_INVALID)
    (asserts! (< (len notes) u129) ERR_LABEL_INVALID)
    (asserts! (validate-descriptors descriptors) ERR_LABEL_INVALID)

    (map-set chronicle-records
      { record-id: id }
      (merge current-record { 
        record-label: label, 
        metric-value: metric, 
        location-tag: location, 
        metadata-notes: notes, 
        descriptor-list: descriptors 
      })
    )
    (ok true)
  )
)

;; ========================================
;; STEWARDSHIP TRANSFER FUNCTIONS
;; ========================================

;; Transfer stewardship to new principal
(define-public (transfer-stewardship (id uint) (new-steward principal))
  (let
    (
      (current-record (unwrap! (map-get? chronicle-records { record-id: id }) ERR_RECORD_NONEXISTENT))
    )
    (asserts! (record-exists id) ERR_RECORD_NONEXISTENT)
    (asserts! (is-record-steward id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq new-steward tx-sender)) ERR_TOKEN_INVALID)
    (asserts! (is-valid-address new-steward) ERR_ADDRESS_INVALID)

    (map-set chronicle-records
      { record-id: id }
      (merge current-record { steward: new-steward })
    )

    (map-set view-permissions
      { record-id: id, viewer: new-steward }
      {
        can-view: true,
        granted-by: tx-sender,
        granted-block: block-height
      }
    )
    (ok true)
  )
)

;; Administrative stewardship override
(define-public (admin-stewardship-override (id uint) (new-steward principal) (justification (string-ascii 64)))
  (let
    (
      (current-record (unwrap! (map-get? chronicle-records { record-id: id }) ERR_RECORD_NONEXISTENT))
    )
    (asserts! (is-eq tx-sender CONTRACT_DEPLOYER) ERR_UNAUTHORIZED)
    (asserts! (record-exists id) ERR_RECORD_NONEXISTENT)
    (asserts! (is-valid-address new-steward) ERR_ADDRESS_INVALID)
    (asserts! (> (len justification) u0) ERR_LABEL_INVALID)
    (asserts! (< (len justification) u65) ERR_LABEL_INVALID)
    (asserts! (not (is-eq new-steward (get steward current-record))) ERR_TOKEN_INVALID)

    (map-set chronicle-records
      { record-id: id }
      (merge current-record { steward: new-steward })
    )

    (map-set view-permissions
      { record-id: id, viewer: new-steward }
      {
        can-view: true,
        granted-by: CONTRACT_DEPLOYER,
        granted-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; ACCESS PERMISSION FUNCTIONS
;; ========================================

;; Grant view access to principal
(define-public (grant-view-access (id uint) (viewer principal))
  (let
    (
      (current-record (unwrap! (map-get? chronicle-records { record-id: id }) ERR_RECORD_NONEXISTENT))
    )
    (asserts! (record-exists id) ERR_RECORD_NONEXISTENT)
    (asserts! (is-record-steward id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq viewer tx-sender)) ERR_TOKEN_INVALID)

    (map-set view-permissions
      { record-id: id, viewer: viewer }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-block: block-height
      }
    )
    (ok true)
  )
)

;; Revoke view access from principal
(define-public (revoke-view-access (id uint) (viewer principal))
  (let
    (
      (current-record (unwrap! (map-get? chronicle-records { record-id: id }) ERR_RECORD_NONEXISTENT))
      (permission (unwrap! (map-get? view-permissions { record-id: id, viewer: viewer }) ERR_UNAUTHORIZED))
    )
    (asserts! (record-exists id) ERR_RECORD_NONEXISTENT)
    (asserts! (is-record-steward id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq viewer tx-sender)) ERR_TOKEN_INVALID)

    (map-delete view-permissions { record-id: id, viewer: viewer })

    (if (is-bookmarked id viewer)
      (map-delete preference-bookmarks { steward: viewer, record-id: id })
      true
    )
    (ok true)
  )
)

;; ========================================
;; BOOKMARK MANAGEMENT FUNCTIONS
;; ========================================

;; Add record to bookmark list
(define-public (add-bookmark (id uint))
  (let
    (
      (current-record (unwrap! (map-get? chronicle-records { record-id: id }) ERR_RECORD_NONEXISTENT))
    )
    (asserts! (record-exists id) ERR_RECORD_NONEXISTENT)
    (asserts! (has-view-access id tx-sender) ERR_VIEW_BLOCKED)
    (asserts! (not (is-bookmarked id tx-sender)) ERR_BOOKMARK_EXISTS)

    (map-insert preference-bookmarks
      { steward: tx-sender, record-id: id }
      {
        bookmark-block: block-height,
        bookmark-updated: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; SECURITY VERIFICATION FUNCTIONS
;; ========================================

;; Multi-factor verification protocol
(define-public (verify-secure-operation (id uint) (token uint) (operation (string-ascii 32)))
  (let
    (
      (current-record (unwrap! (map-get? chronicle-records { record-id: id }) ERR_RECORD_NONEXISTENT))
      (permission (unwrap! (map-get? view-permissions { record-id: id, viewer: tx-sender }) ERR_VIEW_BLOCKED))
      (hash-value (+ id block-height (get metric-value current-record)))
    )
    (asserts! (record-exists id) ERR_RECORD_NONEXISTENT)
    (asserts! (has-view-access id tx-sender) ERR_VIEW_BLOCKED)
    (asserts! (> (len operation) u0) ERR_LABEL_INVALID)
    (asserts! (< (len operation) u33) ERR_LABEL_INVALID)
    (asserts! (> token u0) ERR_TOKEN_INVALID)

    (asserts! (is-eq (mod hash-value u1000) (mod token u1000)) ERR_TOKEN_INVALID)

    (map-set view-permissions
      { record-id: id, viewer: tx-sender }
      (merge permission { granted-block: block-height })
    )

    (ok hash-value)
  )
)

;; Generate audit trail entry
(define-public (create-audit-trail (id uint) (action (string-ascii 32)) (metadata (string-ascii 96)))
  (let
    (
      (current-record (unwrap! (map-get? chronicle-records { record-id: id }) ERR_RECORD_NONEXISTENT))
    )
    (asserts! (record-exists id) ERR_RECORD_NONEXISTENT)
    (asserts! (has-view-access id tx-sender) ERR_VIEW_BLOCKED)
    (asserts! (> (len action) u0) ERR_LABEL_INVALID)
    (asserts! (< (len action) u33) ERR_LABEL_INVALID)
    (asserts! (> (len metadata) u0) ERR_LABEL_INVALID)
    (asserts! (< (len metadata) u97) ERR_LABEL_INVALID)

    (map-set view-permissions
      { record-id: id, viewer: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-block: block-height
      }
    )

    (ok block-height)
  )
)

;; Validate record integrity
(define-public (validate-record-integrity (id uint))
  (let
    (
      (current-record (unwrap! (map-get? chronicle-records { record-id: id }) ERR_RECORD_NONEXISTENT))
      (steward-permission (map-get? view-permissions { record-id: id, viewer: (get steward current-record) }))
    )
    (asserts! (record-exists id) ERR_RECORD_NONEXISTENT)
    (asserts! (is-record-steward id tx-sender) ERR_UNAUTHORIZED)

    (asserts! (is-some steward-permission) ERR_VIEW_BLOCKED)
    (asserts! (and (> (len (get record-label current-record)) u0) (< (len (get record-label current-record)) u65)) ERR_LABEL_INVALID)
    (asserts! (is-metric-valid (get metric-value current-record)) ERR_METRIC_RANGE)
    (asserts! (and (> (len (get location-tag current-record)) u0) (< (len (get location-tag current-record)) u33)) ERR_LOCATION_INVALID)
    (asserts! (and (> (len (get metadata-notes current-record)) u0) (< (len (get metadata-notes current-record)) u129)) ERR_LABEL_INVALID)
    (asserts! (validate-descriptors (get descriptor-list current-record)) ERR_LABEL_INVALID)

    (ok true)
  )
)

