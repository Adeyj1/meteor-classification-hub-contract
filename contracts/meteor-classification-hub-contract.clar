;; meteor-classification-hub

;; ========================================
;; ERROR CONSTANTS
;; ========================================

(define-constant ERR_ENTRY_NOT_LOCATED (err u401))
(define-constant ERR_ENTRY_ALREADY_EXISTS (err u402))
(define-constant ERR_TEXT_VALIDATION_FAILURE (err u403))
(define-constant ERR_METRIC_BOUNDARY_EXCEEDED (err u404))
(define-constant ERR_UNAUTHORIZED_OPERATION (err u405))
(define-constant ERR_COORDINATE_INVALID (err u406))
(define-constant ERR_OPERATION_UNAVAILABLE (err u407))
(define-constant ERR_RESTRICTED_ACCESS (err u408))
(define-constant ERR_TOKEN_VERIFICATION_FAILED (err u409))
(define-constant ERR_ADDRESS_VALIDATION_FAILED (err u410))
(define-constant ERR_BOOKMARK_DUPLICATE_ENTRY (err u411))
(define-constant ERR_BOOKMARK_NO_ENTRIES (err u412))

;; ========================================
;; STORAGE MAPS
;; ========================================

(define-map bookmark-registry
  { user-principal: principal, entry-id: uint }
  {
    timestamp-created: uint,
    timestamp-updated: uint
  }
)

(define-map catalog-primary-storage
  { entry-id: uint }
  {
    entry-title: (string-ascii 64),
    owner-principal: principal,
    mass-value: uint,
    registration-height: uint,
    location-identifier: (string-ascii 32),
    metadata-description: (string-ascii 128),
    classification-labels: (list 10 (string-ascii 32))
  }
)

(define-map permission-registry
  { entry-id: uint, accessor-principal: principal }
  { 
    permission-status: bool,
    grantor-principal: principal,
    permission-height: uint
  }
)

;; ========================================
;; DATA VARIABLES
;; ========================================

(define-data-var entry-counter uint u0)

;; ========================================
;; CONFIGURATION CONSTANTS
;; ========================================

(define-constant CONTRACT_OWNER tx-sender)

;; ========================================
;; PUBLIC FUNCTIONS - ACCESS CONTROL
;; ========================================

(define-public (grant-access-permission (entry-id uint) (accessor principal))
  (let
    (
      (entry-data (unwrap! (map-get? catalog-primary-storage { entry-id: entry-id }) ERR_ENTRY_NOT_LOCATED))
    )
    (asserts! (check-entry-exists entry-id) ERR_ENTRY_NOT_LOCATED)

    (asserts! (verify-ownership entry-id tx-sender) ERR_UNAUTHORIZED_OPERATION)

    (asserts! (not (is-eq accessor tx-sender)) ERR_TOKEN_VERIFICATION_FAILED)

    (map-set permission-registry
      { entry-id: entry-id, accessor-principal: accessor }
      { 
        permission-status: true,
        grantor-principal: tx-sender,
        permission-height: block-height
      }
    )
    (ok true)
  )
)

(define-public (remove-access-permission (entry-id uint) (accessor principal))
  (let
    (
      (entry-data (unwrap! (map-get? catalog-primary-storage { entry-id: entry-id }) ERR_ENTRY_NOT_LOCATED))
      (perm-data (unwrap! (map-get? permission-registry { entry-id: entry-id, accessor-principal: accessor }) ERR_UNAUTHORIZED_OPERATION))
    )
    (asserts! (check-entry-exists entry-id) ERR_ENTRY_NOT_LOCATED)

    (asserts! (verify-ownership entry-id tx-sender) ERR_UNAUTHORIZED_OPERATION)

    (asserts! (not (is-eq accessor tx-sender)) ERR_TOKEN_VERIFICATION_FAILED)

    (map-delete permission-registry { entry-id: entry-id, accessor-principal: accessor })

    (if (verify-bookmark-exists entry-id accessor)
      (map-delete bookmark-registry { user-principal: accessor, entry-id: entry-id })
      true
    )
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - OWNERSHIP TRANSFER
;; ========================================

(define-public (execute-ownership-transfer (entry-id uint) (new-owner principal))
  (let
    (
      (entry-data (unwrap! (map-get? catalog-primary-storage { entry-id: entry-id }) ERR_ENTRY_NOT_LOCATED))
    )
    (asserts! (check-entry-exists entry-id) ERR_ENTRY_NOT_LOCATED)

    (asserts! (verify-ownership entry-id tx-sender) ERR_UNAUTHORIZED_OPERATION)

    (asserts! (not (is-eq new-owner tx-sender)) ERR_TOKEN_VERIFICATION_FAILED)

    (asserts! (validate-address new-owner) ERR_ADDRESS_VALIDATION_FAILED)

    (map-set catalog-primary-storage
      { entry-id: entry-id }
      (merge entry-data { owner-principal: new-owner })
    )

    (map-set permission-registry
      { entry-id: entry-id, accessor-principal: new-owner }
      {
        permission-status: true,
        grantor-principal: tx-sender,
        permission-height: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - DATA MODIFICATION
;; ========================================

(define-public (update-entry-metadata (entry-id uint) (new-title (string-ascii 64)) (new-mass uint) 
                                       (new-location (string-ascii 32)) (new-metadata (string-ascii 128)) 
                                       (new-labels (list 10 (string-ascii 32))))
  (let
    (
      (entry-data (unwrap! (map-get? catalog-primary-storage { entry-id: entry-id }) ERR_ENTRY_NOT_LOCATED))
    )
    (asserts! (check-entry-exists entry-id) ERR_ENTRY_NOT_LOCATED)

    (asserts! (is-eq (get owner-principal entry-data) tx-sender) ERR_UNAUTHORIZED_OPERATION)

    (asserts! (> (len new-title) u0) ERR_TEXT_VALIDATION_FAILURE)
    (asserts! (< (len new-title) u65) ERR_TEXT_VALIDATION_FAILURE)

    (asserts! (> new-mass u0) ERR_METRIC_BOUNDARY_EXCEEDED)
    (asserts! (< new-mass u1000000000) ERR_METRIC_BOUNDARY_EXCEEDED)

    (asserts! (> (len new-location) u0) ERR_COORDINATE_INVALID)
    (asserts! (< (len new-location) u33) ERR_COORDINATE_INVALID)

    (asserts! (> (len new-metadata) u0) ERR_TEXT_VALIDATION_FAILURE)
    (asserts! (< (len new-metadata) u129) ERR_TEXT_VALIDATION_FAILURE)

    (asserts! (validate-label-set new-labels) ERR_TEXT_VALIDATION_FAILURE)

    (map-set catalog-primary-storage
      { entry-id: entry-id }
      (merge entry-data { 
        entry-title: new-title, 
        mass-value: new-mass, 
        location-identifier: new-location, 
        metadata-description: new-metadata, 
        classification-labels: new-labels 
      })
    )
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - ENTRY REMOVAL
;; ========================================

(define-public (delete-entry-complete (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? catalog-primary-storage { entry-id: entry-id }) ERR_ENTRY_NOT_LOCATED))
    )
    (asserts! (check-entry-exists entry-id) ERR_ENTRY_NOT_LOCATED)

    (asserts! (is-eq (get owner-principal entry-data) tx-sender) ERR_UNAUTHORIZED_OPERATION)

    (map-delete catalog-primary-storage { entry-id: entry-id })
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - SECURITY VERIFICATION
;; ========================================

(define-public (perform-security-check (entry-id uint) (verification-code uint) (operation-label (string-ascii 32)))
  (let
    (
      (entry-data (unwrap! (map-get? catalog-primary-storage { entry-id: entry-id }) ERR_ENTRY_NOT_LOCATED))
      (perm-data (unwrap! (map-get? permission-registry { entry-id: entry-id, accessor-principal: tx-sender }) ERR_RESTRICTED_ACCESS))
      (computed-hash (+ entry-id block-height (get mass-value entry-data)))
    )
    (asserts! (check-entry-exists entry-id) ERR_ENTRY_NOT_LOCATED)

    (asserts! (check-permission-granted entry-id tx-sender) ERR_RESTRICTED_ACCESS)

    (asserts! (> (len operation-label) u0) ERR_TEXT_VALIDATION_FAILURE)
    (asserts! (< (len operation-label) u33) ERR_TEXT_VALIDATION_FAILURE)

    (asserts! (> verification-code u0) ERR_TOKEN_VERIFICATION_FAILED)

    (asserts! (is-eq (mod computed-hash u1000) (mod verification-code u1000)) ERR_TOKEN_VERIFICATION_FAILED)

    (map-set permission-registry
      { entry-id: entry-id, accessor-principal: tx-sender }
      (merge perm-data { permission-height: block-height })
    )

    (ok computed-hash)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - AUDIT LOGGING
;; ========================================

(define-public (create-activity-log (entry-id uint) (activity-type (string-ascii 32)) (activity-notes (string-ascii 96)))
  (let
    (
      (entry-data (unwrap! (map-get? catalog-primary-storage { entry-id: entry-id }) ERR_ENTRY_NOT_LOCATED))
    )
    (asserts! (check-entry-exists entry-id) ERR_ENTRY_NOT_LOCATED)

    (asserts! (check-permission-granted entry-id tx-sender) ERR_RESTRICTED_ACCESS)

    (asserts! (> (len activity-type) u0) ERR_TEXT_VALIDATION_FAILURE)
    (asserts! (< (len activity-type) u33) ERR_TEXT_VALIDATION_FAILURE)

    (asserts! (> (len activity-notes) u0) ERR_TEXT_VALIDATION_FAILURE)
    (asserts! (< (len activity-notes) u97) ERR_TEXT_VALIDATION_FAILURE)

    (map-set permission-registry
      { entry-id: entry-id, accessor-principal: tx-sender }
      { 
        permission-status: true,
        grantor-principal: tx-sender,
        permission-height: block-height
      }
    )

    (ok block-height)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - INTEGRITY CHECKS
;; ========================================

(define-public (verify-entry-integrity (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? catalog-primary-storage { entry-id: entry-id }) ERR_ENTRY_NOT_LOCATED))
      (owner-perm (map-get? permission-registry { entry-id: entry-id, accessor-principal: (get owner-principal entry-data) }))
    )
    (asserts! (check-entry-exists entry-id) ERR_ENTRY_NOT_LOCATED)

    (asserts! (verify-ownership entry-id tx-sender) ERR_UNAUTHORIZED_OPERATION)

    (asserts! (is-some owner-perm) ERR_RESTRICTED_ACCESS)

    (asserts! (and (> (len (get entry-title entry-data)) u0) (< (len (get entry-title entry-data)) u65)) ERR_TEXT_VALIDATION_FAILURE)

    (asserts! (and (> (get mass-value entry-data) u0) (< (get mass-value entry-data) u1000000000)) ERR_METRIC_BOUNDARY_EXCEEDED)

    (asserts! (and (> (len (get location-identifier entry-data)) u0) (< (len (get location-identifier entry-data)) u33)) ERR_COORDINATE_INVALID)

    (asserts! (and (> (len (get metadata-description entry-data)) u0) (< (len (get metadata-description entry-data)) u129)) ERR_TEXT_VALIDATION_FAILURE)

    (asserts! (validate-label-set (get classification-labels entry-data)) ERR_TEXT_VALIDATION_FAILURE)

    (ok true)
  )
)


;; ========================================
;; VALIDATION HELPERS
;; ========================================

(define-private (check-entry-exists (entry-id uint))
  (is-some (map-get? catalog-primary-storage { entry-id: entry-id }))
)

(define-private (verify-ownership (entry-id uint) (owner principal))
  (match (map-get? catalog-primary-storage { entry-id: entry-id })
    entry-data (is-eq (get owner-principal entry-data) owner)
    false
  )
)

(define-private (validate-address (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

(define-private (check-permission-granted (entry-id uint) (accessor principal))
  (match (map-get? permission-registry { entry-id: entry-id, accessor-principal: accessor })
    perm-data (get permission-status perm-data)
    false
  )
)

(define-private (verify-bookmark-exists (entry-id uint) (user principal))
  (is-some (map-get? bookmark-registry { user-principal: user, entry-id: entry-id }))
)

(define-private (get-mass-from-storage (entry-id uint))
  (default-to u0 
    (get mass-value 
      (map-get? catalog-primary-storage { entry-id: entry-id })
    )
  )
)

(define-private (check-label-valid (label (string-ascii 32)))
  (and 
    (> (len label) u0)
    (< (len label) u33)
  )
)

(define-private (validate-label-set (labels (list 10 (string-ascii 32))))
  (and
    (> (len labels) u0)
    (<= (len labels) u10)
    (is-eq (len (filter check-label-valid labels)) (len labels))
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - ENTRY CREATION
;; ========================================

(define-public (register-new-entry (entry-title (string-ascii 64)) (mass uint) (location (string-ascii 32)) 
                                    (metadata (string-ascii 128)) (labels (list 10 (string-ascii 32))))
  (let
    (
      (new-entry-id (+ (var-get entry-counter) u1))
    )
    (asserts! (> (len entry-title) u0) ERR_TEXT_VALIDATION_FAILURE)
    (asserts! (< (len entry-title) u65) ERR_TEXT_VALIDATION_FAILURE)

    (asserts! (> mass u0) ERR_METRIC_BOUNDARY_EXCEEDED)
    (asserts! (< mass u1000000000) ERR_METRIC_BOUNDARY_EXCEEDED)

    (asserts! (> (len location) u0) ERR_COORDINATE_INVALID)
    (asserts! (< (len location) u33) ERR_COORDINATE_INVALID)

    (asserts! (> (len metadata) u0) ERR_TEXT_VALIDATION_FAILURE)
    (asserts! (< (len metadata) u129) ERR_TEXT_VALIDATION_FAILURE)

    (asserts! (validate-label-set labels) ERR_TEXT_VALIDATION_FAILURE)

    (map-insert catalog-primary-storage
      { entry-id: new-entry-id }
      {
        entry-title: entry-title,
        owner-principal: tx-sender,
        mass-value: mass,
        registration-height: block-height,
        location-identifier: location,
        metadata-description: metadata,
        classification-labels: labels
      }
    )

    (map-insert permission-registry
      { entry-id: new-entry-id, accessor-principal: tx-sender }
      { 
        permission-status: true,
        grantor-principal: tx-sender,
        permission-height: block-height
      }
    )

    (var-set entry-counter new-entry-id)
    (ok new-entry-id)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - BOOKMARK OPERATIONS
;; ========================================

(define-public (add-bookmark-entry (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? catalog-primary-storage { entry-id: entry-id }) ERR_ENTRY_NOT_LOCATED))
    )
    (asserts! (check-entry-exists entry-id) ERR_ENTRY_NOT_LOCATED)

    (asserts! (check-permission-granted entry-id tx-sender) ERR_RESTRICTED_ACCESS)

    (asserts! (not (verify-bookmark-exists entry-id tx-sender)) ERR_BOOKMARK_DUPLICATE_ENTRY)

    (map-insert bookmark-registry
      { user-principal: tx-sender, entry-id: entry-id }
      {
        timestamp-created: block-height,
        timestamp-updated: block-height
      }
    )
    (ok true)
  )
)

(define-public (delete-bookmark-entry (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? catalog-primary-storage { entry-id: entry-id }) ERR_ENTRY_NOT_LOCATED))
    )
    (asserts! (check-entry-exists entry-id) ERR_ENTRY_NOT_LOCATED)

    (asserts! (verify-bookmark-exists entry-id tx-sender) ERR_BOOKMARK_NO_ENTRIES)

    (map-delete bookmark-registry { user-principal: tx-sender, entry-id: entry-id })
    (ok true)
  )
)


;; ========================================
;; PUBLIC FUNCTIONS - ADMIN OPERATIONS
;; ========================================

(define-public (admin-force-transfer (entry-id uint) (target-owner principal) (reason-text (string-ascii 64)))
  (let
    (
      (entry-data (unwrap! (map-get? catalog-primary-storage { entry-id: entry-id }) ERR_ENTRY_NOT_LOCATED))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED_OPERATION)

    (asserts! (check-entry-exists entry-id) ERR_ENTRY_NOT_LOCATED)

    (asserts! (validate-address target-owner) ERR_ADDRESS_VALIDATION_FAILED)

    (asserts! (> (len reason-text) u0) ERR_TEXT_VALIDATION_FAILURE)
    (asserts! (< (len reason-text) u65) ERR_TEXT_VALIDATION_FAILURE)

    (asserts! (not (is-eq target-owner (get owner-principal entry-data))) ERR_TOKEN_VERIFICATION_FAILED)

    (map-set catalog-primary-storage
      { entry-id: entry-id }
      (merge entry-data { owner-principal: target-owner })
    )

    (map-set permission-registry
      { entry-id: entry-id, accessor-principal: target-owner }
      {
        permission-status: true,
        grantor-principal: CONTRACT_OWNER,
        permission-height: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - BULK OPERATIONS
;; ========================================

(define-public (reset-all-permissions (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? catalog-primary-storage { entry-id: entry-id }) ERR_ENTRY_NOT_LOCATED))
    )
    (asserts! (check-entry-exists entry-id) ERR_ENTRY_NOT_LOCATED)

    (asserts! (verify-ownership entry-id tx-sender) ERR_UNAUTHORIZED_OPERATION)

    (map-set permission-registry
      { entry-id: entry-id, accessor-principal: tx-sender }
      { 
        permission-status: true,
        grantor-principal: tx-sender,
        permission-height: block-height
      }
    )
    (ok true)
  )
)


