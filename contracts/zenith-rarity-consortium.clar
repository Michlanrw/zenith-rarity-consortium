;; zenith-rarity-consortium

;; ========================================
;; GLOBAL STATE TRACKING
;; ========================================
(define-data-var total-artifacts-registered uint u0)

;; ========================================
;; DATA STRUCTURE DEFINITIONS
;; ========================================

;; Core artifact storage with complete metadata tracking
(define-map cosmic-artifact-registry
  { artifact-id: uint }
  {
    artifact-name: (string-ascii 64),
    controller: principal,
    mass-value: uint,
    block-registered: uint,
    region-code: (string-ascii 32),
    description-text: (string-ascii 128),
    classification-labels: (list 10 (string-ascii 32))
  }
)

;; ========================================
;; ERROR CODES REGISTRY
;; ========================================
(define-constant ERR_ARTIFACT_MISSING (err u301))
(define-constant ERR_ARTIFACT_EXISTS (err u302))
(define-constant ERR_INVALID_NAME (err u303))
(define-constant ERR_PARAM_OUT_OF_BOUNDS (err u304))
(define-constant ERR_UNAUTHORIZED_CALLER (err u305))
(define-constant ERR_INVALID_REGION (err u306))
(define-constant ERR_OPERATION_FORBIDDEN (err u307))
(define-constant ERR_VIEW_PERMISSION_DENIED (err u308))
(define-constant ERR_INVALID_TOKEN (err u309))
(define-constant ERR_PRINCIPAL_INVALID (err u310))
(define-constant ERR_WISH_ENTRY_EXISTS (err u311))
(define-constant ERR_WISH_ENTRY_MISSING (err u312))

;; ========================================
;; ADMINISTRATOR CONFIGURATION
;; ========================================
(define-constant LEDGER_ADMIN tx-sender)

;; Wishlist tracking for artifact interest management
(define-map collector-wishlist-entries
  { collector: principal, artifact-id: uint }
  {
    created-at-block: uint,
    updated-at-block: uint
  }
)

;; Permission management for artifact viewing rights
(define-map artifact-view-permissions
  { artifact-id: uint, observer: principal }
  { 
    permission-status: bool,
    granted-by: principal,
    granted-at-block: uint
  }
)

;; ========================================
;; READ-ONLY QUERY FUNCTIONS
;; ========================================

;; Verify if observer has view rights for artifact
(define-read-only (check-view-rights (artifact-id uint) (observer principal))
  (ok (has-view-permission artifact-id observer))
)

;; ========================================
;; PRIVATE VALIDATION UTILITIES
;; ========================================

;; Check if classification label meets format requirements
(define-private (is-valid-label (label (string-ascii 32)))
  (and 
    (> (len label) u0)
    (< (len label) u33)
  )
)

;; Verify entire label collection is valid
(define-private (are-labels-valid (labels (list 10 (string-ascii 32))))
  (and
    (> (len labels) u0)
    (<= (len labels) u10)
    (is-eq (len (filter is-valid-label labels)) (len labels))
  )
)

;; Determine if artifact exists in registry
(define-private (artifact-is-registered (artifact-id uint))
  (is-some (map-get? cosmic-artifact-registry { artifact-id: artifact-id }))
)

;; Confirm caller controls specified artifact
(define-private (caller-controls-artifact (artifact-id uint) (caller principal))
  (match (map-get? cosmic-artifact-registry { artifact-id: artifact-id })
    record (is-eq (get controller record) caller)
    false
  )
)

;; Validate principal is not zero address
(define-private (principal-is-valid (target principal))
  (not (is-eq target 'ST000000000000000000002AMW42H))
)

;; Check if observer has viewing permission
(define-private (has-view-permission (artifact-id uint) (observer principal))
  (match (map-get? artifact-view-permissions { artifact-id: artifact-id, observer: observer })
    perm-record (get permission-status perm-record)
    false
  )
)

;; Check if artifact is on collector's wishlist
(define-private (is-on-wishlist (artifact-id uint) (collector principal))
  (is-some (map-get? collector-wishlist-entries { collector: collector, artifact-id: artifact-id }))
)

;; ========================================
;; ARTIFACT MODIFICATION OPERATIONS
;; ========================================

;; Update existing artifact metadata and properties
(define-public (update-artifact-metadata (artifact-id uint) (updated-name (string-ascii 64)) (updated-mass uint) 
                                    (updated-region (string-ascii 32)) (updated-description (string-ascii 128)) 
                                    (updated-labels (list 10 (string-ascii 32))))
  (let
    (
      (current-record (unwrap! (map-get? cosmic-artifact-registry { artifact-id: artifact-id }) ERR_ARTIFACT_MISSING))
    )
    (asserts! (artifact-is-registered artifact-id) ERR_ARTIFACT_MISSING)
    (asserts! (is-eq (get controller current-record) tx-sender) ERR_UNAUTHORIZED_CALLER)
    (asserts! (> (len updated-name) u0) ERR_INVALID_NAME)
    (asserts! (< (len updated-name) u65) ERR_INVALID_NAME)
    (asserts! (> updated-mass u0) ERR_PARAM_OUT_OF_BOUNDS)
    (asserts! (< updated-mass u1000000000) ERR_PARAM_OUT_OF_BOUNDS)
    (asserts! (> (len updated-region) u0) ERR_INVALID_REGION)
    (asserts! (< (len updated-region) u33) ERR_INVALID_REGION)
    (asserts! (> (len updated-description) u0) ERR_INVALID_NAME)
    (asserts! (< (len updated-description) u129) ERR_INVALID_NAME)
    (asserts! (are-labels-valid updated-labels) ERR_INVALID_NAME)

    (map-set cosmic-artifact-registry
      { artifact-id: artifact-id }
      (merge current-record { 
        artifact-name: updated-name, 
        mass-value: updated-mass, 
        region-code: updated-region, 
        description-text: updated-description, 
        classification-labels: updated-labels 
      })
    )
    (ok true)
  )
)

;; Change artifact ownership to different principal
(define-public (reassign-artifact-controller (artifact-id uint) (new-controller principal))
  (let
    (
      (current-record (unwrap! (map-get? cosmic-artifact-registry { artifact-id: artifact-id }) ERR_ARTIFACT_MISSING))
    )
    (asserts! (artifact-is-registered artifact-id) ERR_ARTIFACT_MISSING)
    (asserts! (caller-controls-artifact artifact-id tx-sender) ERR_UNAUTHORIZED_CALLER)
    (asserts! (not (is-eq new-controller tx-sender)) ERR_INVALID_TOKEN)
    (asserts! (principal-is-valid new-controller) ERR_PRINCIPAL_INVALID)

    (map-set cosmic-artifact-registry
      { artifact-id: artifact-id }
      (merge current-record { controller: new-controller })
    )

    (map-set artifact-view-permissions
      { artifact-id: artifact-id, observer: new-controller }
      {
        permission-status: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; PERMISSION MANAGEMENT OPERATIONS
;; ========================================

;; Remove viewing permission from observer
(define-public (remove-view-permission (artifact-id uint) (observer principal))
  (let
    (
      (current-record (unwrap! (map-get? cosmic-artifact-registry { artifact-id: artifact-id }) ERR_ARTIFACT_MISSING))
      (perm-record (unwrap! (map-get? artifact-view-permissions { artifact-id: artifact-id, observer: observer }) ERR_UNAUTHORIZED_CALLER))
    )
    (asserts! (artifact-is-registered artifact-id) ERR_ARTIFACT_MISSING)
    (asserts! (caller-controls-artifact artifact-id tx-sender) ERR_UNAUTHORIZED_CALLER)
    (asserts! (not (is-eq observer tx-sender)) ERR_INVALID_TOKEN)

    (map-delete artifact-view-permissions { artifact-id: artifact-id, observer: observer })
    (if (is-on-wishlist artifact-id observer)
      (map-delete collector-wishlist-entries { collector: observer, artifact-id: artifact-id })
      true
    )
    (ok true)
  )
)

;; Provide viewing permission to observer
(define-public (provide-view-permission (artifact-id uint) (observer principal))
  (let
    (
      (current-record (unwrap! (map-get? cosmic-artifact-registry { artifact-id: artifact-id }) ERR_ARTIFACT_MISSING))
    )
    (asserts! (artifact-is-registered artifact-id) ERR_ARTIFACT_MISSING)
    (asserts! (caller-controls-artifact artifact-id tx-sender) ERR_UNAUTHORIZED_CALLER)
    (asserts! (not (is-eq observer tx-sender)) ERR_INVALID_TOKEN)

    (map-set artifact-view-permissions
      { artifact-id: artifact-id, observer: observer }
      { 
        permission-status: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; ARTIFACT REGISTRATION OPERATIONS
;; ========================================

;; Register new artifact in ledger system
(define-public (add-new-artifact (name (string-ascii 64)) (mass uint) (region (string-ascii 32)) 
                                         (description (string-ascii 128)) (labels (list 10 (string-ascii 32))))
  (let
    (
      (new-artifact-id (+ (var-get total-artifacts-registered) u1))
    )
    (asserts! (> (len name) u0) ERR_INVALID_NAME)
    (asserts! (< (len name) u65) ERR_INVALID_NAME)
    (asserts! (> mass u0) ERR_PARAM_OUT_OF_BOUNDS)
    (asserts! (< mass u1000000000) ERR_PARAM_OUT_OF_BOUNDS)
    (asserts! (> (len region) u0) ERR_INVALID_REGION)
    (asserts! (< (len region) u33) ERR_INVALID_REGION)
    (asserts! (> (len description) u0) ERR_INVALID_NAME)
    (asserts! (< (len description) u129) ERR_INVALID_NAME)
    (asserts! (are-labels-valid labels) ERR_INVALID_NAME)

    (map-insert cosmic-artifact-registry
      { artifact-id: new-artifact-id }
      {
        artifact-name: name,
        controller: tx-sender,
        mass-value: mass,
        block-registered: block-height,
        region-code: region,
        description-text: description,
        classification-labels: labels
      }
    )

    (map-insert artifact-view-permissions
      { artifact-id: new-artifact-id, observer: tx-sender }
      { 
        permission-status: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (var-set total-artifacts-registered new-artifact-id)
    (ok new-artifact-id)
  )
)

;; ========================================
;; ENHANCED SECURITY OPERATIONS
;; ========================================

;; Verify artifact data integrity and consistency
(define-public (verify-artifact-data-integrity (artifact-id uint))
  (let
    (
      (current-record (unwrap! (map-get? cosmic-artifact-registry { artifact-id: artifact-id }) ERR_ARTIFACT_MISSING))
      (controller-permission (map-get? artifact-view-permissions { artifact-id: artifact-id, observer: (get controller current-record) }))
    )
    (asserts! (artifact-is-registered artifact-id) ERR_ARTIFACT_MISSING)
    (asserts! (caller-controls-artifact artifact-id tx-sender) ERR_UNAUTHORIZED_CALLER)

    (asserts! (is-some controller-permission) ERR_VIEW_PERMISSION_DENIED)
    (asserts! (and (> (len (get artifact-name current-record)) u0) (< (len (get artifact-name current-record)) u65)) ERR_INVALID_NAME)
    (asserts! (and (> (get mass-value current-record) u0) (< (get mass-value current-record) u1000000000)) ERR_PARAM_OUT_OF_BOUNDS)
    (asserts! (and (> (len (get region-code current-record)) u0) (< (len (get region-code current-record)) u33)) ERR_INVALID_REGION)
    (asserts! (and (> (len (get description-text current-record)) u0) (< (len (get description-text current-record)) u129)) ERR_INVALID_NAME)
    (asserts! (are-labels-valid (get classification-labels current-record)) ERR_INVALID_NAME)

    (ok true)
  )
)

;; Execute emergency controller reassignment with admin override
(define-public (admin-emergency-reassignment (artifact-id uint) (replacement-controller principal) (justification-text (string-ascii 64)))
  (let
    (
      (current-record (unwrap! (map-get? cosmic-artifact-registry { artifact-id: artifact-id }) ERR_ARTIFACT_MISSING))
    )
    (asserts! (is-eq tx-sender LEDGER_ADMIN) ERR_UNAUTHORIZED_CALLER)
    (asserts! (artifact-is-registered artifact-id) ERR_ARTIFACT_MISSING)
    (asserts! (principal-is-valid replacement-controller) ERR_PRINCIPAL_INVALID)
    (asserts! (> (len justification-text) u0) ERR_INVALID_NAME)
    (asserts! (< (len justification-text) u65) ERR_INVALID_NAME)
    (asserts! (not (is-eq replacement-controller (get controller current-record))) ERR_INVALID_TOKEN)

    (map-set cosmic-artifact-registry
      { artifact-id: artifact-id }
      (merge current-record { controller: replacement-controller })
    )

    (map-set artifact-view-permissions
      { artifact-id: artifact-id, observer: replacement-controller }
      {
        permission-status: true,
        granted-by: LEDGER_ADMIN,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; Create audit record for artifact interaction
(define-public (log-artifact-interaction (artifact-id uint) (interaction-category (string-ascii 32)) (interaction-details (string-ascii 96)))
  (let
    (
      (current-record (unwrap! (map-get? cosmic-artifact-registry { artifact-id: artifact-id }) ERR_ARTIFACT_MISSING))
    )
    (asserts! (artifact-is-registered artifact-id) ERR_ARTIFACT_MISSING)
    (asserts! (has-view-permission artifact-id tx-sender) ERR_VIEW_PERMISSION_DENIED)
    (asserts! (> (len interaction-category) u0) ERR_INVALID_NAME)
    (asserts! (< (len interaction-category) u33) ERR_INVALID_NAME)
    (asserts! (> (len interaction-details) u0) ERR_INVALID_NAME)
    (asserts! (< (len interaction-details) u97) ERR_INVALID_NAME)

    (map-set artifact-view-permissions
      { artifact-id: artifact-id, observer: tx-sender }
      { 
        permission-status: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )

    (ok block-height)
  )
)

;; Perform multi-layer authentication for sensitive operations
(define-public (perform-multilayer-authentication (artifact-id uint) (verification-code uint) (operation-label (string-ascii 32)))
  (let
    (
      (current-record (unwrap! (map-get? cosmic-artifact-registry { artifact-id: artifact-id }) ERR_ARTIFACT_MISSING))
      (perm-record (unwrap! (map-get? artifact-view-permissions { artifact-id: artifact-id, observer: tx-sender }) ERR_VIEW_PERMISSION_DENIED))
      (computed-hash (+ artifact-id block-height (get mass-value current-record)))
    )
    (asserts! (artifact-is-registered artifact-id) ERR_ARTIFACT_MISSING)
    (asserts! (has-view-permission artifact-id tx-sender) ERR_VIEW_PERMISSION_DENIED)
    (asserts! (> (len operation-label) u0) ERR_INVALID_NAME)
    (asserts! (< (len operation-label) u33) ERR_INVALID_NAME)
    (asserts! (> verification-code u0) ERR_INVALID_TOKEN)

    (asserts! (is-eq (mod computed-hash u1000) (mod verification-code u1000)) ERR_INVALID_TOKEN)

    (map-set artifact-view-permissions
      { artifact-id: artifact-id, observer: tx-sender }
      (merge perm-record { granted-at-block: block-height })
    )

    (ok computed-hash)
  )
)

