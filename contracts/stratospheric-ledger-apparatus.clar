;; stratospheric-ledger-apparatus
;; ========================================
;; SYSTEM RESPONSE CODES
;; ========================================
(define-constant ERR_RECORD_ABSENT (err u301))
(define-constant ERR_RECORD_COLLISION (err u302))
(define-constant ERR_INVALID_KEY (err u303))
(define-constant ERR_VALUE_BOUNDARY_VIOLATION (err u304))
(define-constant ERR_FORBIDDEN_ACTION (err u305))
(define-constant ERR_SOURCE_DATA_CORRUPT (err u306))
(define-constant ERR_OPERATION_BLOCKED (err u307))
(define-constant ERR_ENTRY_LOCKED (err u308))
(define-constant ERR_AUTH_TOKEN_INVALID (err u309))
(define-constant ERR_IDENTITY_CHECK_FAILED (err u310))
(define-constant ERR_MONITOR_LIST_DUPLICATE (err u311))
(define-constant ERR_MONITOR_LIST_ABSENT (err u312))

;; ========================================
;; CENTRAL AUTHORITY PRINCIPAL
;; ========================================
(define-constant ROOT_AUTHORITY tx-sender)

;; ========================================
;; GLOBAL STATE VARIABLES
;; ========================================
(define-data-var total-entries-logged uint u0)

;; ========================================
;; DATA STRUCTURE DEFINITIONS
;; ========================================

(define-map cosmic-artifact-repository
  { artifact-key: uint }
  {
    artifact-label: (string-ascii 64),
    custodian-identity: principal,
    mass-value-grams: uint,
    genesis-block: uint,
    source-coordinates: (string-ascii 32),
    notation-string: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

(define-map custodian-watchlist-records
  { custodian-identity: principal, artifact-key: uint }
  {
    watch-initiated-height: uint,
    watch-updated-height: uint
  }
)

(define-map artifact-permission-ledger
  { artifact-key: uint, requester-identity: principal }
  {
    permission-status: bool,
    authorized-by-identity: principal,
    authorization-height: uint
  }
)

;; ========================================
;; UTILITY VALIDATION FUNCTIONS
;; ========================================

(define-private (is-artifact-registered? (artifact-id uint))
  (is-some (map-get? cosmic-artifact-repository { artifact-key: artifact-id }))
)

(define-private (is-custodian-authorized? (artifact-id uint) (identity-check principal))
  (match (map-get? cosmic-artifact-repository { artifact-key: artifact-id })
    entry-data (is-eq (get custodian-identity entry-data) identity-check)
    false
  )
)

(define-private (is-valid-principal? (principal-check principal))
  (not (is-eq principal-check 'ST000000000000000000002AMW42H))
)

(define-private (has-entry-permission? (artifact-id uint) (identity-check principal))
  (match (map-get? artifact-permission-ledger { artifact-key: artifact-id, requester-identity: identity-check })
    permission-data (get permission-status permission-data)
    false
  )
)

(define-private (is-on-watchlist? (artifact-id uint) (identity-check principal))
  (is-some (map-get? custodian-watchlist-records { custodian-identity: identity-check, artifact-key: artifact-id }))
)

(define-private (get-artifact-mass (artifact-id uint))
  (default-to u0 
    (get mass-value-grams 
      (map-get? cosmic-artifact-repository { artifact-key: artifact-id })
    )
  )
)

;; ========================================
;; TAG VALIDATION SUBSYSTEM
;; ========================================

(define-private (is-tag-valid (tag-input (string-ascii 32)))
  (and 
    (> (len tag-input) u0)
    (< (len tag-input) u33)
  )
)

(define-private (are-all-tags-valid (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter is-tag-valid tag-collection)) (len tag-collection))
  )
)

;; ========================================
;; READ-ONLY QUERY FUNCTIONS
;; ========================================

(define-read-only (check-watchlist-status (artifact-id uint))
  (ok (is-on-watchlist? artifact-id tx-sender))
)

(define-read-only (check-permission-status (artifact-id uint) (identity-query principal))
  (ok (has-entry-permission? artifact-id identity-query))
)

;; ========================================
;; WATCHLIST OPERATIONS
;; ========================================

(define-public (append-to-watchlist (artifact-id uint))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifact-repository { artifact-key: artifact-id }) ERR_RECORD_ABSENT))
    )
    (asserts! (is-artifact-registered? artifact-id) ERR_RECORD_ABSENT)
    (asserts! (has-entry-permission? artifact-id tx-sender) ERR_ENTRY_LOCKED)
    (asserts! (not (is-on-watchlist? artifact-id tx-sender)) ERR_MONITOR_LIST_DUPLICATE)

    (map-insert custodian-watchlist-records
      { custodian-identity: tx-sender, artifact-key: artifact-id }
      {
        watch-initiated-height: block-height,
        watch-updated-height: block-height
      }
    )
    (ok true)
  )
)

(define-public (remove-from-watchlist (artifact-id uint))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifact-repository { artifact-key: artifact-id }) ERR_RECORD_ABSENT))
    )
    (asserts! (is-artifact-registered? artifact-id) ERR_RECORD_ABSENT)
    (asserts! (is-on-watchlist? artifact-id tx-sender) ERR_MONITOR_LIST_ABSENT)

    (map-delete custodian-watchlist-records { custodian-identity: tx-sender, artifact-key: artifact-id })
    (ok true)
  )
)

;; ========================================
;; PERMISSION MANAGEMENT OPERATIONS
;; ========================================

(define-public (authorize-access (artifact-id uint) (grantee-identity principal))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifact-repository { artifact-key: artifact-id }) ERR_RECORD_ABSENT))
    )
    (asserts! (is-artifact-registered? artifact-id) ERR_RECORD_ABSENT)
    (asserts! (is-custodian-authorized? artifact-id tx-sender) ERR_FORBIDDEN_ACTION)
    (asserts! (not (is-eq grantee-identity tx-sender)) ERR_AUTH_TOKEN_INVALID)

    (map-set artifact-permission-ledger
      { artifact-key: artifact-id, requester-identity: grantee-identity }
      { 
        permission-status: true,
        authorized-by-identity: tx-sender,
        authorization-height: block-height
      }
    )
    (ok true)
  )
)

(define-public (revoke-access (artifact-id uint) (revokee-identity principal))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifact-repository { artifact-key: artifact-id }) ERR_RECORD_ABSENT))
      (permission-data (unwrap! (map-get? artifact-permission-ledger { artifact-key: artifact-id, requester-identity: revokee-identity }) ERR_FORBIDDEN_ACTION))
    )
    (asserts! (is-artifact-registered? artifact-id) ERR_RECORD_ABSENT)
    (asserts! (is-custodian-authorized? artifact-id tx-sender) ERR_FORBIDDEN_ACTION)
    (asserts! (not (is-eq revokee-identity tx-sender)) ERR_AUTH_TOKEN_INVALID)

    (map-delete artifact-permission-ledger { artifact-key: artifact-id, requester-identity: revokee-identity })

    (if (is-on-watchlist? artifact-id revokee-identity)
      (map-delete custodian-watchlist-records { custodian-identity: revokee-identity, artifact-key: artifact-id })
      true
    )
    (ok true)
  )
)

;; ========================================
;; ARTIFACT REGISTRATION SYSTEM
;; ========================================

(define-public (create-new-artifact (label-input (string-ascii 64)) (mass-input uint) (coordinates-input (string-ascii 32)) 
                                         (notation-input (string-ascii 128)) (tags-input (list 10 (string-ascii 32))))
  (let
    (
      (next-artifact-key (+ (var-get total-entries-logged) u1))
    )
    (asserts! (> (len label-input) u0) ERR_INVALID_KEY)
    (asserts! (< (len label-input) u65) ERR_INVALID_KEY)
    (asserts! (> mass-input u0) ERR_VALUE_BOUNDARY_VIOLATION)
    (asserts! (< mass-input u1000000000) ERR_VALUE_BOUNDARY_VIOLATION)
    (asserts! (> (len coordinates-input) u0) ERR_SOURCE_DATA_CORRUPT)
    (asserts! (< (len coordinates-input) u33) ERR_SOURCE_DATA_CORRUPT)
    (asserts! (> (len notation-input) u0) ERR_INVALID_KEY)
    (asserts! (< (len notation-input) u129) ERR_INVALID_KEY)
    (asserts! (are-all-tags-valid tags-input) ERR_INVALID_KEY)

    (map-insert cosmic-artifact-repository
      { artifact-key: next-artifact-key }
      {
        artifact-label: label-input,
        custodian-identity: tx-sender,
        mass-value-grams: mass-input,
        genesis-block: block-height,
        source-coordinates: coordinates-input,
        notation-string: notation-input,
        classification-tags: tags-input
      }
    )

    (map-insert artifact-permission-ledger
      { artifact-key: next-artifact-key, requester-identity: tx-sender }
      { 
        permission-status: true,
        authorized-by-identity: tx-sender,
        authorization-height: block-height
      }
    )

    (var-set total-entries-logged next-artifact-key)
    (ok next-artifact-key)
  )
)

;; ========================================
;; ARTIFACT MODIFICATION OPERATIONS
;; ========================================

(define-public (modify-artifact-data (artifact-id uint) (new-label (string-ascii 64)) (new-mass uint) 
                                        (new-coordinates (string-ascii 32)) (new-notation (string-ascii 128)) 
                                        (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifact-repository { artifact-key: artifact-id }) ERR_RECORD_ABSENT))
    )
    (asserts! (is-artifact-registered? artifact-id) ERR_RECORD_ABSENT)
    (asserts! (is-eq (get custodian-identity artifact-data) tx-sender) ERR_FORBIDDEN_ACTION)
    (asserts! (> (len new-label) u0) ERR_INVALID_KEY)
    (asserts! (< (len new-label) u65) ERR_INVALID_KEY)
    (asserts! (> new-mass u0) ERR_VALUE_BOUNDARY_VIOLATION)
    (asserts! (< new-mass u1000000000) ERR_VALUE_BOUNDARY_VIOLATION)
    (asserts! (> (len new-coordinates) u0) ERR_SOURCE_DATA_CORRUPT)
    (asserts! (< (len new-coordinates) u33) ERR_SOURCE_DATA_CORRUPT)
    (asserts! (> (len new-notation) u0) ERR_INVALID_KEY)
    (asserts! (< (len new-notation) u129) ERR_INVALID_KEY)
    (asserts! (are-all-tags-valid new-tags) ERR_INVALID_KEY)

    (map-set cosmic-artifact-repository
      { artifact-key: artifact-id }
      (merge artifact-data { 
        artifact-label: new-label, 
        mass-value-grams: new-mass, 
        source-coordinates: new-coordinates, 
        notation-string: new-notation, 
        classification-tags: new-tags 
      })
    )
    (ok true)
  )
)

(define-public (transfer-custodianship (artifact-id uint) (successor-identity principal))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifact-repository { artifact-key: artifact-id }) ERR_RECORD_ABSENT))
    )
    (asserts! (is-artifact-registered? artifact-id) ERR_RECORD_ABSENT)
    (asserts! (is-custodian-authorized? artifact-id tx-sender) ERR_FORBIDDEN_ACTION)
    (asserts! (not (is-eq successor-identity tx-sender)) ERR_AUTH_TOKEN_INVALID)
    (asserts! (is-valid-principal? successor-identity) ERR_IDENTITY_CHECK_FAILED)

    (map-set cosmic-artifact-repository
      { artifact-key: artifact-id }
      (merge artifact-data { custodian-identity: successor-identity })
    )

    (map-set artifact-permission-ledger
      { artifact-key: artifact-id, requester-identity: successor-identity }
      {
        permission-status: true,
        authorized-by-identity: tx-sender,
        authorization-height: block-height
      }
    )
    (ok true)
  )
)

(define-public (purge-artifact-entry (artifact-id uint))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifact-repository { artifact-key: artifact-id }) ERR_RECORD_ABSENT))
    )
    (asserts! (is-artifact-registered? artifact-id) ERR_RECORD_ABSENT)
    (asserts! (is-eq (get custodian-identity artifact-data) tx-sender) ERR_FORBIDDEN_ACTION)

    (map-delete cosmic-artifact-repository { artifact-key: artifact-id })
    (ok true)
  )
)

;; ========================================
;; ADVANCED VERIFICATION PROTOCOLS
;; ========================================

(define-public (perform-integrity-validation (artifact-id uint))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifact-repository { artifact-key: artifact-id }) ERR_RECORD_ABSENT))
      (custodian-permission (map-get? artifact-permission-ledger { artifact-key: artifact-id, requester-identity: (get custodian-identity artifact-data) }))
    )
    (asserts! (is-artifact-registered? artifact-id) ERR_RECORD_ABSENT)
    (asserts! (is-custodian-authorized? artifact-id tx-sender) ERR_FORBIDDEN_ACTION)

    (asserts! (is-some custodian-permission) ERR_ENTRY_LOCKED)
    (asserts! (and (> (len (get artifact-label artifact-data)) u0) (< (len (get artifact-label artifact-data)) u65)) ERR_INVALID_KEY)
    (asserts! (and (> (get mass-value-grams artifact-data) u0) (< (get mass-value-grams artifact-data) u1000000000)) ERR_VALUE_BOUNDARY_VIOLATION)
    (asserts! (and (> (len (get source-coordinates artifact-data)) u0) (< (len (get source-coordinates artifact-data)) u33)) ERR_SOURCE_DATA_CORRUPT)
    (asserts! (and (> (len (get notation-string artifact-data)) u0) (< (len (get notation-string artifact-data)) u129)) ERR_INVALID_KEY)
    (asserts! (are-all-tags-valid (get classification-tags artifact-data)) ERR_INVALID_KEY)

    (ok true)
  )
)

(define-public (log-interaction-event (artifact-id uint) (event-category (string-ascii 32)) (event-description (string-ascii 96)))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifact-repository { artifact-key: artifact-id }) ERR_RECORD_ABSENT))
    )
    (asserts! (is-artifact-registered? artifact-id) ERR_RECORD_ABSENT)
    (asserts! (has-entry-permission? artifact-id tx-sender) ERR_ENTRY_LOCKED)
    (asserts! (> (len event-category) u0) ERR_INVALID_KEY)
    (asserts! (< (len event-category) u33) ERR_INVALID_KEY)
    (asserts! (> (len event-description) u0) ERR_INVALID_KEY)
    (asserts! (< (len event-description) u97) ERR_INVALID_KEY)

    (map-set artifact-permission-ledger
      { artifact-key: artifact-id, requester-identity: tx-sender }
      { 
        permission-status: true,
        authorized-by-identity: tx-sender,
        authorization-height: block-height
      }
    )

    (ok block-height)
  )
)

(define-public (execute-cryptographic-check (artifact-id uint) (verification-code uint) (operation-type (string-ascii 32)))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifact-repository { artifact-key: artifact-id }) ERR_RECORD_ABSENT))
      (permission-data (unwrap! (map-get? artifact-permission-ledger { artifact-key: artifact-id, requester-identity: tx-sender }) ERR_ENTRY_LOCKED))
      (computed-hash (+ artifact-id block-height (get mass-value-grams artifact-data)))
    )
    (asserts! (is-artifact-registered? artifact-id) ERR_RECORD_ABSENT)
    (asserts! (has-entry-permission? artifact-id tx-sender) ERR_ENTRY_LOCKED)
    (asserts! (> (len operation-type) u0) ERR_INVALID_KEY)
    (asserts! (< (len operation-type) u33) ERR_INVALID_KEY)
    (asserts! (> verification-code u0) ERR_AUTH_TOKEN_INVALID)

    (asserts! (is-eq (mod computed-hash u1000) (mod verification-code u1000)) ERR_AUTH_TOKEN_INVALID)

    (map-set artifact-permission-ledger
      { artifact-key: artifact-id, requester-identity: tx-sender }
      (merge permission-data { authorization-height: block-height })
    )

    (ok computed-hash)
  )
)

;; ========================================
;; ADMINISTRATIVE OVERRIDE FUNCTIONS
;; ========================================

(define-public (admin-force-transfer (artifact-id uint) (emergency-custodian principal) (justification-note (string-ascii 64)))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifact-repository { artifact-key: artifact-id }) ERR_RECORD_ABSENT))
    )
    (asserts! (is-eq tx-sender ROOT_AUTHORITY) ERR_FORBIDDEN_ACTION)
    (asserts! (is-artifact-registered? artifact-id) ERR_RECORD_ABSENT)
    (asserts! (is-valid-principal? emergency-custodian) ERR_IDENTITY_CHECK_FAILED)
    (asserts! (> (len justification-note) u0) ERR_INVALID_KEY)
    (asserts! (< (len justification-note) u65) ERR_INVALID_KEY)
    (asserts! (not (is-eq emergency-custodian (get custodian-identity artifact-data))) ERR_AUTH_TOKEN_INVALID)

    (map-set cosmic-artifact-repository
      { artifact-key: artifact-id }
      (merge artifact-data { custodian-identity: emergency-custodian })
    )

    (map-set artifact-permission-ledger
      { artifact-key: artifact-id, requester-identity: emergency-custodian }
      {
        permission-status: true,
        authorized-by-identity: ROOT_AUTHORITY,
        authorization-height: block-height
      }
    )
    (ok true)
  )
)

(define-public (admin-revoke-all-permissions (artifact-id uint))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifact-repository { artifact-key: artifact-id }) ERR_RECORD_ABSENT))
    )
    (asserts! (is-artifact-registered? artifact-id) ERR_RECORD_ABSENT)
    (asserts! (is-custodian-authorized? artifact-id tx-sender) ERR_FORBIDDEN_ACTION)

    (map-set artifact-permission-ledger
      { artifact-key: artifact-id, requester-identity: tx-sender }
      { 
        permission-status: true,
        authorized-by-identity: tx-sender,
        authorization-height: block-height
      }
    )
    (ok true)
  )
)


