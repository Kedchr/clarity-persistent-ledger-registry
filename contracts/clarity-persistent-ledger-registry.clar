;; persistent-ledger-registry


;; ========================================
;; ERROR CODES
;; ========================================
(define-constant ERROR_RECORD_NOT_FOUND (err u401))
(define-constant ERROR_RECORD_ALREADY_EXISTS (err u402)) 
(define-constant ERROR_LABEL_INVALID (err u403))
(define-constant ERROR_AMOUNT_INVALID (err u404))
(define-constant ERROR_UNAUTHORIZED_SENDER (err u405))
(define-constant ERROR_TYPE_INVALID (err u406))
(define-constant ERROR_ACTION_NOT_PERMITTED (err u407))
(define-constant ERROR_PERMISSION_DENIED (err u408))
(define-constant ERROR_VALIDATION_FAILED (err u409))
(define-constant ERROR_PRINCIPAL_INVALID (err u410))
(define-constant ERROR_MONITOR_ACTIVE (err u411))
(define-constant ERROR_MONITOR_INACTIVE (err u412))


;; ========================================
;; CORE DEFINITIONS
;; ========================================
(define-constant CONTRACT_ADMINISTRATOR tx-sender)

;; ========================================
;; DATA MAPS
;; ========================================

(define-map ledger-record-registry
  { record-id: uint }
  {
    label: (string-ascii 64),
    proprietor: principal,
    amount: uint,
    inception-block: uint,
    record-type: (string-ascii 32),
    metadata: (string-ascii 128),
    attributes: (list 10 (string-ascii 32))
  }
)

(define-map permission-registry-matrix
  { record-id: uint, participant: principal }
  { 
    permission-granted: bool,
    granted-by: principal,
    grant-block: uint
  }
)

(define-map monitoring-registry-map
  { monitor: principal, record-id: uint }
  {
    monitoring-started: uint,
    monitoring-updated: uint
  }
)

;; ========================================
;; GLOBAL VARIABLES
;; ========================================
(define-data-var record-identifier-counter uint u0)

;; ========================================
;; MONITORING CONTROL FUNCTIONS
;; ========================================

(define-public (activate-record-monitoring (record-id uint))
  (let
    (
      (record-data (unwrap! (map-get? ledger-record-registry { record-id: record-id }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (record-exists-check record-id) ERROR_RECORD_NOT_FOUND)
    (asserts! (has-valid-permission record-id tx-sender) ERROR_PERMISSION_DENIED)
    (asserts! (not (is-monitoring-active record-id tx-sender)) ERROR_MONITOR_ACTIVE)

    (map-insert monitoring-registry-map
      { monitor: tx-sender, record-id: record-id }
      {
        monitoring-started: block-height,
        monitoring-updated: block-height
      }
    )
    (ok true)
  )
)

(define-public (deactivate-record-monitoring (record-id uint))
  (let
    (
      (record-data (unwrap! (map-get? ledger-record-registry { record-id: record-id }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (record-exists-check record-id) ERROR_RECORD_NOT_FOUND)
    (asserts! (is-monitoring-active record-id tx-sender) ERROR_MONITOR_INACTIVE)

    (map-delete monitoring-registry-map { monitor: tx-sender, record-id: record-id })
    (ok true)
  )
)

;; ========================================
;; ADVANCED VALIDATION OPERATIONS
;; ========================================

(define-public (execute-cryptographic-check (record-id uint) (check-code uint) (operation-descriptor (string-ascii 32)))
  (let
    (
      (record-data (unwrap! (map-get? ledger-record-registry { record-id: record-id }) ERROR_RECORD_NOT_FOUND))
      (permission-data (unwrap! (map-get? permission-registry-matrix { record-id: record-id, participant: tx-sender }) ERROR_PERMISSION_DENIED))
      (hash-result (+ record-id block-height (get amount record-data)))
    )
    (asserts! (record-exists-check record-id) ERROR_RECORD_NOT_FOUND)
    (asserts! (has-valid-permission record-id tx-sender) ERROR_PERMISSION_DENIED)
    (asserts! (> (len operation-descriptor) u0) ERROR_LABEL_INVALID)
    (asserts! (< (len operation-descriptor) u33) ERROR_LABEL_INVALID)
    (asserts! (> check-code u0) ERROR_VALIDATION_FAILED)

    (asserts! (is-eq (mod hash-result u1000) (mod check-code u1000)) ERROR_VALIDATION_FAILED)

    (map-set permission-registry-matrix
      { record-id: record-id, participant: tx-sender }
      (merge permission-data { grant-block: block-height })
    )

    (ok hash-result)
  )
)

(define-public (record-interaction-event (record-id uint) (interaction-type (string-ascii 32)) (interaction-details (string-ascii 96)))
  (let
    (
      (record-data (unwrap! (map-get? ledger-record-registry { record-id: record-id }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (record-exists-check record-id) ERROR_RECORD_NOT_FOUND)
    (asserts! (has-valid-permission record-id tx-sender) ERROR_PERMISSION_DENIED)
    (asserts! (> (len interaction-type) u0) ERROR_LABEL_INVALID)
    (asserts! (< (len interaction-type) u33) ERROR_LABEL_INVALID)
    (asserts! (> (len interaction-details) u0) ERROR_LABEL_INVALID)
    (asserts! (< (len interaction-details) u97) ERROR_LABEL_INVALID)

    (map-set permission-registry-matrix
      { record-id: record-id, participant: tx-sender }
      { 
        permission-granted: true,
        granted-by: tx-sender,
        grant-block: block-height
      }
    )

    (ok block-height)
  )
)

;; ========================================
;; READ-ONLY QUERY FUNCTIONS
;; ========================================

(define-read-only (query-monitoring-state (record-id uint))
  (ok (is-monitoring-active record-id tx-sender))
)

(define-read-only (query-permission-state (record-id uint) (participant principal))
  (ok (has-valid-permission record-id participant))
)

;; ========================================
;; INTERNAL VALIDATION FUNCTIONS
;; ========================================

(define-private (record-exists-check (record-id uint))
  (is-some (map-get? ledger-record-registry { record-id: record-id }))
)

(define-private (verify-proprietor (record-id uint) (sender principal))
  (match (map-get? ledger-record-registry { record-id: record-id })
    record-data (is-eq (get proprietor record-data) sender)
    false
  )
)

(define-private (validate-principal-address (sender principal))
  (not (is-eq sender 'ST000000000000000000002AMW42H))
)

(define-private (has-valid-permission (record-id uint) (participant principal))
  (match (map-get? permission-registry-matrix { record-id: record-id, participant: participant })
    permission-data (get permission-granted permission-data)
    false
  )
)

(define-private (is-monitoring-active (record-id uint) (monitor principal))
  (is-some (map-get? monitoring-registry-map { monitor: monitor, record-id: record-id }))
)

;; ========================================
;; ATTRIBUTE VALIDATION UTILITIES
;; ========================================

(define-private (validate-individual-attribute (attribute (string-ascii 32)))
  (and 
    (> (len attribute) u0)
    (< (len attribute) u33)
  )
)

(define-private (validate-attribute-collection (attributes (list 10 (string-ascii 32))))
  (and
    (> (len attributes) u0)
    (<= (len attributes) u10)
    (is-eq (len (filter validate-individual-attribute attributes)) (len attributes))
  )
)

;; ========================================
;; RECORD CREATION FUNCTION
;; ========================================

(define-public (register-new-ledger-record (label (string-ascii 64)) (amount uint) (record-type (string-ascii 32)) 
                                      (metadata (string-ascii 128)) (attributes (list 10 (string-ascii 32))))
  (let
    (
      (next-record-id (+ (var-get record-identifier-counter) u1))
    )
    (asserts! (> (len label) u0) ERROR_LABEL_INVALID)
    (asserts! (< (len label) u65) ERROR_LABEL_INVALID)
    (asserts! (> amount u0) ERROR_AMOUNT_INVALID)
    (asserts! (< amount u1000000000) ERROR_AMOUNT_INVALID)
    (asserts! (> (len record-type) u0) ERROR_TYPE_INVALID)
    (asserts! (< (len record-type) u33) ERROR_TYPE_INVALID)
    (asserts! (> (len metadata) u0) ERROR_LABEL_INVALID)
    (asserts! (< (len metadata) u129) ERROR_LABEL_INVALID)
    (asserts! (validate-attribute-collection attributes) ERROR_LABEL_INVALID)

    (map-insert ledger-record-registry
      { record-id: next-record-id }
      {
        label: label,
        proprietor: tx-sender,
        amount: amount,
        inception-block: block-height,
        record-type: record-type,
        metadata: metadata,
        attributes: attributes
      }
    )

    (map-insert permission-registry-matrix
      { record-id: next-record-id, participant: tx-sender }
      { 
        permission-granted: true,
        granted-by: tx-sender,
        grant-block: block-height
      }
    )
    (var-set record-identifier-counter next-record-id)
    (ok next-record-id)
  )
)

;; ========================================
;; PERMISSION MANAGEMENT FUNCTIONS
;; ========================================

(define-public (grant-participant-permission (record-id uint) (participant principal))
  (let
    (
      (record-data (unwrap! (map-get? ledger-record-registry { record-id: record-id }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (record-exists-check record-id) ERROR_RECORD_NOT_FOUND)
    (asserts! (verify-proprietor record-id tx-sender) ERROR_UNAUTHORIZED_SENDER)
    (asserts! (not (is-eq participant tx-sender)) ERROR_VALIDATION_FAILED)

    (map-set permission-registry-matrix
      { record-id: record-id, participant: participant }
      { 
        permission-granted: true,
        granted-by: tx-sender,
        grant-block: block-height
      }
    )
    (ok true)
  )
)

(define-public (revoke-participant-permission (record-id uint) (participant principal))
  (let
    (
      (record-data (unwrap! (map-get? ledger-record-registry { record-id: record-id }) ERROR_RECORD_NOT_FOUND))
      (permission-data (unwrap! (map-get? permission-registry-matrix { record-id: record-id, participant: participant }) ERROR_UNAUTHORIZED_SENDER))
    )
    (asserts! (record-exists-check record-id) ERROR_RECORD_NOT_FOUND)
    (asserts! (verify-proprietor record-id tx-sender) ERROR_UNAUTHORIZED_SENDER)
    (asserts! (not (is-eq participant tx-sender)) ERROR_VALIDATION_FAILED)

    (map-delete permission-registry-matrix { record-id: record-id, participant: participant })
    (if (is-monitoring-active record-id participant)
      (map-delete monitoring-registry-map { monitor: participant, record-id: record-id })
      true
    )
    (ok true)
  )
)

;; ========================================
;; RECORD UPDATE FUNCTION
;; ========================================

(define-public (modify-ledger-record (record-id uint) (updated-label (string-ascii 64)) (updated-amount uint) 
                                           (updated-type (string-ascii 32)) (updated-metadata (string-ascii 128)) 
                                           (updated-attributes (list 10 (string-ascii 32))))
  (let
    (
      (record-data (unwrap! (map-get? ledger-record-registry { record-id: record-id }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (record-exists-check record-id) ERROR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get proprietor record-data) tx-sender) ERROR_UNAUTHORIZED_SENDER)
    (asserts! (> (len updated-label) u0) ERROR_LABEL_INVALID)
    (asserts! (< (len updated-label) u65) ERROR_LABEL_INVALID)
    (asserts! (> updated-amount u0) ERROR_AMOUNT_INVALID)
    (asserts! (< updated-amount u1000000000) ERROR_AMOUNT_INVALID)
    (asserts! (> (len updated-type) u0) ERROR_TYPE_INVALID)
    (asserts! (< (len updated-type) u33) ERROR_TYPE_INVALID)
    (asserts! (> (len updated-metadata) u0) ERROR_LABEL_INVALID)
    (asserts! (< (len updated-metadata) u129) ERROR_LABEL_INVALID)
    (asserts! (validate-attribute-collection updated-attributes) ERROR_LABEL_INVALID)

    (map-set ledger-record-registry
      { record-id: record-id }
      (merge record-data { 
        label: updated-label, 
        amount: updated-amount, 
        record-type: updated-type, 
        metadata: updated-metadata, 
        attributes: updated-attributes 
      })
    )
    (ok true)
  )
)

;; ========================================
;; RECORD DELETION FUNCTION
;; ========================================

(define-public (delete-ledger-record (record-id uint))
  (let
    (
      (record-data (unwrap! (map-get? ledger-record-registry { record-id: record-id }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (record-exists-check record-id) ERROR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get proprietor record-data) tx-sender) ERROR_UNAUTHORIZED_SENDER)

    (map-delete ledger-record-registry { record-id: record-id })
    (ok true)
  )
)

;; ========================================
;; OWNERSHIP TRANSFER FUNCTION
;; ========================================

(define-public (reassign-record-proprietor (record-id uint) (incoming-proprietor principal))
  (let
    (
      (record-data (unwrap! (map-get? ledger-record-registry { record-id: record-id }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (record-exists-check record-id) ERROR_RECORD_NOT_FOUND)
    (asserts! (verify-proprietor record-id tx-sender) ERROR_UNAUTHORIZED_SENDER)
    (asserts! (not (is-eq incoming-proprietor tx-sender)) ERROR_VALIDATION_FAILED)
    (asserts! (validate-principal-address incoming-proprietor) ERROR_PRINCIPAL_INVALID)

    (map-set ledger-record-registry
      { record-id: record-id }
      (merge record-data { proprietor: incoming-proprietor })
    )

    (map-set permission-registry-matrix
      { record-id: record-id, participant: incoming-proprietor }
      {
        permission-granted: true,
        granted-by: tx-sender,
        grant-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; INTEGRITY CHECK FUNCTION
;; ========================================

(define-public (verify-record-consistency (record-id uint))
  (let
    (
      (record-data (unwrap! (map-get? ledger-record-registry { record-id: record-id }) ERROR_RECORD_NOT_FOUND))
      (proprietor-permission (map-get? permission-registry-matrix { record-id: record-id, participant: (get proprietor record-data) }))
    )
    (asserts! (record-exists-check record-id) ERROR_RECORD_NOT_FOUND)
    (asserts! (verify-proprietor record-id tx-sender) ERROR_UNAUTHORIZED_SENDER)

    (asserts! (is-some proprietor-permission) ERROR_PERMISSION_DENIED)
    (asserts! (and (> (len (get label record-data)) u0) (< (len (get label record-data)) u65)) ERROR_LABEL_INVALID)
    (asserts! (and (> (get amount record-data) u0) (< (get amount record-data) u1000000000)) ERROR_AMOUNT_INVALID)
    (asserts! (and (> (len (get record-type record-data)) u0) (< (len (get record-type record-data)) u33)) ERROR_TYPE_INVALID)
    (asserts! (and (> (len (get metadata record-data)) u0) (< (len (get metadata record-data)) u129)) ERROR_LABEL_INVALID)
    (asserts! (validate-attribute-collection (get attributes record-data)) ERROR_LABEL_INVALID)

    (ok true)
  )
)

;; ========================================
;; ADMINISTRATIVE OVERRIDE FUNCTION
;; ========================================

(define-public (administrator-force-transfer (record-id uint) (incoming-proprietor principal) (reason (string-ascii 64)))
  (let
    (
      (record-data (unwrap! (map-get? ledger-record-registry { record-id: record-id }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT_ADMINISTRATOR) ERROR_UNAUTHORIZED_SENDER)
    (asserts! (record-exists-check record-id) ERROR_RECORD_NOT_FOUND)
    (asserts! (validate-principal-address incoming-proprietor) ERROR_PRINCIPAL_INVALID)
    (asserts! (> (len reason) u0) ERROR_LABEL_INVALID)
    (asserts! (< (len reason) u65) ERROR_LABEL_INVALID)
    (asserts! (not (is-eq incoming-proprietor (get proprietor record-data))) ERROR_VALIDATION_FAILED)

    (map-set ledger-record-registry
      { record-id: record-id }
      (merge record-data { proprietor: incoming-proprietor })
    )

    (map-set permission-registry-matrix
      { record-id: record-id, participant: incoming-proprietor }
      {
        permission-granted: true,
        granted-by: CONTRACT_ADMINISTRATOR,
        grant-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; BULK PERMISSION RESET FUNCTION
;; ========================================

(define-public (reset-all-permissions (record-id uint))
  (let
    (
      (record-data (unwrap! (map-get? ledger-record-registry { record-id: record-id }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (record-exists-check record-id) ERROR_RECORD_NOT_FOUND)
    (asserts! (verify-proprietor record-id tx-sender) ERROR_UNAUTHORIZED_SENDER)

    (map-set permission-registry-matrix
      { record-id: record-id, participant: tx-sender }
      { 
        permission-granted: true,
        granted-by: tx-sender,
        grant-block: block-height
      }
    )
    (ok true)
  )
)

