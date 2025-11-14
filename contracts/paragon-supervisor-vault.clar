;; paragon-supervisor-vault
;; Decentralized asset supervision and permission orchestration system
;; Features multi-tier authorization with supervisor intervention capabilities

;; Transaction result indicators
(define-constant ERR_ENTRY_NOT_FOUND (err u301))
(define-constant ERR_ENTRY_EXISTS (err u302))
(define-constant ERR_INVALID_TEXT (err u303))
(define-constant ERR_VALUE_OVERFLOW (err u304))
(define-constant ERR_UNAUTHORIZED (err u305))
(define-constant ERR_LOCATION_INVALID (err u306))
(define-constant ERR_OPERATION_STOPPED (err u307))
(define-constant ERR_NO_PERMISSION (err u308))
(define-constant ERR_VERIFICATION_FAIL (err u309))
(define-constant ERR_ADDRESS_INVALID (err u310))
(define-constant ERR_TAG_EXISTS (err u311))
(define-constant ERR_TAG_MISSING (err u312))

;; Contract deployer as supreme controller
(define-constant SUPREME_AUTHORITY tx-sender)

;; Global entry counter
(define-data-var entry-counter uint u0)

;; Primary asset registry structure
(define-map asset-ledger
  { entry-id: uint }
  {
    text-label: (string-ascii 64),
    supervisor-address: principal,
    value-amount: uint,
    creation-height: uint,
    location-data: (string-ascii 32),
    info-payload: (string-ascii 128),
    category-tags: (list 10 (string-ascii 32))
  }
)

;; Supervisor engagement tracking system
(define-map supervisor-engagement-log
  { supervisor-address: principal, entry-id: uint }
  {
    engagement-start-height: uint,
    engagement-update-height: uint
  }
)

;; Viewer authorization control structure
(define-map viewer-permission-table
  { entry-id: uint, viewer-address: principal }
  { 
    permission-active: bool,
    authorized-by: principal,
    authorization-height: uint
  }
)

;; Validate individual category tag format
(define-private (check-single-tag-format (single-tag (string-ascii 32)))
  (and 
    (> (len single-tag) u0)
    (< (len single-tag) u33)
  )
)

;; Validate complete category tag collection
(define-private (validate-tag-collection (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter check-single-tag-format tag-list)) (len tag-list))
  )
)

;; Verify value within acceptable boundaries
(define-private (is-value-acceptable (value-input uint))
  (and (> value-input u0) (< value-input u1000000000))
)

;; Check if entry exists in ledger
(define-private (entry-exists (entry-id uint))
  (is-some (map-get? asset-ledger { entry-id: entry-id }))
)

;; Verify supervisor control over entry
(define-private (is-supervisor (entry-id uint) (check-address principal))
  (match (map-get? asset-ledger { entry-id: entry-id })
    entry-data (is-eq (get supervisor-address entry-data) check-address)
    false
  )
)

;; Validate principal address is not burn address
(define-private (is-valid-principal (address-input principal))
  (not (is-eq address-input 'ST000000000000000000002AMW42H))
)

;; Check viewer permission status
(define-private (has-viewer-permission (entry-id uint) (check-address principal))
  (match (map-get? viewer-permission-table { entry-id: entry-id, viewer-address: check-address })
    permission-data (get permission-active permission-data)
    false
  )
)

;; Verify engagement tag existence
(define-private (engagement-tag-exists (entry-id uint) (check-address principal))
  (is-some (map-get? supervisor-engagement-log { supervisor-address: check-address, entry-id: entry-id }))
)

;; Retrieve value from entry
(define-private (get-entry-value (entry-id uint))
  (default-to u0 
    (get value-amount 
      (map-get? asset-ledger { entry-id: entry-id })
    )
  )
)

;; Create new asset entry
(define-public (create-new-entry (text-input (string-ascii 64)) (value-input uint) (location-input (string-ascii 32)) 
                                  (info-input (string-ascii 128)) (tags-input (list 10 (string-ascii 32))))
  (let
    (
      (next-id (+ (var-get entry-counter) u1))
    )
    (asserts! (> (len text-input) u0) ERR_INVALID_TEXT)
    (asserts! (< (len text-input) u65) ERR_INVALID_TEXT)
    (asserts! (is-value-acceptable value-input) ERR_VALUE_OVERFLOW)
    (asserts! (> (len location-input) u0) ERR_LOCATION_INVALID)
    (asserts! (< (len location-input) u33) ERR_LOCATION_INVALID)
    (asserts! (> (len info-input) u0) ERR_INVALID_TEXT)
    (asserts! (< (len info-input) u129) ERR_INVALID_TEXT)
    (asserts! (validate-tag-collection tags-input) ERR_INVALID_TEXT)

    (map-insert asset-ledger
      { entry-id: next-id }
      {
        text-label: text-input,
        supervisor-address: tx-sender,
        value-amount: value-input,
        creation-height: block-height,
        location-data: location-input,
        info-payload: info-input,
        category-tags: tags-input
      }
    )

    (map-insert viewer-permission-table
      { entry-id: next-id, viewer-address: tx-sender }
      { 
        permission-active: true,
        authorized-by: tx-sender,
        authorization-height: block-height
      }
    )

    (var-set entry-counter next-id)
    (ok next-id)
  )
)

;; Update existing entry properties
(define-public (update-entry-properties (entry-id uint) (new-text (string-ascii 64)) (new-value uint) 
                                         (new-location (string-ascii 32)) (new-info (string-ascii 128)) 
                                         (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (entry-data (unwrap! (map-get? asset-ledger { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-exists entry-id) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get supervisor-address entry-data) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> (len new-text) u0) ERR_INVALID_TEXT)
    (asserts! (< (len new-text) u65) ERR_INVALID_TEXT)
    (asserts! (is-value-acceptable new-value) ERR_VALUE_OVERFLOW)
    (asserts! (> (len new-location) u0) ERR_LOCATION_INVALID)
    (asserts! (< (len new-location) u33) ERR_LOCATION_INVALID)
    (asserts! (> (len new-info) u0) ERR_INVALID_TEXT)
    (asserts! (< (len new-info) u129) ERR_INVALID_TEXT)
    (asserts! (validate-tag-collection new-tags) ERR_INVALID_TEXT)

    (map-set asset-ledger
      { entry-id: entry-id }
      (merge entry-data { 
        text-label: new-text, 
        value-amount: new-value, 
        location-data: new-location, 
        info-payload: new-info, 
        category-tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Change supervisor ownership
(define-public (change-supervisor (entry-id uint) (new-supervisor principal))
  (let
    (
      (entry-data (unwrap! (map-get? asset-ledger { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-exists entry-id) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-supervisor entry-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq new-supervisor tx-sender)) ERR_VERIFICATION_FAIL)
    (asserts! (is-valid-principal new-supervisor) ERR_ADDRESS_INVALID)

    (map-set asset-ledger
      { entry-id: entry-id }
      (merge entry-data { supervisor-address: new-supervisor })
    )

    (map-set viewer-permission-table
      { entry-id: entry-id, viewer-address: new-supervisor }
      {
        permission-active: true,
        authorized-by: tx-sender,
        authorization-height: block-height
      }
    )
    (ok true)
  )
)

;; Grant viewer access rights
(define-public (grant-viewer-access (entry-id uint) (target-viewer principal))
  (let
    (
      (entry-data (unwrap! (map-get? asset-ledger { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-exists entry-id) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-supervisor entry-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq target-viewer tx-sender)) ERR_VERIFICATION_FAIL)

    (map-set viewer-permission-table
      { entry-id: entry-id, viewer-address: target-viewer }
      { 
        permission-active: true,
        authorized-by: tx-sender,
        authorization-height: block-height
      }
    )
    (ok true)
  )
)

;; Remove viewer access rights
(define-public (remove-viewer-access (entry-id uint) (target-viewer principal))
  (let
    (
      (entry-data (unwrap! (map-get? asset-ledger { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
      (permission-data (unwrap! (map-get? viewer-permission-table { entry-id: entry-id, viewer-address: target-viewer }) ERR_UNAUTHORIZED))
    )
    (asserts! (entry-exists entry-id) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-supervisor entry-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq target-viewer tx-sender)) ERR_VERIFICATION_FAIL)

    (map-delete viewer-permission-table { entry-id: entry-id, viewer-address: target-viewer })

    (if (engagement-tag-exists entry-id target-viewer)
      (map-delete supervisor-engagement-log { supervisor-address: target-viewer, entry-id: entry-id })
      true
    )
    (ok true)
  )
)

;; Create engagement marker
(define-public (create-engagement-marker (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? asset-ledger { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-exists entry-id) ERR_ENTRY_NOT_FOUND)
    (asserts! (has-viewer-permission entry-id tx-sender) ERR_NO_PERMISSION)
    (asserts! (not (engagement-tag-exists entry-id tx-sender)) ERR_TAG_EXISTS)

    (map-insert supervisor-engagement-log
      { supervisor-address: tx-sender, entry-id: entry-id }
      {
        engagement-start-height: block-height,
        engagement-update-height: block-height
      }
    )
    (ok true)
  )
)

;; Process verification workflow
(define-public (process-verification-workflow (entry-id uint) (token-input uint) (label-input (string-ascii 32)))
  (let
    (
      (entry-data (unwrap! (map-get? asset-ledger { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
      (permission-data (unwrap! (map-get? viewer-permission-table { entry-id: entry-id, viewer-address: tx-sender }) ERR_NO_PERMISSION))
      (hash-result (+ entry-id block-height (get value-amount entry-data)))
    )
    (asserts! (entry-exists entry-id) ERR_ENTRY_NOT_FOUND)
    (asserts! (has-viewer-permission entry-id tx-sender) ERR_NO_PERMISSION)
    (asserts! (> (len label-input) u0) ERR_INVALID_TEXT)
    (asserts! (< (len label-input) u33) ERR_INVALID_TEXT)
    (asserts! (> token-input u0) ERR_VERIFICATION_FAIL)

    (asserts! (is-eq (mod hash-result u1000) (mod token-input u1000)) ERR_VERIFICATION_FAIL)

    (map-set viewer-permission-table
      { entry-id: entry-id, viewer-address: tx-sender }
      (merge permission-data { authorization-height: block-height })
    )

    (ok hash-result)
  )
)

;; Record audit activity
(define-public (record-audit-activity (entry-id uint) (activity-label (string-ascii 32)) (activity-info (string-ascii 96)))
  (let
    (
      (entry-data (unwrap! (map-get? asset-ledger { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-exists entry-id) ERR_ENTRY_NOT_FOUND)
    (asserts! (has-viewer-permission entry-id tx-sender) ERR_NO_PERMISSION)
    (asserts! (> (len activity-label) u0) ERR_INVALID_TEXT)
    (asserts! (< (len activity-label) u33) ERR_INVALID_TEXT)
    (asserts! (> (len activity-info) u0) ERR_INVALID_TEXT)
    (asserts! (< (len activity-info) u97) ERR_INVALID_TEXT)

    (map-set viewer-permission-table
      { entry-id: entry-id, viewer-address: tx-sender }
      { 
        permission-active: true,
        authorized-by: tx-sender,
        authorization-height: block-height
      }
    )

    (ok block-height)
  )
)

;; Execute comprehensive integrity check
(define-public (execute-integrity-check (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? asset-ledger { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
      (supervisor-permission (map-get? viewer-permission-table { entry-id: entry-id, viewer-address: (get supervisor-address entry-data) }))
    )
    (asserts! (entry-exists entry-id) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-supervisor entry-id tx-sender) ERR_UNAUTHORIZED)

    (asserts! (is-some supervisor-permission) ERR_NO_PERMISSION)
    (asserts! (and (> (len (get text-label entry-data)) u0) (< (len (get text-label entry-data)) u65)) ERR_INVALID_TEXT)
    (asserts! (is-value-acceptable (get value-amount entry-data)) ERR_VALUE_OVERFLOW)
    (asserts! (and (> (len (get location-data entry-data)) u0) (< (len (get location-data entry-data)) u33)) ERR_LOCATION_INVALID)
    (asserts! (and (> (len (get info-payload entry-data)) u0) (< (len (get info-payload entry-data)) u129)) ERR_INVALID_TEXT)
    (asserts! (validate-tag-collection (get category-tags entry-data)) ERR_INVALID_TEXT)

    (ok true)
  )
)

;; Administrative supervisor override with justification
(define-public (override-supervisor-control (entry-id uint) (replacement-supervisor principal) (justification-text (string-ascii 64)))
  (let
    (
      (entry-data (unwrap! (map-get? asset-ledger { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender SUPREME_AUTHORITY) ERR_UNAUTHORIZED)
    (asserts! (entry-exists entry-id) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-valid-principal replacement-supervisor) ERR_ADDRESS_INVALID)
    (asserts! (> (len justification-text) u0) ERR_INVALID_TEXT)
    (asserts! (< (len justification-text) u65) ERR_INVALID_TEXT)
    (asserts! (not (is-eq replacement-supervisor (get supervisor-address entry-data))) ERR_VERIFICATION_FAIL)

    (map-set asset-ledger
      { entry-id: entry-id }
      (merge entry-data { supervisor-address: replacement-supervisor })
    )

    (map-set viewer-permission-table
      { entry-id: entry-id, viewer-address: replacement-supervisor }
      {
        permission-active: true,
        authorized-by: SUPREME_AUTHORITY,
        authorization-height: block-height
      }
    )
    (ok true)
  )
)

