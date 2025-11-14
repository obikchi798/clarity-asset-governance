;; stockpile-dominion-contract

;; Error response definitions for transaction failures
(define-constant ERR_NOT_FOUND (err u401))
(define-constant ERR_DUPLICATE_ENTRY (err u402))
(define-constant ERR_STRING_VALIDATION_FAILED (err u403))
(define-constant ERR_NUMERIC_OUT_OF_BOUNDS (err u404))
(define-constant ERR_ACCESS_DENIED (err u405))
(define-constant ERR_PARAMETER_INVALID (err u406))
(define-constant ERR_FUNCTIONALITY_DISABLED (err u407))
(define-constant ERR_OPERATION_BLOCKED (err u408))
(define-constant ERR_AUTHENTICATION_FAILURE (err u409))
(define-constant ERR_PRINCIPAL_REJECTED (err u410))
(define-constant ERR_DUPLICATE_BOOKMARK (err u411))
(define-constant ERR_COLLECTION_VACANT (err u412))

;; Immutable contract deployment metadata
(define-constant DEPLOYER_ADDRESS tx-sender)
(define-data-var asset-sequence uint u0)

;; Core asset registry mapping structure
(define-map asset-registry
  { asset-identifier: uint }
  {
    asset-name: (string-ascii 64),
    custody-holder: principal,
    magnitude: uint,
    genesis-block: uint,
    locale-identifier: (string-ascii 32),
    metadata-notes: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control registry for authorization checks
(define-map authorization-ledger
  { asset-identifier: uint, authorized-entity: principal }
  { 
    access-granted: bool,
    authorized-by: principal,
    authorization-timestamp: uint
  }
)

;; User bookmark collection tracking map
(define-map bookmark-registry
  { curator-address: principal, asset-identifier: uint }
  {
    bookmark-timestamp: uint,
    last-modified: uint
  }
)

;; Public function to reset authorization registry for specific asset
(define-public (reset-authorization-registry (asset-id uint))
  (let
    (
      (asset-record (unwrap! (map-get? asset-registry { asset-identifier: asset-id }) ERR_NOT_FOUND))
    )
    (asserts! (asset-record-exists asset-id) ERR_NOT_FOUND)
    (asserts! (verify-custody-holder asset-id tx-sender) ERR_ACCESS_DENIED)

    (map-set authorization-ledger
      { asset-identifier: asset-id, authorized-entity: tx-sender }
      { 
        access-granted: true,
        authorized-by: tx-sender,
        authorization-timestamp: block-height
      }
    )
    (ok true)
  )
)

;; Public function for administrative custody transfer with justification
(define-public (execute-admin-transfer (asset-id uint) (successor principal) (justification (string-ascii 64)))
  (let
    (
      (asset-record (unwrap! (map-get? asset-registry { asset-identifier: asset-id }) ERR_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender DEPLOYER_ADDRESS) ERR_ACCESS_DENIED)
    (asserts! (asset-record-exists asset-id) ERR_NOT_FOUND)
    (asserts! (validate-principal-address successor) ERR_PRINCIPAL_REJECTED)
    (asserts! (> (len justification) u0) ERR_STRING_VALIDATION_FAILED)
    (asserts! (< (len justification) u65) ERR_STRING_VALIDATION_FAILED)
    (asserts! (not (is-eq successor (get custody-holder asset-record))) ERR_AUTHENTICATION_FAILURE)

    (map-set asset-registry
      { asset-identifier: asset-id }
      (merge asset-record { custody-holder: successor })
    )

    (map-set authorization-ledger
      { asset-identifier: asset-id, authorized-entity: successor }
      {
        access-granted: true,
        authorized-by: DEPLOYER_ADDRESS,
        authorization-timestamp: block-height
      }
    )
    (ok true)
  )
)


;; Private validation function for tag format compliance
(define-private (validate-tag-format (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Private batch validation for classification tag lists
(define-private (validate-tag-collection (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-tag-format tags)) (len tags))
  )
)

;; Private helper to verify asset existence in registry
(define-private (asset-record-exists (asset-id uint))
  (is-some (map-get? asset-registry { asset-identifier: asset-id }))
)

;; Private helper to confirm custody ownership
(define-private (verify-custody-holder (asset-id uint) (requester principal))
  (match (map-get? asset-registry { asset-identifier: asset-id })
    asset-record (is-eq (get custody-holder asset-record) requester)
    false
  )
)

;; Private helper to validate principal address format
(define-private (validate-principal-address (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

;; Private authorization verification routine
(define-private (verify-authorization (asset-id uint) (requester principal))
  (match (map-get? authorization-ledger { asset-identifier: asset-id, authorized-entity: requester })
    auth-record (get access-granted auth-record)
    false
  )
)

;; Private bookmark existence checker
(define-private (bookmark-entry-exists (asset-id uint) (requester principal))
  (is-some (map-get? bookmark-registry { curator-address: requester, asset-identifier: asset-id }))
)

;; Private utility to extract magnitude value
(define-private (extract-magnitude (asset-id uint))
  (default-to u0 
    (get magnitude 
      (map-get? asset-registry { asset-identifier: asset-id })
    )
  )
)

;; Public read-only function to check authorization status
(define-read-only (query-authorization-status (asset-id uint) (requester principal))
  (ok (verify-authorization asset-id requester))
)

;; Public read-only function to verify bookmark presence
(define-read-only (query-bookmark-status (asset-id uint))
  (ok (bookmark-entry-exists asset-id tx-sender))
)

;; Public function to establish new asset in registry
(define-public (establish-asset-record (name (string-ascii 64)) (magnitude uint) (locale (string-ascii 32)) 
                                  (notes (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-identifier (+ (var-get asset-sequence) u1))
    )
    (asserts! (> (len name) u0) ERR_STRING_VALIDATION_FAILED)
    (asserts! (< (len name) u65) ERR_STRING_VALIDATION_FAILED)
    (asserts! (> magnitude u0) ERR_NUMERIC_OUT_OF_BOUNDS)
    (asserts! (< magnitude u1000000000) ERR_NUMERIC_OUT_OF_BOUNDS)
    (asserts! (> (len locale) u0) ERR_PARAMETER_INVALID)
    (asserts! (< (len locale) u33) ERR_PARAMETER_INVALID)
    (asserts! (> (len notes) u0) ERR_STRING_VALIDATION_FAILED)
    (asserts! (< (len notes) u129) ERR_STRING_VALIDATION_FAILED)
    (asserts! (validate-tag-collection tags) ERR_STRING_VALIDATION_FAILED)

    (map-insert asset-registry
      { asset-identifier: next-identifier }
      {
        asset-name: name,
        custody-holder: tx-sender,
        magnitude: magnitude,
        genesis-block: block-height,
        locale-identifier: locale,
        metadata-notes: notes,
        classification-tags: tags
      }
    )

    (map-insert authorization-ledger
      { asset-identifier: next-identifier, authorized-entity: tx-sender }
      { 
        access-granted: true,
        authorized-by: tx-sender,
        authorization-timestamp: block-height
      }
    )
    (var-set asset-sequence next-identifier)
    (ok next-identifier)
  )
)

;; Public function to modify existing asset attributes
(define-public (modify-asset-record (asset-id uint) (updated-name (string-ascii 64)) (updated-magnitude uint) 
                                  (updated-locale (string-ascii 32)) (updated-notes (string-ascii 128)) 
                                  (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (asset-record (unwrap! (map-get? asset-registry { asset-identifier: asset-id }) ERR_NOT_FOUND))
    )
    (asserts! (asset-record-exists asset-id) ERR_NOT_FOUND)
    (asserts! (is-eq (get custody-holder asset-record) tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> (len updated-name) u0) ERR_STRING_VALIDATION_FAILED)
    (asserts! (< (len updated-name) u65) ERR_STRING_VALIDATION_FAILED)
    (asserts! (> updated-magnitude u0) ERR_NUMERIC_OUT_OF_BOUNDS)
    (asserts! (< updated-magnitude u1000000000) ERR_NUMERIC_OUT_OF_BOUNDS)
    (asserts! (> (len updated-locale) u0) ERR_PARAMETER_INVALID)
    (asserts! (< (len updated-locale) u33) ERR_PARAMETER_INVALID)
    (asserts! (> (len updated-notes) u0) ERR_STRING_VALIDATION_FAILED)
    (asserts! (< (len updated-notes) u129) ERR_STRING_VALIDATION_FAILED)
    (asserts! (validate-tag-collection updated-tags) ERR_STRING_VALIDATION_FAILED)

    (map-set asset-registry
      { asset-identifier: asset-id }
      (merge asset-record { 
        asset-name: updated-name, 
        magnitude: updated-magnitude, 
        locale-identifier: updated-locale, 
        metadata-notes: updated-notes, 
        classification-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Public function to authorize external principal for asset access
(define-public (establish-authorization (asset-id uint) (beneficiary principal))
  (let
    (
      (asset-record (unwrap! (map-get? asset-registry { asset-identifier: asset-id }) ERR_NOT_FOUND))
    )
    (asserts! (asset-record-exists asset-id) ERR_NOT_FOUND)
    (asserts! (verify-custody-holder asset-id tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (is-eq beneficiary tx-sender)) ERR_AUTHENTICATION_FAILURE)

    (map-set authorization-ledger
      { asset-identifier: asset-id, authorized-entity: beneficiary }
      { 
        access-granted: true,
        authorized-by: tx-sender,
        authorization-timestamp: block-height
      }
    )
    (ok true)
  )
)

;; Public function to terminate authorization for external principal
(define-public (terminate-authorization (asset-id uint) (beneficiary principal))
  (let
    (
      (asset-record (unwrap! (map-get? asset-registry { asset-identifier: asset-id }) ERR_NOT_FOUND))
      (auth-record (unwrap! (map-get? authorization-ledger { asset-identifier: asset-id, authorized-entity: beneficiary }) ERR_ACCESS_DENIED))
    )
    (asserts! (asset-record-exists asset-id) ERR_NOT_FOUND)
    (asserts! (verify-custody-holder asset-id tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (is-eq beneficiary tx-sender)) ERR_AUTHENTICATION_FAILURE)

    (map-delete authorization-ledger { asset-identifier: asset-id, authorized-entity: beneficiary })
    (if (bookmark-entry-exists asset-id beneficiary)
      (map-delete bookmark-registry { curator-address: beneficiary, asset-identifier: asset-id })
      true
    )
    (ok true)
  )
)

;; Public function to reassign custody to different principal
(define-public (reassign-custody (asset-id uint) (successor principal))
  (let
    (
      (asset-record (unwrap! (map-get? asset-registry { asset-identifier: asset-id }) ERR_NOT_FOUND))
    )
    (asserts! (asset-record-exists asset-id) ERR_NOT_FOUND)
    (asserts! (verify-custody-holder asset-id tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (is-eq successor tx-sender)) ERR_AUTHENTICATION_FAILURE)
    (asserts! (validate-principal-address successor) ERR_PRINCIPAL_REJECTED)

    (map-set asset-registry
      { asset-identifier: asset-id }
      (merge asset-record { custody-holder: successor })
    )

    (map-set authorization-ledger
      { asset-identifier: asset-id, authorized-entity: successor }
      {
        access-granted: true,
        authorized-by: tx-sender,
        authorization-timestamp: block-height
      }
    )
    (ok true)
  )
)

;; Public function to permanently remove asset from registry
(define-public (purge-asset-record (asset-id uint))
  (let
    (
      (asset-record (unwrap! (map-get? asset-registry { asset-identifier: asset-id }) ERR_NOT_FOUND))
    )
    (asserts! (asset-record-exists asset-id) ERR_NOT_FOUND)
    (asserts! (is-eq (get custody-holder asset-record) tx-sender) ERR_ACCESS_DENIED)

    (map-delete asset-registry { asset-identifier: asset-id })
    (ok true)
  )
)

;; Public function to add asset to personal bookmark collection
(define-public (append-to-bookmarks (asset-id uint))
  (let
    (
      (asset-record (unwrap! (map-get? asset-registry { asset-identifier: asset-id }) ERR_NOT_FOUND))
    )
    (asserts! (asset-record-exists asset-id) ERR_NOT_FOUND)
    (asserts! (verify-authorization asset-id tx-sender) ERR_OPERATION_BLOCKED)
    (asserts! (not (bookmark-entry-exists asset-id tx-sender)) ERR_DUPLICATE_BOOKMARK)

    (map-insert bookmark-registry
      { curator-address: tx-sender, asset-identifier: asset-id }
      {
        bookmark-timestamp: block-height,
        last-modified: block-height
      }
    )
    (ok true)
  )
)

;; Public function to remove asset from personal bookmark collection
(define-public (expunge-from-bookmarks (asset-id uint))
  (let
    (
      (asset-record (unwrap! (map-get? asset-registry { asset-identifier: asset-id }) ERR_NOT_FOUND))
    )
    (asserts! (asset-record-exists asset-id) ERR_NOT_FOUND)
    (asserts! (bookmark-entry-exists asset-id tx-sender) ERR_COLLECTION_VACANT)

    (map-delete bookmark-registry { curator-address: tx-sender, asset-identifier: asset-id })
    (ok true)
  )
)

;; Public function to validate operation with security code verification
(define-public (authenticate-operation (asset-id uint) (verification-code uint) (operation-type (string-ascii 32)))
  (let
    (
      (asset-record (unwrap! (map-get? asset-registry { asset-identifier: asset-id }) ERR_NOT_FOUND))
      (auth-record (unwrap! (map-get? authorization-ledger { asset-identifier: asset-id, authorized-entity: tx-sender }) ERR_OPERATION_BLOCKED))
      (computed-hash (+ asset-id block-height (get magnitude asset-record)))
    )
    (asserts! (asset-record-exists asset-id) ERR_NOT_FOUND)
    (asserts! (verify-authorization asset-id tx-sender) ERR_OPERATION_BLOCKED)
    (asserts! (> (len operation-type) u0) ERR_STRING_VALIDATION_FAILED)
    (asserts! (< (len operation-type) u33) ERR_STRING_VALIDATION_FAILED)
    (asserts! (> verification-code u0) ERR_AUTHENTICATION_FAILURE)

    (asserts! (is-eq (mod computed-hash u1000) (mod verification-code u1000)) ERR_AUTHENTICATION_FAILURE)

    (map-set authorization-ledger
      { asset-identifier: asset-id, authorized-entity: tx-sender }
      (merge auth-record { authorization-timestamp: block-height })
    )

    (ok computed-hash)
  )
)

;; Public function to record activity metadata for audit trail
(define-public (record-activity-log (asset-id uint) (event-category (string-ascii 32)) (event-description (string-ascii 96)))
  (let
    (
      (asset-record (unwrap! (map-get? asset-registry { asset-identifier: asset-id }) ERR_NOT_FOUND))
    )
    (asserts! (asset-record-exists asset-id) ERR_NOT_FOUND)
    (asserts! (verify-authorization asset-id tx-sender) ERR_OPERATION_BLOCKED)
    (asserts! (> (len event-category) u0) ERR_STRING_VALIDATION_FAILED)
    (asserts! (< (len event-category) u33) ERR_STRING_VALIDATION_FAILED)
    (asserts! (> (len event-description) u0) ERR_STRING_VALIDATION_FAILED)
    (asserts! (< (len event-description) u97) ERR_STRING_VALIDATION_FAILED)

    (map-set authorization-ledger
      { asset-identifier: asset-id, authorized-entity: tx-sender }
      { 
        access-granted: true,
        authorized-by: tx-sender,
        authorization-timestamp: block-height
      }
    )

    (ok block-height)
  )
)

;; Public function to perform comprehensive data integrity validation
(define-public (validate-data-integrity (asset-id uint))
  (let
    (
      (asset-record (unwrap! (map-get? asset-registry { asset-identifier: asset-id }) ERR_NOT_FOUND))
      (custody-auth (map-get? authorization-ledger { asset-identifier: asset-id, authorized-entity: (get custody-holder asset-record) }))
    )
    (asserts! (asset-record-exists asset-id) ERR_NOT_FOUND)
    (asserts! (verify-custody-holder asset-id tx-sender) ERR_ACCESS_DENIED)

    (asserts! (is-some custody-auth) ERR_OPERATION_BLOCKED)
    (asserts! (and (> (len (get asset-name asset-record)) u0) (< (len (get asset-name asset-record)) u65)) ERR_STRING_VALIDATION_FAILED)
    (asserts! (and (> (get magnitude asset-record) u0) (< (get magnitude asset-record) u1000000000)) ERR_NUMERIC_OUT_OF_BOUNDS)
    (asserts! (and (> (len (get locale-identifier asset-record)) u0) (< (len (get locale-identifier asset-record)) u33)) ERR_PARAMETER_INVALID)
    (asserts! (and (> (len (get metadata-notes asset-record)) u0) (< (len (get metadata-notes asset-record)) u129)) ERR_STRING_VALIDATION_FAILED)
    (asserts! (validate-tag-collection (get classification-tags asset-record)) ERR_STRING_VALIDATION_FAILED)

    (ok true)
  )
)

