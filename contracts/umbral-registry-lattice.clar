;; umbral-registry-lattice
;; 
;; Core registry system for tracking quantum artifacts with custodial oversight
;; Implements multi-tier permission controls and integrity verification protocols

(define-constant ERROR_RECORD_NOT_FOUND (err u301))
(define-constant ERROR_RECORD_ALREADY_EXISTS (err u302))
(define-constant ERROR_DESCRIPTOR_INVALID (err u303))
(define-constant ERROR_METRIC_OUT_OF_RANGE (err u304))
(define-constant ERROR_PERMISSION_DENIED (err u305))
(define-constant ERROR_COORDINATES_INVALID (err u306))
(define-constant ERROR_TRANSACTION_BLOCKED (err u307))
(define-constant ERROR_ACCESS_FORBIDDEN (err u308))
(define-constant ERROR_TOKEN_MISMATCH (err u309))
(define-constant ERROR_PRINCIPAL_INVALID (err u310))
(define-constant ERROR_INTEREST_DUPLICATE (err u311))
(define-constant ERROR_INTEREST_NOT_FOUND (err u312))

(define-constant NEXUS_AUTHORITY tx-sender)

(define-data-var quantum-record-counter uint u0)

(define-map quantum-artifact-registry
  { artifact-id: uint }
  {
    artifact-descriptor: (string-ascii 64),
    guardian-principal: principal,
    metric-magnitude: uint,
    genesis-block: uint,
    coordinate-string: (string-ascii 32),
    metadata-payload: (string-ascii 128),
    taxonomy-tags: (list 10 (string-ascii 32))
  }
)

(define-map guardian-tracking-matrix
  { guardian-principal: principal, artifact-id: uint }
  {
    tracking-genesis-block: uint,
    tracking-update-block: uint
  }
)

(define-map access-control-matrix
  { artifact-id: uint, observer-principal: principal }
  { 
    access-granted: bool,
    grantor-principal: principal,
    grant-block-height: uint
  }
)

(define-private (validate-metric-range (metric-value uint))
  (and (> metric-value u0) (< metric-value u1000000000))
)

(define-private (artifact-exists-in-registry (artifact-id uint))
  (is-some (map-get? quantum-artifact-registry { artifact-id: artifact-id }))
)

(define-private (verify-guardian-authority (artifact-id uint) (guardian principal))
  (match (map-get? quantum-artifact-registry { artifact-id: artifact-id })
    artifact-record (is-eq (get guardian-principal artifact-record) guardian)
    false
  )
)

(define-private (validate-principal-address (address principal))
  (not (is-eq address 'ST000000000000000000002AMW42H))
)

(define-private (check-observer-access (artifact-id uint) (observer principal))
  (match (map-get? access-control-matrix { artifact-id: artifact-id, observer-principal: observer })
    access-record (get access-granted access-record)
    false
  )
)

(define-private (verify-guardian-interest (artifact-id uint) (guardian principal))
  (is-some (map-get? guardian-tracking-matrix { guardian-principal: guardian, artifact-id: artifact-id }))
)

(define-private (retrieve-artifact-metric (artifact-id uint))
  (default-to u0 
    (get metric-magnitude 
      (map-get? quantum-artifact-registry { artifact-id: artifact-id })
    )
  )
)

(define-private (validate-single-taxonomy-tag (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

(define-private (validate-taxonomy-collection (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-single-taxonomy-tag tags)) (len tags))
  )
)

(define-public (register-quantum-artifact (descriptor (string-ascii 64)) (metric uint) (coordinates (string-ascii 32)) 
                                          (metadata (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (new-artifact-id (+ (var-get quantum-record-counter) u1))
    )
    (asserts! (> (len descriptor) u0) ERROR_DESCRIPTOR_INVALID)
    (asserts! (< (len descriptor) u65) ERROR_DESCRIPTOR_INVALID)
    (asserts! (validate-metric-range metric) ERROR_METRIC_OUT_OF_RANGE)
    (asserts! (> (len coordinates) u0) ERROR_COORDINATES_INVALID)
    (asserts! (< (len coordinates) u33) ERROR_COORDINATES_INVALID)
    (asserts! (> (len metadata) u0) ERROR_DESCRIPTOR_INVALID)
    (asserts! (< (len metadata) u129) ERROR_DESCRIPTOR_INVALID)
    (asserts! (validate-taxonomy-collection tags) ERROR_DESCRIPTOR_INVALID)

    (map-insert quantum-artifact-registry
      { artifact-id: new-artifact-id }
      {
        artifact-descriptor: descriptor,
        guardian-principal: tx-sender,
        metric-magnitude: metric,
        genesis-block: block-height,
        coordinate-string: coordinates,
        metadata-payload: metadata,
        taxonomy-tags: tags
      }
    )

    (map-insert access-control-matrix
      { artifact-id: new-artifact-id, observer-principal: tx-sender }
      { 
        access-granted: true,
        grantor-principal: tx-sender,
        grant-block-height: block-height
      }
    )

    (var-set quantum-record-counter new-artifact-id)
    (ok new-artifact-id)
  )
)

(define-public (modify-artifact-properties (artifact-id uint) (updated-descriptor (string-ascii 64)) (updated-metric uint) 
                                           (updated-coordinates (string-ascii 32)) (updated-metadata (string-ascii 128)) 
                                           (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (artifact-record (unwrap! (map-get? quantum-artifact-registry { artifact-id: artifact-id }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (artifact-exists-in-registry artifact-id) ERROR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get guardian-principal artifact-record) tx-sender) ERROR_PERMISSION_DENIED)
    (asserts! (> (len updated-descriptor) u0) ERROR_DESCRIPTOR_INVALID)
    (asserts! (< (len updated-descriptor) u65) ERROR_DESCRIPTOR_INVALID)
    (asserts! (validate-metric-range updated-metric) ERROR_METRIC_OUT_OF_RANGE)
    (asserts! (> (len updated-coordinates) u0) ERROR_COORDINATES_INVALID)
    (asserts! (< (len updated-coordinates) u33) ERROR_COORDINATES_INVALID)
    (asserts! (> (len updated-metadata) u0) ERROR_DESCRIPTOR_INVALID)
    (asserts! (< (len updated-metadata) u129) ERROR_DESCRIPTOR_INVALID)
    (asserts! (validate-taxonomy-collection updated-tags) ERROR_DESCRIPTOR_INVALID)

    (map-set quantum-artifact-registry
      { artifact-id: artifact-id }
      (merge artifact-record { 
        artifact-descriptor: updated-descriptor, 
        metric-magnitude: updated-metric, 
        coordinate-string: updated-coordinates, 
        metadata-payload: updated-metadata, 
        taxonomy-tags: updated-tags 
      })
    )
    (ok true)
  )
)

(define-public (transfer-guardian-role (artifact-id uint) (successor-principal principal))
  (let
    (
      (artifact-record (unwrap! (map-get? quantum-artifact-registry { artifact-id: artifact-id }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (artifact-exists-in-registry artifact-id) ERROR_RECORD_NOT_FOUND)
    (asserts! (verify-guardian-authority artifact-id tx-sender) ERROR_PERMISSION_DENIED)
    (asserts! (not (is-eq successor-principal tx-sender)) ERROR_TOKEN_MISMATCH)
    (asserts! (validate-principal-address successor-principal) ERROR_PRINCIPAL_INVALID)

    (map-set quantum-artifact-registry
      { artifact-id: artifact-id }
      (merge artifact-record { guardian-principal: successor-principal })
    )

    (map-set access-control-matrix
      { artifact-id: artifact-id, observer-principal: successor-principal }
      {
        access-granted: true,
        grantor-principal: tx-sender,
        grant-block-height: block-height
      }
    )
    (ok true)
  )
)

(define-public (authorize-observer-access (artifact-id uint) (observer principal))
  (let
    (
      (artifact-record (unwrap! (map-get? quantum-artifact-registry { artifact-id: artifact-id }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (artifact-exists-in-registry artifact-id) ERROR_RECORD_NOT_FOUND)
    (asserts! (verify-guardian-authority artifact-id tx-sender) ERROR_PERMISSION_DENIED)
    (asserts! (not (is-eq observer tx-sender)) ERROR_TOKEN_MISMATCH)

    (map-set access-control-matrix
      { artifact-id: artifact-id, observer-principal: observer }
      { 
        access-granted: true,
        grantor-principal: tx-sender,
        grant-block-height: block-height
      }
    )
    (ok true)
  )
)

(define-public (revoke-observer-access (artifact-id uint) (observer principal))
  (let
    (
      (artifact-record (unwrap! (map-get? quantum-artifact-registry { artifact-id: artifact-id }) ERROR_RECORD_NOT_FOUND))
      (access-record (unwrap! (map-get? access-control-matrix { artifact-id: artifact-id, observer-principal: observer }) ERROR_PERMISSION_DENIED))
    )
    (asserts! (artifact-exists-in-registry artifact-id) ERROR_RECORD_NOT_FOUND)
    (asserts! (verify-guardian-authority artifact-id tx-sender) ERROR_PERMISSION_DENIED)
    (asserts! (not (is-eq observer tx-sender)) ERROR_TOKEN_MISMATCH)

    (map-delete access-control-matrix { artifact-id: artifact-id, observer-principal: observer })

    (if (verify-guardian-interest artifact-id observer)
      (map-delete guardian-tracking-matrix { guardian-principal: observer, artifact-id: artifact-id })
      true
    )
    (ok true)
  )
)

(define-public (register-guardian-interest (artifact-id uint))
  (let
    (
      (artifact-record (unwrap! (map-get? quantum-artifact-registry { artifact-id: artifact-id }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (artifact-exists-in-registry artifact-id) ERROR_RECORD_NOT_FOUND)
    (asserts! (check-observer-access artifact-id tx-sender) ERROR_ACCESS_FORBIDDEN)
    (asserts! (not (verify-guardian-interest artifact-id tx-sender)) ERROR_INTEREST_DUPLICATE)

    (map-insert guardian-tracking-matrix
      { guardian-principal: tx-sender, artifact-id: artifact-id }
      {
        tracking-genesis-block: block-height,
        tracking-update-block: block-height
      }
    )
    (ok true)
  )
)

(define-public (execute-integrity-validation (artifact-id uint))
  (let
    (
      (artifact-record (unwrap! (map-get? quantum-artifact-registry { artifact-id: artifact-id }) ERROR_RECORD_NOT_FOUND))
      (guardian-access-record (map-get? access-control-matrix { artifact-id: artifact-id, observer-principal: (get guardian-principal artifact-record) }))
    )
    (asserts! (artifact-exists-in-registry artifact-id) ERROR_RECORD_NOT_FOUND)
    (asserts! (verify-guardian-authority artifact-id tx-sender) ERROR_PERMISSION_DENIED)

    (asserts! (is-some guardian-access-record) ERROR_ACCESS_FORBIDDEN)
    (asserts! (and (> (len (get artifact-descriptor artifact-record)) u0) (< (len (get artifact-descriptor artifact-record)) u65)) ERROR_DESCRIPTOR_INVALID)
    (asserts! (validate-metric-range (get metric-magnitude artifact-record)) ERROR_METRIC_OUT_OF_RANGE)
    (asserts! (and (> (len (get coordinate-string artifact-record)) u0) (< (len (get coordinate-string artifact-record)) u33)) ERROR_COORDINATES_INVALID)
    (asserts! (and (> (len (get metadata-payload artifact-record)) u0) (< (len (get metadata-payload artifact-record)) u129)) ERROR_DESCRIPTOR_INVALID)
    (asserts! (validate-taxonomy-collection (get taxonomy-tags artifact-record)) ERROR_DESCRIPTOR_INVALID)

    (ok true)
  )
)

(define-public (generate-audit-trail (artifact-id uint) (operation-type (string-ascii 32)) (audit-metadata (string-ascii 96)))
  (let
    (
      (artifact-record (unwrap! (map-get? quantum-artifact-registry { artifact-id: artifact-id }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (artifact-exists-in-registry artifact-id) ERROR_RECORD_NOT_FOUND)
    (asserts! (check-observer-access artifact-id tx-sender) ERROR_ACCESS_FORBIDDEN)
    (asserts! (> (len operation-type) u0) ERROR_DESCRIPTOR_INVALID)
    (asserts! (< (len operation-type) u33) ERROR_DESCRIPTOR_INVALID)
    (asserts! (> (len audit-metadata) u0) ERROR_DESCRIPTOR_INVALID)
    (asserts! (< (len audit-metadata) u97) ERROR_DESCRIPTOR_INVALID)

    (map-set access-control-matrix
      { artifact-id: artifact-id, observer-principal: tx-sender }
      { 
        access-granted: true,
        grantor-principal: tx-sender,
        grant-block-height: block-height
      }
    )

    (ok block-height)
  )
)

(define-public (execute-cryptographic-verification (artifact-id uint) (verification-token uint) (operation-label (string-ascii 32)))
  (let
    (
      (artifact-record (unwrap! (map-get? quantum-artifact-registry { artifact-id: artifact-id }) ERROR_RECORD_NOT_FOUND))
      (access-record (unwrap! (map-get? access-control-matrix { artifact-id: artifact-id, observer-principal: tx-sender }) ERROR_ACCESS_FORBIDDEN))
      (computed-hash (+ artifact-id block-height (get metric-magnitude artifact-record)))
    )
    (asserts! (artifact-exists-in-registry artifact-id) ERROR_RECORD_NOT_FOUND)
    (asserts! (check-observer-access artifact-id tx-sender) ERROR_ACCESS_FORBIDDEN)
    (asserts! (> (len operation-label) u0) ERROR_DESCRIPTOR_INVALID)
    (asserts! (< (len operation-label) u33) ERROR_DESCRIPTOR_INVALID)
    (asserts! (> verification-token u0) ERROR_TOKEN_MISMATCH)

    (asserts! (is-eq (mod computed-hash u1000) (mod verification-token u1000)) ERROR_TOKEN_MISMATCH)

    (map-set access-control-matrix
      { artifact-id: artifact-id, observer-principal: tx-sender }
      (merge access-record { grant-block-height: block-height })
    )

    (ok computed-hash)
  )
)

(define-public (nexus-authority-override (artifact-id uint) (replacement-guardian principal) (override-justification (string-ascii 64)))
  (let
    (
      (artifact-record (unwrap! (map-get? quantum-artifact-registry { artifact-id: artifact-id }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender NEXUS_AUTHORITY) ERROR_PERMISSION_DENIED)
    (asserts! (artifact-exists-in-registry artifact-id) ERROR_RECORD_NOT_FOUND)
    (asserts! (validate-principal-address replacement-guardian) ERROR_PRINCIPAL_INVALID)
    (asserts! (> (len override-justification) u0) ERROR_DESCRIPTOR_INVALID)
    (asserts! (< (len override-justification) u65) ERROR_DESCRIPTOR_INVALID)
    (asserts! (not (is-eq replacement-guardian (get guardian-principal artifact-record))) ERROR_TOKEN_MISMATCH)

    (map-set quantum-artifact-registry
      { artifact-id: artifact-id }
      (merge artifact-record { guardian-principal: replacement-guardian })
    )

    (map-set access-control-matrix
      { artifact-id: artifact-id, observer-principal: replacement-guardian }
      {
        access-granted: true,
        grantor-principal: NEXUS_AUTHORITY,
        grant-block-height: block-height
      }
    )
    (ok true)
  )
)

