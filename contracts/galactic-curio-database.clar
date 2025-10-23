;; galactic-curio-database

;; Contract deployer principal
(define-constant CONTRACT_DEPLOYER tx-sender)

;; Global entity counter
(define-data-var entity-count uint u0)

;; Core entity repository
(define-map entity-repository
  { entity-id: uint }
  {
    entity-label: (string-ascii 64),
    custodian-addr: principal,
    mass-value: uint,
    block-recorded: uint,
    zone-origin: (string-ascii 32),
    metadata-notes: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)
;; Error responses for operation validation
(define-constant ERR_ENTITY_ABSENT (err u301))
(define-constant ERR_ENTITY_EXISTS (err u302))
(define-constant ERR_LABEL_INVALID (err u303))
(define-constant ERR_WEIGHT_BOUNDS (err u304))
(define-constant ERR_CUSTODIAN_INVALID (err u305))
(define-constant ERR_ZONE_INVALID (err u306))
(define-constant ERR_OPERATION_BLOCKED (err u307))
(define-constant ERR_VIEW_FORBIDDEN (err u308))
(define-constant ERR_TOKEN_FAILED (err u309))
(define-constant ERR_ADDRESS_MALFORMED (err u310))
(define-constant ERR_WATCHLIST_DUPLICATE (err u311))
(define-constant ERR_WATCHLIST_ABSENT (err u312))


;; Permission registry for entity viewing
(define-map view-permissions
  { entity-id: uint, observer-addr: principal }
  { 
    can-view: bool,
    granted-by: principal,
    granted-at: uint
  }
)

;; Custodian watchlist storage
(define-map custodian-watchlist
  { custodian-addr: principal, watched-entity: uint }
  {
    added-at: uint,
    updated-at: uint
  }
)

;; Validate tag format requirements
(define-private (valid-tag? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validate complete tag collection
(define-private (valid-tag-set? (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter valid-tag? tags)) (len tags))
  )
)

;; Check address validity
(define-private (valid-address? (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

;; Verify entity existence in repository
(define-private (entity-exists? (eid uint))
  (is-some (map-get? entity-repository { entity-id: eid }))
)

;; Check custodian authority for entity
(define-private (is-custodian? (eid uint) (addr principal))
  (match (map-get? entity-repository { entity-id: eid })
    entity-data (is-eq (get custodian-addr entity-data) addr)
    false
  )
)

;; Verify viewing permission status
(define-private (can-view-entity? (eid uint) (addr principal))
  (match (map-get? view-permissions { entity-id: eid, observer-addr: addr })
    perm-data (get can-view perm-data)
    false
  )
)

;; Check watchlist membership
(define-private (in-watchlist? (eid uint) (addr principal))
  (is-some (map-get? custodian-watchlist { custodian-addr: addr, watched-entity: eid }))
)

;; Transfer custodian rights
(define-public (transfer-custodian (eid uint) (new-custodian principal))
  (let
    (
      (entity-data (unwrap! (map-get? entity-repository { entity-id: eid }) ERR_ENTITY_ABSENT))
    )
    (asserts! (entity-exists? eid) ERR_ENTITY_ABSENT)
    (asserts! (is-custodian? eid tx-sender) ERR_CUSTODIAN_INVALID)
    (asserts! (not (is-eq new-custodian tx-sender)) ERR_TOKEN_FAILED)
    (asserts! (valid-address? new-custodian) ERR_ADDRESS_MALFORMED)

    (map-set entity-repository
      { entity-id: eid }
      (merge entity-data { custodian-addr: new-custodian })
    )

    (map-set view-permissions
      { entity-id: eid, observer-addr: new-custodian }
      {
        can-view: true,
        granted-by: tx-sender,
        granted-at: block-height
      }
    )
    (ok true)
  )
)

;; Administrative custodian override
(define-public (admin-transfer (eid uint) (new-custodian principal) (reason (string-ascii 64)))
  (let
    (
      (entity-data (unwrap! (map-get? entity-repository { entity-id: eid }) ERR_ENTITY_ABSENT))
    )
    (asserts! (is-eq tx-sender CONTRACT_DEPLOYER) ERR_CUSTODIAN_INVALID)
    (asserts! (entity-exists? eid) ERR_ENTITY_ABSENT)
    (asserts! (valid-address? new-custodian) ERR_ADDRESS_MALFORMED)
    (asserts! (> (len reason) u0) ERR_LABEL_INVALID)
    (asserts! (< (len reason) u65) ERR_LABEL_INVALID)
    (asserts! (not (is-eq new-custodian (get custodian-addr entity-data))) ERR_TOKEN_FAILED)

    (map-set entity-repository
      { entity-id: eid }
      (merge entity-data { custodian-addr: new-custodian })
    )

    (map-set view-permissions
      { entity-id: eid, observer-addr: new-custodian }
      {
        can-view: true,
        granted-by: CONTRACT_DEPLOYER,
        granted-at: block-height
      }
    )
    (ok true)
  )
)


;; Create new entity record
(define-public (register-entity (label (string-ascii 64)) (mass uint) (zone (string-ascii 32)) 
                                (notes (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (new-id (+ (var-get entity-count) u1))
    )
    (asserts! (> (len label) u0) ERR_LABEL_INVALID)
    (asserts! (< (len label) u65) ERR_LABEL_INVALID)
    (asserts! (> mass u0) ERR_WEIGHT_BOUNDS)
    (asserts! (< mass u1000000000) ERR_WEIGHT_BOUNDS)
    (asserts! (> (len zone) u0) ERR_ZONE_INVALID)
    (asserts! (< (len zone) u33) ERR_ZONE_INVALID)
    (asserts! (> (len notes) u0) ERR_LABEL_INVALID)
    (asserts! (< (len notes) u129) ERR_LABEL_INVALID)
    (asserts! (valid-tag-set? tags) ERR_LABEL_INVALID)

    (map-insert entity-repository
      { entity-id: new-id }
      {
        entity-label: label,
        custodian-addr: tx-sender,
        mass-value: mass,
        block-recorded: block-height,
        zone-origin: zone,
        metadata-notes: notes,
        classification-tags: tags
      }
    )

    (map-insert view-permissions
      { entity-id: new-id, observer-addr: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at: block-height
      }
    )

    (var-set entity-count new-id)
    (ok new-id)
  )
)

;; Update entity information
(define-public (update-entity (eid uint) (label (string-ascii 64)) (mass uint) 
                              (zone (string-ascii 32)) (notes (string-ascii 128)) 
                              (tags (list 10 (string-ascii 32))))
  (let
    (
      (entity-data (unwrap! (map-get? entity-repository { entity-id: eid }) ERR_ENTITY_ABSENT))
    )
    (asserts! (entity-exists? eid) ERR_ENTITY_ABSENT)
    (asserts! (is-eq (get custodian-addr entity-data) tx-sender) ERR_CUSTODIAN_INVALID)
    (asserts! (> (len label) u0) ERR_LABEL_INVALID)
    (asserts! (< (len label) u65) ERR_LABEL_INVALID)
    (asserts! (> mass u0) ERR_WEIGHT_BOUNDS)
    (asserts! (< mass u1000000000) ERR_WEIGHT_BOUNDS)
    (asserts! (> (len zone) u0) ERR_ZONE_INVALID)
    (asserts! (< (len zone) u33) ERR_ZONE_INVALID)
    (asserts! (> (len notes) u0) ERR_LABEL_INVALID)
    (asserts! (< (len notes) u129) ERR_LABEL_INVALID)
    (asserts! (valid-tag-set? tags) ERR_LABEL_INVALID)

    (map-set entity-repository
      { entity-id: eid }
      (merge entity-data { 
        entity-label: label, 
        mass-value: mass, 
        zone-origin: zone, 
        metadata-notes: notes, 
        classification-tags: tags 
      })
    )
    (ok true)
  )
)

;; Grant observation rights
(define-public (grant-viewer (eid uint) (observer principal))
  (let
    (
      (entity-data (unwrap! (map-get? entity-repository { entity-id: eid }) ERR_ENTITY_ABSENT))
    )
    (asserts! (entity-exists? eid) ERR_ENTITY_ABSENT)
    (asserts! (is-custodian? eid tx-sender) ERR_CUSTODIAN_INVALID)
    (asserts! (not (is-eq observer tx-sender)) ERR_TOKEN_FAILED)

    (map-set view-permissions
      { entity-id: eid, observer-addr: observer }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at: block-height
      }
    )
    (ok true)
  )
)

;; Revoke observation rights
(define-public (revoke-viewer (eid uint) (observer principal))
  (let
    (
      (entity-data (unwrap! (map-get? entity-repository { entity-id: eid }) ERR_ENTITY_ABSENT))
      (perm-data (unwrap! (map-get? view-permissions { entity-id: eid, observer-addr: observer }) ERR_CUSTODIAN_INVALID))
    )
    (asserts! (entity-exists? eid) ERR_ENTITY_ABSENT)
    (asserts! (is-custodian? eid tx-sender) ERR_CUSTODIAN_INVALID)
    (asserts! (not (is-eq observer tx-sender)) ERR_TOKEN_FAILED)

    (map-delete view-permissions { entity-id: eid, observer-addr: observer })

    (if (in-watchlist? eid observer)
      (map-delete custodian-watchlist { custodian-addr: observer, watched-entity: eid })
      true
    )
    (ok true)
  )
)

;; Add entity to personal watchlist
(define-public (add-to-watchlist (eid uint))
  (let
    (
      (entity-data (unwrap! (map-get? entity-repository { entity-id: eid }) ERR_ENTITY_ABSENT))
    )
    (asserts! (entity-exists? eid) ERR_ENTITY_ABSENT)
    (asserts! (can-view-entity? eid tx-sender) ERR_VIEW_FORBIDDEN)
    (asserts! (not (in-watchlist? eid tx-sender)) ERR_WATCHLIST_DUPLICATE)

    (map-insert custodian-watchlist
      { custodian-addr: tx-sender, watched-entity: eid }
      {
        added-at: block-height,
        updated-at: block-height
      }
    )
    (ok true)
  )
)

;; Validate entity data integrity
(define-public (verify-integrity (eid uint))
  (let
    (
      (entity-data (unwrap! (map-get? entity-repository { entity-id: eid }) ERR_ENTITY_ABSENT))
      (custodian-perm (map-get? view-permissions { entity-id: eid, observer-addr: (get custodian-addr entity-data) }))
    )
    (asserts! (entity-exists? eid) ERR_ENTITY_ABSENT)
    (asserts! (is-custodian? eid tx-sender) ERR_CUSTODIAN_INVALID)

    (asserts! (is-some custodian-perm) ERR_VIEW_FORBIDDEN)
    (asserts! (and (> (len (get entity-label entity-data)) u0) (< (len (get entity-label entity-data)) u65)) ERR_LABEL_INVALID)
    (asserts! (and (> (get mass-value entity-data) u0) (< (get mass-value entity-data) u1000000000)) ERR_WEIGHT_BOUNDS)
    (asserts! (and (> (len (get zone-origin entity-data)) u0) (< (len (get zone-origin entity-data)) u33)) ERR_ZONE_INVALID)
    (asserts! (and (> (len (get metadata-notes entity-data)) u0) (< (len (get metadata-notes entity-data)) u129)) ERR_LABEL_INVALID)
    (asserts! (valid-tag-set? (get classification-tags entity-data)) ERR_LABEL_INVALID)

    (ok true)
  )
)

;; Execute authentication challenge
(define-public (auth-challenge (eid uint) (code uint) (operation (string-ascii 32)))
  (let
    (
      (entity-data (unwrap! (map-get? entity-repository { entity-id: eid }) ERR_ENTITY_ABSENT))
      (perm-data (unwrap! (map-get? view-permissions { entity-id: eid, observer-addr: tx-sender }) ERR_VIEW_FORBIDDEN))
      (hash-result (+ eid block-height (get mass-value entity-data)))
    )
    (asserts! (entity-exists? eid) ERR_ENTITY_ABSENT)
    (asserts! (can-view-entity? eid tx-sender) ERR_VIEW_FORBIDDEN)
    (asserts! (> (len operation) u0) ERR_LABEL_INVALID)
    (asserts! (< (len operation) u33) ERR_LABEL_INVALID)
    (asserts! (> code u0) ERR_TOKEN_FAILED)

    (asserts! (is-eq (mod hash-result u1000) (mod code u1000)) ERR_TOKEN_FAILED)

    (map-set view-permissions
      { entity-id: eid, observer-addr: tx-sender }
      (merge perm-data { granted-at: block-height })
    )

    (ok hash-result)
  )
)

;; Log interaction for audit
(define-public (log-interaction (eid uint) (interaction-type (string-ascii 32)) (description (string-ascii 96)))
  (let
    (
      (entity-data (unwrap! (map-get? entity-repository { entity-id: eid }) ERR_ENTITY_ABSENT))
    )
    (asserts! (entity-exists? eid) ERR_ENTITY_ABSENT)
    (asserts! (can-view-entity? eid tx-sender) ERR_VIEW_FORBIDDEN)
    (asserts! (> (len interaction-type) u0) ERR_LABEL_INVALID)
    (asserts! (< (len interaction-type) u33) ERR_LABEL_INVALID)
    (asserts! (> (len description) u0) ERR_LABEL_INVALID)
    (asserts! (< (len description) u97) ERR_LABEL_INVALID)

    (map-set view-permissions
      { entity-id: eid, observer-addr: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at: block-height
      }
    )

    (ok block-height)
  )
)

