;; Flux-Guardian-Code

;; ----------------------------------------
;; Operational Status Indicators
;; ----------------------------------------
(define-constant ERR_ASSET_NOT_FOUND (err u301))
(define-constant ERR_ASSET_EXISTS (err u302))
(define-constant ERR_INVALID_DESIGNATION (err u303))
(define-constant ERR_MAGNITUDE_OUT_OF_BOUNDS (err u304))
(define-constant ERR_CALLER_NOT_AUTHORIZED (err u305))
(define-constant ERR_POSITION_MALFORMED (err u306))
(define-constant ERR_OPERATION_BLOCKED (err u307))
(define-constant ERR_ACCESS_DENIED (err u308))
(define-constant ERR_CHALLENGE_FAILED (err u309))
(define-constant ERR_ADDRESS_INVALID (err u310))
(define-constant ERR_ALREADY_SUBSCRIBED (err u311))
(define-constant ERR_SUBSCRIPTION_MISSING (err u312))

;; ----------------------------------------
;; Protocol Deployer Reference
;; ----------------------------------------
(define-constant DEPLOYER_PRINCIPAL tx-sender)

;; ----------------------------------------
;; Sequential Asset Counter
;; ----------------------------------------
(define-data-var asset-sequence uint u0)

;; ----------------------------------------
;; Catalog Tag Verification Helpers
;; ----------------------------------------

(define-private (tag-is-valid (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

(define-private (all-tags-valid (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter tag-is-valid tag-collection)) (len tag-collection))
  )
)

;; ----------------------------------------
;; Core Asset Catalog Structure
;; ----------------------------------------
(define-map orbital-assets
  { asset-ref: uint }
  {
    designation: (string-ascii 64),
    keeper-principal: principal,
    magnitude-value: uint,
    genesis-block: uint,
    position-vector: (string-ascii 32),
    annotation-text: (string-ascii 128),
    catalog-tags: (list 10 (string-ascii 32))
  }
)

;; ----------------------------------------
;; Observer Subscription Ledger
;; ----------------------------------------
(define-map observer-subscriptions
  { observer-principal: principal, target-asset: uint }
  {
    subscription-start: uint,
    last-interaction: uint
  }
)

;; ----------------------------------------
;; Access Grant Registry
;; ----------------------------------------
(define-map access-grants
  { asset-ref: uint, grantee-principal: principal }
  { 
    grant-active: bool,
    grantor-principal: principal,
    grant-block: uint
  }
)

;; ----------------------------------------
;; Internal State Verification Routines
;; ----------------------------------------

(define-private (asset-registered? (ref uint))
  (is-some (map-get? orbital-assets { asset-ref: ref }))
)

(define-private (caller-is-keeper? (ref uint) (caller principal))
  (match (map-get? orbital-assets { asset-ref: ref })
    asset-record (is-eq (get keeper-principal asset-record) caller)
    false
  )
)

(define-private (address-is-valid? (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

(define-private (caller-has-access? (ref uint) (caller principal))
  (match (map-get? access-grants { asset-ref: ref, grantee-principal: caller })
    grant-record (get grant-active grant-record)
    false
  )
)

(define-private (observer-subscribed? (ref uint) (observer principal))
  (is-some (map-get? observer-subscriptions { observer-principal: observer, target-asset: ref }))
)

;; ----------------------------------------
;; Public Query Interface
;; ----------------------------------------

(define-read-only (fetch-access-status (ref uint) (caller principal))
  (ok (caller-has-access? ref caller))
)

;; ----------------------------------------
;; Asset Catalog Submission Handler
;; ----------------------------------------

(define-public (submit-orbital-asset (designation (string-ascii 64)) (magnitude uint) (position (string-ascii 32)) 
                                     (annotation (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-ref (+ (var-get asset-sequence) u1))
    )
    (asserts! (> (len designation) u0) ERR_INVALID_DESIGNATION)
    (asserts! (< (len designation) u65) ERR_INVALID_DESIGNATION)
    (asserts! (> magnitude u0) ERR_MAGNITUDE_OUT_OF_BOUNDS)
    (asserts! (< magnitude u1000000000) ERR_MAGNITUDE_OUT_OF_BOUNDS)
    (asserts! (> (len position) u0) ERR_POSITION_MALFORMED)
    (asserts! (< (len position) u33) ERR_POSITION_MALFORMED)
    (asserts! (> (len annotation) u0) ERR_INVALID_DESIGNATION)
    (asserts! (< (len annotation) u129) ERR_INVALID_DESIGNATION)
    (asserts! (all-tags-valid tags) ERR_INVALID_DESIGNATION)

    (map-insert orbital-assets
      { asset-ref: next-ref }
      {
        designation: designation,
        keeper-principal: tx-sender,
        magnitude-value: magnitude,
        genesis-block: block-height,
        position-vector: position,
        annotation-text: annotation,
        catalog-tags: tags
      }
    )
    (map-insert access-grants
      { asset-ref: next-ref, grantee-principal: tx-sender }
      { 
        grant-active: true,
        grantor-principal: tx-sender,
        grant-block: block-height
      }
    )
    (var-set asset-sequence next-ref)
    (ok next-ref)
  )
)

;; ----------------------------------------
;; Asset Record Revision Handler
;; ----------------------------------------

(define-public (revise-asset-record (ref uint) (new-designation (string-ascii 64)) (new-magnitude uint) 
                                    (new-position (string-ascii 32)) (new-annotation (string-ascii 128)) 
                                    (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (asset-record (unwrap! (map-get? orbital-assets { asset-ref: ref }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (asset-registered? ref) ERR_ASSET_NOT_FOUND)
    (asserts! (is-eq (get keeper-principal asset-record) tx-sender) ERR_CALLER_NOT_AUTHORIZED)
    (asserts! (> (len new-designation) u0) ERR_INVALID_DESIGNATION)
    (asserts! (< (len new-designation) u65) ERR_INVALID_DESIGNATION)
    (asserts! (> new-magnitude u0) ERR_MAGNITUDE_OUT_OF_BOUNDS)
    (asserts! (< new-magnitude u1000000000) ERR_MAGNITUDE_OUT_OF_BOUNDS)
    (asserts! (> (len new-position) u0) ERR_POSITION_MALFORMED)
    (asserts! (< (len new-position) u33) ERR_POSITION_MALFORMED)
    (asserts! (> (len new-annotation) u0) ERR_INVALID_DESIGNATION)
    (asserts! (< (len new-annotation) u129) ERR_INVALID_DESIGNATION)
    (asserts! (all-tags-valid new-tags) ERR_INVALID_DESIGNATION)

    (map-set orbital-assets
      { asset-ref: ref }
      (merge asset-record { 
        designation: new-designation, 
        magnitude-value: new-magnitude, 
        position-vector: new-position, 
        annotation-text: new-annotation, 
        catalog-tags: new-tags 
      })
    )
    (ok true)
  )
)

;; ----------------------------------------
;; Keeper Reassignment Handler
;; ----------------------------------------

(define-public (reassign-keeper (ref uint) (successor principal))
  (let
    (
      (asset-record (unwrap! (map-get? orbital-assets { asset-ref: ref }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (asset-registered? ref) ERR_ASSET_NOT_FOUND)
    (asserts! (caller-is-keeper? ref tx-sender) ERR_CALLER_NOT_AUTHORIZED)
    (asserts! (not (is-eq successor tx-sender)) ERR_CHALLENGE_FAILED)
    (asserts! (address-is-valid? successor) ERR_ADDRESS_INVALID)

    (map-set orbital-assets
      { asset-ref: ref }
      (merge asset-record { keeper-principal: successor })
    )
    (map-set access-grants
      { asset-ref: ref, grantee-principal: successor }
      {
        grant-active: true,
        grantor-principal: tx-sender,
        grant-block: block-height
      }
    )
    (ok true)
  )
)

;; ----------------------------------------
;; Access Authorization Handler
;; ----------------------------------------

(define-public (authorize-access (ref uint) (beneficiary principal))
  (let
    (
      (asset-record (unwrap! (map-get? orbital-assets { asset-ref: ref }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (asset-registered? ref) ERR_ASSET_NOT_FOUND)
    (asserts! (caller-is-keeper? ref tx-sender) ERR_CALLER_NOT_AUTHORIZED)
    (asserts! (not (is-eq beneficiary tx-sender)) ERR_CHALLENGE_FAILED)

    (map-set access-grants
      { asset-ref: ref, grantee-principal: beneficiary }
      { 
        grant-active: true,
        grantor-principal: tx-sender,
        grant-block: block-height
      }
    )
    (ok true)
  )
)

;; ----------------------------------------
;; Access Termination Handler
;; ----------------------------------------

(define-public (terminate-access (ref uint) (subject principal))
  (let
    (
      (asset-record (unwrap! (map-get? orbital-assets { asset-ref: ref }) ERR_ASSET_NOT_FOUND))
      (grant-record (unwrap! (map-get? access-grants { asset-ref: ref, grantee-principal: subject }) ERR_CALLER_NOT_AUTHORIZED))
    )
    (asserts! (asset-registered? ref) ERR_ASSET_NOT_FOUND)
    (asserts! (caller-is-keeper? ref tx-sender) ERR_CALLER_NOT_AUTHORIZED)
    (asserts! (not (is-eq subject tx-sender)) ERR_CHALLENGE_FAILED)

    (map-delete access-grants { asset-ref: ref, grantee-principal: subject })
    (if (observer-subscribed? ref subject)
      (map-delete observer-subscriptions { observer-principal: subject, target-asset: ref })
      true
    )
    (ok true)
  )
)

;; ----------------------------------------
;; Observer Subscription Handler
;; ----------------------------------------

(define-public (subscribe-to-asset (ref uint))
  (let
    (
      (asset-record (unwrap! (map-get? orbital-assets { asset-ref: ref }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (asset-registered? ref) ERR_ASSET_NOT_FOUND)
    (asserts! (caller-has-access? ref tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (observer-subscribed? ref tx-sender)) ERR_ALREADY_SUBSCRIBED)

    (map-insert observer-subscriptions
      { observer-principal: tx-sender, target-asset: ref }
      {
        subscription-start: block-height,
        last-interaction: block-height
      }
    )
    (ok true)
  )
)

;; ----------------------------------------
;; Asset Coherence Verification Handler
;; ----------------------------------------

(define-public (verify-asset-coherence (ref uint))
  (let
    (
      (asset-record (unwrap! (map-get? orbital-assets { asset-ref: ref }) ERR_ASSET_NOT_FOUND))
      (keeper-grant (map-get? access-grants { asset-ref: ref, grantee-principal: (get keeper-principal asset-record) }))
    )
    (asserts! (asset-registered? ref) ERR_ASSET_NOT_FOUND)
    (asserts! (caller-is-keeper? ref tx-sender) ERR_CALLER_NOT_AUTHORIZED)
    (asserts! (is-some keeper-grant) ERR_ACCESS_DENIED)
    (asserts! (and (> (len (get designation asset-record)) u0) (< (len (get designation asset-record)) u65)) ERR_INVALID_DESIGNATION)
    (asserts! (and (> (get magnitude-value asset-record) u0) (< (get magnitude-value asset-record) u1000000000)) ERR_MAGNITUDE_OUT_OF_BOUNDS)
    (asserts! (and (> (len (get position-vector asset-record)) u0) (< (len (get position-vector asset-record)) u33)) ERR_POSITION_MALFORMED)
    (asserts! (and (> (len (get annotation-text asset-record)) u0) (< (len (get annotation-text asset-record)) u129)) ERR_INVALID_DESIGNATION)
    (asserts! (all-tags-valid (get catalog-tags asset-record)) ERR_INVALID_DESIGNATION)
    (ok true)
  )
)

;; ----------------------------------------
;; Cryptographic Handshake Handler
;; ----------------------------------------

(define-public (execute-handshake (ref uint) (nonce uint) (operation-code (string-ascii 32)))
  (let
    (
      (asset-record (unwrap! (map-get? orbital-assets { asset-ref: ref }) ERR_ASSET_NOT_FOUND))
      (grant-record (unwrap! (map-get? access-grants { asset-ref: ref, grantee-principal: tx-sender }) ERR_ACCESS_DENIED))
      (digest (+ ref block-height (get magnitude-value asset-record)))
    )
    (asserts! (asset-registered? ref) ERR_ASSET_NOT_FOUND)
    (asserts! (caller-has-access? ref tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> (len operation-code) u0) ERR_INVALID_DESIGNATION)
    (asserts! (< (len operation-code) u33) ERR_INVALID_DESIGNATION)
    (asserts! (> nonce u0) ERR_CHALLENGE_FAILED)
    (asserts! (is-eq (mod digest u1000) (mod nonce u1000)) ERR_CHALLENGE_FAILED)

    (map-set access-grants
      { asset-ref: ref, grantee-principal: tx-sender }
      (merge grant-record { grant-block: block-height })
    )
    (ok digest)
  )
)

;; ----------------------------------------
;; Activity Chronicle Handler
;; ----------------------------------------

(define-public (chronicle-activity (ref uint) (event-type (string-ascii 32)) (event-details (string-ascii 96)))
  (let
    (
      (asset-record (unwrap! (map-get? orbital-assets { asset-ref: ref }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (asset-registered? ref) ERR_ASSET_NOT_FOUND)
    (asserts! (caller-has-access? ref tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> (len event-type) u0) ERR_INVALID_DESIGNATION)
    (asserts! (< (len event-type) u33) ERR_INVALID_DESIGNATION)
    (asserts! (> (len event-details) u0) ERR_INVALID_DESIGNATION)
    (asserts! (< (len event-details) u97) ERR_INVALID_DESIGNATION)

    (map-set access-grants
      { asset-ref: ref, grantee-principal: tx-sender }
      { 
        grant-active: true,
        grantor-principal: tx-sender,
        grant-block: block-height
      }
    )
    (ok block-height)
  )
)

;; ----------------------------------------
;; Deployer Override Handler
;; ----------------------------------------

(define-public (deployer-reassign-keeper (ref uint) (new-keeper principal) (justification (string-ascii 64)))
  (let
    (
      (asset-record (unwrap! (map-get? orbital-assets { asset-ref: ref }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender DEPLOYER_PRINCIPAL) ERR_CALLER_NOT_AUTHORIZED)
    (asserts! (asset-registered? ref) ERR_ASSET_NOT_FOUND)
    (asserts! (address-is-valid? new-keeper) ERR_ADDRESS_INVALID)
    (asserts! (> (len justification) u0) ERR_INVALID_DESIGNATION)
    (asserts! (< (len justification) u65) ERR_INVALID_DESIGNATION)
    (asserts! (not (is-eq new-keeper (get keeper-principal asset-record))) ERR_CHALLENGE_FAILED)

    (map-set orbital-assets
      { asset-ref: ref }
      (merge asset-record { keeper-principal: new-keeper })
    )
    (map-set access-grants
      { asset-ref: ref, grantee-principal: new-keeper }
      {
        grant-active: true,
        grantor-principal: DEPLOYER_PRINCIPAL,
        grant-block: block-height
      }
    )
    (ok true)
  )
)


