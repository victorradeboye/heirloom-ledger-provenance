;; Blockchain Treasure Proof: Digital Provenance Blockchain

;; This framework enables trusted certification of digital assets through
;; a decentralized network of qualified authenticators.

;; =========================================================
;; Section 1: Administrative Constants and Variables
;; =========================================================

;; The sovereign administrator of this framework - set to contract deployer
(define-constant nexus-governor tx-sender)

;; Tracks the complete volume of heirlooms in the framework
(define-data-var heirloom-ledger-volume uint u0)

;; =========================================================
;; Section 2: Data Organization Architecture
;; =========================================================

;; Primary heirloom data repository
(define-map heirloom-repository
  { item-serial: uint }
  {
    item-label: (string-ascii 64),
    custodian: principal,
    measurement: uint,
    inscription-height: uint,
    item-description: (string-ascii 128),
    item-classifications: (list 10 (string-ascii 32))
  }
)

;; Registry of expert appraisers authorized to authenticate heirlooms
(define-map appraiser-directory
  { evaluator: principal }
  { certification-status: bool }
)

;; Historical record of heirloom authentications
(define-map authentication-archive
  { item-serial: uint }
  {
    authentication-result: bool,
    authenticator: principal,
    authentication-height: uint,
    appraiser-notes: (string-ascii 256)
  }
)

;; Framework for managing visibility permissions of heirlooms
(define-map visibility-permissions
  { item-serial: uint, observer: principal }
  { observation-granted: bool }
)


;; =========================================================
;; Section 3: System Response Codes
;; =========================================================

(define-constant response-unauthorized-access (err u300))
(define-constant response-item-nonexistent (err u301))
(define-constant response-duplicate-item (err u302))
(define-constant response-invalid-item-label (err u303))
(define-constant response-improper-measurements (err u304))
(define-constant response-authority-lacking (err u305))
(define-constant response-transaction-disallowed (err u306))
(define-constant response-visibility-denied (err u307))
(define-constant response-classification-error (err u308))

;; =========================================================
;; Section 4: Utility Functions
;; =========================================================

;; Determines if a given item label meets system requirements
(define-private (validate-item-label (label (string-ascii 64)))
  (and
    (> (len label) u0)
    (< (len label) u65)
  )
)

;; Determines if an item description meets system requirements
(define-private (validate-item-description (description (string-ascii 128)))
  (and
    (> (len description) u0)
    (< (len description) u129)
  )
)

;; Determines measurement validity for an heirloom
(define-private (validate-item-measurement (size uint))
  (and
    (> size u0)
    (< size u1000000000)
  )
)

;; Retrieves the measurement value of an heirloom
(define-private (retrieve-item-measurement (item-serial uint))
  (default-to u0
    (get measurement
      (map-get? heirloom-repository { item-serial: item-serial })
    )
  )
)

;; Validates individual classification categories
(define-private (validate-classification (class-tag (string-ascii 32)))
  (and
    (> (len class-tag) u0)
    (< (len class-tag) u33)
  )
)

;; Ensures an entire classification list meets system requirements
(define-private (validate-classification-list (class-tags (list 10 (string-ascii 32))))
  (and
    (> (len class-tags) u0)
    (<= (len class-tags) u10)
    (is-eq (len (filter validate-classification class-tags)) (len class-tags))
  )
)

;; Confirms the existence of an item in the repository
(define-private (item-exists (item-serial uint))
  (is-some (map-get? heirloom-repository { item-serial: item-serial }))
)

;; Verifies if a user is the registered custodian of an heirloom
(define-private (is-item-custodian (item-serial uint) (entity principal))
  (match (map-get? heirloom-repository { item-serial: item-serial })
    repo-data (is-eq (get custodian repo-data) entity)
    false
  )
)

;; =========================================================
;; Section 5: Core Heirloom Management Functions
;; =========================================================

;; Creates a new entry in the heirloom repository
(define-public (inscribe-new-heirloom 
                (label (string-ascii 64)) 
                (size uint) 
                (description (string-ascii 128)) 
                (class-tags (list 10 (string-ascii 32))))
  (let
    (
      (new-serial (+ (var-get heirloom-ledger-volume) u1))
    )
    ;; Comprehensive validation of all input parameters
    (asserts! (validate-item-label label) response-invalid-item-label)
    (asserts! (validate-item-measurement size) response-improper-measurements)
    (asserts! (validate-item-description description) response-invalid-item-label)
    (asserts! (validate-classification-list class-tags) response-classification-error)

    ;; Establish the new heirloom record
    (map-insert heirloom-repository
      { item-serial: new-serial }
      {
        item-label: label,
        custodian: tx-sender,
        measurement: size,
        inscription-height: block-height,
        item-description: description,
        item-classifications: class-tags
      }
    )

    ;; Grant initial visibility access to the custodian
    (map-insert visibility-permissions
      { item-serial: new-serial, observer: tx-sender }
      { observation-granted: true }
    )

    ;; Update the volume counter
    (var-set heirloom-ledger-volume new-serial)

    ;; Return the newly assigned serial number
    (ok new-serial)
  )
)

;; =========================================================
;; Section 6: Heirloom Modification Functions
;; =========================================================

;; Transfers custodianship of an heirloom to another entity
(define-public (transfer-heirloom-custodianship (item-serial uint) (new-custodian principal))
  (let
    (
      (item-data (unwrap! (map-get? heirloom-repository { item-serial: item-serial }) response-item-nonexistent))
    )
    ;; Verify the item exists and caller has authority
    (asserts! (item-exists item-serial) response-item-nonexistent)
    (asserts! (is-eq (get custodian item-data) tx-sender) response-transaction-disallowed)

    ;; Update the repository with the new custodian
    (map-set heirloom-repository
      { item-serial: item-serial }
      (merge item-data { custodian: new-custodian })
    )

    (ok true)
  )
)

;; Updates the details of an existing heirloom
(define-public (amend-heirloom-record 
                (item-serial uint) 
                (revised-label (string-ascii 64)) 
                (revised-size uint) 
                (revised-description (string-ascii 128)) 
                (revised-classifications (list 10 (string-ascii 32))))
  (let
    (
      (item-data (unwrap! (map-get? heirloom-repository { item-serial: item-serial }) response-item-nonexistent))
    )
    ;; Validate item existence and authority
    (asserts! (item-exists item-serial) response-item-nonexistent)
    (asserts! (is-eq (get custodian item-data) tx-sender) response-transaction-disallowed)

    ;; Validate all modified data
    (asserts! (validate-item-label revised-label) response-invalid-item-label)
    (asserts! (validate-item-measurement revised-size) response-improper-measurements)
    (asserts! (validate-item-description revised-description) response-invalid-item-label)
    (asserts! (validate-classification-list revised-classifications) response-classification-error)

    ;; Update the heirloom record with revised information
    (map-set heirloom-repository
      { item-serial: item-serial }
      (merge item-data { 
        item-label: revised-label, 
        measurement: revised-size, 
        item-description: revised-description, 
        item-classifications: revised-classifications 
      })
    )

    (ok true)
  )
)

;; Permanently removes an heirloom from the repository
(define-public (expunge-heirloom-record (item-serial uint))
  (let
    (
      (item-data (unwrap! (map-get? heirloom-repository { item-serial: item-serial }) response-item-nonexistent))
    )
    ;; Confirm item exists and caller has proper authority
    (asserts! (item-exists item-serial) response-item-nonexistent)
    (asserts! (is-eq (get custodian item-data) tx-sender) response-transaction-disallowed)

    ;; Remove the heirloom from repository
    (map-delete heirloom-repository { item-serial: item-serial })

    (ok true)
  )
)

;; =========================================================
;; Section 7: Visibility and Access Management
;; =========================================================

;; Grants visibility permission to another entity
(define-public (grant-heirloom-visibility (item-serial uint) (observer principal))
  (let
    (
      (item-data (unwrap! (map-get? heirloom-repository { item-serial: item-serial }) response-item-nonexistent))
    )
    ;; Verify the item exists and caller has authority
    (asserts! (item-exists item-serial) response-item-nonexistent)
    (asserts! (is-eq (get custodian item-data) tx-sender) response-transaction-disallowed)

    (ok true)
  )
)

;; Revokes visibility permission from an entity
(define-public (revoke-heirloom-visibility (item-serial uint) (observer principal))
  (let
    (
      (item-data (unwrap! (map-get? heirloom-repository { item-serial: item-serial }) response-item-nonexistent))
    )
    ;; Verify item exists and caller has authority
    (asserts! (item-exists item-serial) response-item-nonexistent)
    (asserts! (is-eq (get custodian item-data) tx-sender) response-transaction-disallowed)
    (asserts! (not (is-eq observer tx-sender)) response-invalid-item-label) ;; Custodian can't revoke their own access

    ;; Remove visibility permission
    (map-delete visibility-permissions { item-serial: item-serial, observer: observer })

    (ok true)
  )
)

;; Retrieves heirloom information if visibility is permitted
(define-public (inspect-heirloom-record (item-serial uint))
  (let
    (
      (item-data (unwrap! (map-get? heirloom-repository { item-serial: item-serial }) response-item-nonexistent))
      (visibility-status (map-get? visibility-permissions { item-serial: item-serial, observer: tx-sender }))
    )
    ;; Confirm item exists
    (asserts! (item-exists item-serial) response-item-nonexistent)

    ;; Verify visibility permissions
    (asserts! (or 
                (is-eq (get custodian item-data) tx-sender)
                (is-some visibility-status)
                (and (is-some visibility-status) (get observation-granted (unwrap! visibility-status response-visibility-denied)))
              ) 
              response-visibility-denied)

    ;; Return the heirloom data if properly authorized
    (ok item-data)
  )
)

;; =========================================================
;; Section 8: Authentication Framework
;; =========================================================

;; Registers an authenticated evaluation of an heirloom
(define-public (authenticate-heirloom (item-serial uint) (evaluation-notes (string-ascii 256)))
  (let
    (
      (item-data (unwrap! (map-get? heirloom-repository { item-serial: item-serial }) response-item-nonexistent))
      (appraiser-credentials (unwrap! (map-get? appraiser-directory { evaluator: tx-sender }) response-transaction-disallowed))
    )
    ;; Verify item existence
    (asserts! (item-exists item-serial) response-item-nonexistent)

    ;; Confirm appraiser authorization
    (asserts! (get certification-status appraiser-credentials) response-transaction-disallowed)

    (ok true)
  )
)

