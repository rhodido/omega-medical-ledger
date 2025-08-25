;; OmegaMedicalLedger
;;
;; Core system initialization and configuration parameters
(define-constant chain-supervisor tx-sender)

;; System response indicators for various operational states
(define-constant ERR_SUPERVISOR_ONLY (err u300))
(define-constant ERR_RECORD_NOT_FOUND (err u301))
(define-constant ERR_RECORD_EXISTS (err u302))
(define-constant ERR_INVALID_HASH (err u303))
(define-constant ERR_DATA_TOO_LARGE (err u304))
(define-constant ERR_UNAUTHORIZED_ACCESS (err u305))
(define-constant ERR_UNKNOWN_PRACTITIONER (err u306))
(define-constant ERR_INVALID_CLASSIFICATION (err u307))
(define-constant ERR_PERMISSION_DENIED (err u308))

;; Global tracking variable for sequential record numbering
(define-data-var total-records-stored uint u0)

;; Primary medical record storage architecture
(define-map medical-record-vault
  { record-index: uint }
  {
    patient-code: (string-ascii 64),
    practitioner-wallet: principal,
    content-size: uint,
    creation-block: uint,
    medical-notes: (string-ascii 128),
    record-tags: (list 10 (string-ascii 32))
  }
)

;; Access control management for record permissions
(define-map access-control-matrix
  { record-index: uint, accessor-wallet: principal }
  { has-permission: bool }
)

;; Internal validation function for individual classification tags
(define-private (is-tag-valid (classification-tag (string-ascii 32)))
  (and 
    (> (len classification-tag) u0)
    (< (len classification-tag) u33)
  )
)

;; Comprehensive validation for complete tag collection
(define-private (validate-tag-list (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter is-tag-valid tag-collection)) (len tag-collection))
  )
)

;; Verification function to check if medical record exists in system
(define-private (record-exists? (record-index uint))
  (is-some (map-get? medical-record-vault { record-index: record-index }))
)

;; Authority verification for practitioner ownership
(define-private (verify-practitioner-ownership? (record-index uint) (practitioner-wallet principal))
  (match (map-get? medical-record-vault { record-index: record-index })
    record-data (is-eq (get practitioner-wallet record-data) practitioner-wallet)
    false
  )
)

;; Content size retrieval utility function
(define-private (get-content-size (record-index uint))
  (default-to u0
    (get content-size
      (map-get? medical-record-vault { record-index: record-index })
    )
  )
)

;; Primary function for creating new medical records in the system
(define-public (create-medical-record 
  (patient-code (string-ascii 64))
  (content-size uint)
  (medical-notes (string-ascii 128))
  (record-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (new-record-index (+ (var-get total-records-stored) u1))
    )
    ;; Comprehensive input validation sequence
    (asserts! (> (len patient-code) u0) ERR_INVALID_HASH)
    (asserts! (< (len patient-code) u65) ERR_INVALID_HASH)
    (asserts! (> content-size u0) ERR_DATA_TOO_LARGE)
    (asserts! (< content-size u1000000000) ERR_DATA_TOO_LARGE)
    (asserts! (> (len medical-notes) u0) ERR_INVALID_HASH)
    (asserts! (< (len medical-notes) u129) ERR_INVALID_HASH)
    (asserts! (validate-tag-list record-tags) ERR_INVALID_CLASSIFICATION)

    ;; Store medical record in primary vault
    (map-insert medical-record-vault
      { record-index: new-record-index }
      {
        patient-code: patient-code,
        practitioner-wallet: tx-sender,
        content-size: content-size,
        creation-block: block-height,
        medical-notes: medical-notes,
        record-tags: record-tags
      }
    )

    ;; Grant initial access permission to creating practitioner
    (map-insert access-control-matrix
      { record-index: new-record-index, accessor-wallet: tx-sender }
      { has-permission: true }
    )

    ;; Update global record counter
    (var-set total-records-stored new-record-index)
    (ok new-record-index)
  )
)

;; Function to transfer practitioner ownership of existing medical record
(define-public (transfer-record-ownership (record-index uint) (new-practitioner-wallet principal))
  (let
    (
      (current-record-data (unwrap! (map-get? medical-record-vault { record-index: record-index }) ERR_RECORD_NOT_FOUND))
    )
    ;; Validate record existence and ownership authority
    (asserts! (record-exists? record-index) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get practitioner-wallet current-record-data) tx-sender) ERR_UNAUTHORIZED_ACCESS)

    ;; Update practitioner association in record
    (map-set medical-record-vault
      { record-index: record-index }
      (merge current-record-data { practitioner-wallet: new-practitioner-wallet })
    )
    (ok true)
  )
)

;; Function to retrieve classification tags for specified medical record
(define-public (get-record-classifications (record-index uint))
  (let
    (
      (record-data (unwrap! (map-get? medical-record-vault { record-index: record-index }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get record-tags record-data))
  )
)

;; Function to obtain practitioner information for specific record
(define-public (get-record-practitioner (record-index uint))
  (let
    (
      (record-data (unwrap! (map-get? medical-record-vault { record-index: record-index }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get practitioner-wallet record-data))
  )
)

;; Function to retrieve creation timestamp of medical record
(define-public (get-record-creation-time (record-index uint))
  (let
    (
      (record-data (unwrap! (map-get? medical-record-vault { record-index: record-index }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get creation-block record-data))
  )
)

;; Function to return total count of records stored in system
(define-public (get-total-record-count)
  (ok (var-get total-records-stored))
)

;; Function to retrieve content size information for specific record
(define-public (get-record-size (record-index uint))
  (let
    (
      (record-data (unwrap! (map-get? medical-record-vault { record-index: record-index }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get content-size record-data))
  )
)

;; Function to obtain medical notes associated with record
(define-public (get-medical-notes (record-index uint))
  (let
    (
      (record-data (unwrap! (map-get? medical-record-vault { record-index: record-index }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get medical-notes record-data))
  )
)

;; Function to check access permissions for specific user and record
(define-public (check-access-permission (record-index uint) (accessor-wallet principal))
  (let
    (
      (permission-data (unwrap! (map-get? access-control-matrix { record-index: record-index, accessor-wallet: accessor-wallet }) ERR_PERMISSION_DENIED))
    )
    (ok (get has-permission permission-data))
  )
)

;; Comprehensive function to update existing medical record metadata
(define-public (modify-record-data 
  (record-index uint)
  (updated-patient-code (string-ascii 64))
  (updated-content-size uint)
  (updated-medical-notes (string-ascii 128))
  (updated-record-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (existing-record-data (unwrap! (map-get? medical-record-vault { record-index: record-index }) ERR_RECORD_NOT_FOUND))
    )
    ;; Validate record existence and practitioner authorization
    (asserts! (record-exists? record-index) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get practitioner-wallet existing-record-data) tx-sender) ERR_UNAUTHORIZED_ACCESS)
    (asserts! (> (len updated-patient-code) u0) ERR_INVALID_HASH)
    (asserts! (< (len updated-patient-code) u65) ERR_INVALID_HASH)
    (asserts! (> updated-content-size u0) ERR_DATA_TOO_LARGE)
    (asserts! (< updated-content-size u1000000000) ERR_DATA_TOO_LARGE)
    (asserts! (> (len updated-medical-notes) u0) ERR_INVALID_HASH)
    (asserts! (< (len updated-medical-notes) u129) ERR_INVALID_HASH)
    (asserts! (validate-tag-list updated-record-tags) ERR_INVALID_CLASSIFICATION)

    ;; Apply updates to medical record
    (map-set medical-record-vault
      { record-index: record-index }
      (merge existing-record-data { 
        patient-code: updated-patient-code, 
        content-size: updated-content-size, 
        medical-notes: updated-medical-notes, 
        record-tags: updated-record-tags 
      })
    )
    (ok true)
  )
)

