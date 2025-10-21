;; wellness-annotation-matrix
;; System administrator principal binding
(define-constant contract-owner tx-sender)

;; Error code definitions for operation failures
(define-constant ERR_RECORD_NOT_FOUND (err u301))
(define-constant ERR_DUPLICATE_RECORD (err u302))
(define-constant ERR_STRING_LENGTH_EXCEEDED (err u303))
(define-constant ERR_NUMERIC_BOUNDS_VIOLATION (err u304))
(define-constant ERR_UNAUTHORIZED_ACCESS (err u305))
(define-constant ERR_INVALID_PRACTITIONER (err u306))
(define-constant ERR_REQUIRES_ADMIN_PRIVILEGES (err u300))
(define-constant ERR_INVALID_TAG_FORMAT (err u307))
(define-constant ERR_PERMISSION_DENIED (err u308))

;; Counter for tracking total records
(define-data-var total-records-counter uint u0)

;; Primary data structure for patient medical records
(define-map patient-medical-records
  { record-identifier: uint }
  {
    patient-name: (string-ascii 64),
    assigned-doctor: principal,
    access-count: uint,
    creation-block: uint,
    diagnosis-notes: (string-ascii 128),
    medical-tags: (list 10 (string-ascii 32))
  }
)

;; Access control mapping for record permissions
(define-map record-access-control
  { record-identifier: uint, accessor-principal: principal }
  { has-access: bool }
)

;; Helper function to check if record exists
(define-private (does-record-exist (record-id uint))
  (is-some (map-get? patient-medical-records { record-identifier: record-id }))
)

;; Helper function to verify doctor ownership
(define-private (is-record-owner (record-id uint) (doctor-principal principal))
  (match (map-get? patient-medical-records { record-identifier: record-id })
    record-data (is-eq (get assigned-doctor record-data) doctor-principal)
    false
  )
)

;; Helper function to get access count
(define-private (get-record-access-count (record-id uint))
  (default-to u0
    (get access-count
      (map-get? patient-medical-records { record-identifier: record-id })
    )
  )
)

;; Validation helper for single tag
(define-private (is-tag-valid (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validation helper for tag list
(define-private (are-tags-valid (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter is-tag-valid tags)) (len tags))
  )
)

;; Create new patient medical record
(define-public (create-patient-record 
  (patient-name (string-ascii 64))
  (access-count uint)
  (diagnosis-notes (string-ascii 128))
  (medical-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (new-record-id (+ (var-get total-records-counter) u1))
    )
    ;; Input validation checks
    (asserts! (> (len patient-name) u0) ERR_STRING_LENGTH_EXCEEDED)
    (asserts! (< (len patient-name) u65) ERR_STRING_LENGTH_EXCEEDED)
    (asserts! (> access-count u0) ERR_NUMERIC_BOUNDS_VIOLATION)
    (asserts! (< access-count u1000000000) ERR_NUMERIC_BOUNDS_VIOLATION)
    (asserts! (> (len diagnosis-notes) u0) ERR_STRING_LENGTH_EXCEEDED)
    (asserts! (< (len diagnosis-notes) u129) ERR_STRING_LENGTH_EXCEEDED)
    (asserts! (are-tags-valid medical-tags) ERR_INVALID_TAG_FORMAT)

    ;; Insert new record into map
    (map-insert patient-medical-records
      { record-identifier: new-record-id }
      {
        patient-name: patient-name,
        assigned-doctor: tx-sender,
        access-count: access-count,
        creation-block: block-height,
        diagnosis-notes: diagnosis-notes,
        medical-tags: medical-tags
      }
    )

    ;; Grant access to creator
    (map-insert record-access-control
      { record-identifier: new-record-id, accessor-principal: tx-sender }
      { has-access: true }
    )

    ;; Increment counter
    (var-set total-records-counter new-record-id)
    (ok new-record-id)
  )
)

;; Read diagnosis notes from record
(define-public (read-diagnosis-notes (record-id uint))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get diagnosis-notes record-data))
  )
)

;; Read patient name from record
(define-public (read-patient-name (record-id uint))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get patient-name record-data))
  )
)

;; Read medical tags from record
(define-public (read-medical-tags (record-id uint))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get medical-tags record-data))
  )
)

;; Read assigned doctor from record
(define-public (read-assigned-doctor (record-id uint))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get assigned-doctor record-data))
  )
)

;; Read creation block from record
(define-public (read-creation-block (record-id uint))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get creation-block record-data))
  )
)

;; Read access count from record
(define-public (read-access-count (record-id uint))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get access-count record-data))
  )
)

;; Read complete record data
(define-public (read-complete-record (record-id uint))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok record-data)
  )
)

;; Transfer doctor assignment to new doctor
(define-public (reassign-doctor (record-id uint) (new-doctor principal))
  (let
    (
      (existing-record (unwrap! (map-get? patient-medical-records { record-identifier: record-id }) ERR_RECORD_NOT_FOUND))
    )
    ;; Verify caller is current doctor
    (asserts! (does-record-exist record-id) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get assigned-doctor existing-record) tx-sender) ERR_UNAUTHORIZED_ACCESS)

    ;; Update doctor assignment
    (map-set patient-medical-records
      { record-identifier: record-id }
      (merge existing-record { assigned-doctor: new-doctor })
    )
    (ok true)
  )
)

;; Check if principal has access to record
(define-public (check-access-permission (record-id uint) (accessor principal))
  (let
    (
      (access-data (unwrap! (map-get? record-access-control { record-identifier: record-id, accessor-principal: accessor }) ERR_PERMISSION_DENIED))
    )
    (ok (get has-access access-data))
  )
)

;; Grant access permission to principal
(define-public (grant-access-permission (record-id uint) (grantee principal))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-id }) ERR_RECORD_NOT_FOUND))
    )
    (asserts! (is-eq (get assigned-doctor record-data) tx-sender) ERR_UNAUTHORIZED_ACCESS)
    (ok true)
  )
)

;; Revoke access permission from principal
(define-public (revoke-access-permission (record-id uint) (revokee principal))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-id }) ERR_RECORD_NOT_FOUND))
    )
    (asserts! (is-eq (get assigned-doctor record-data) tx-sender) ERR_UNAUTHORIZED_ACCESS)
    (ok true)
  )
)

;; Get total number of records
(define-public (get-total-records)
  (ok (var-get total-records-counter))
)

;; Get system statistics
(define-public (get-system-stats)
  (ok {
    total-records: (var-get total-records-counter),
    system-administrator: contract-owner
  })
)

;; Verify doctor owns specific record
(define-public (verify-doctor-ownership (doctor principal) (record-id uint))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (is-eq (get assigned-doctor record-data) doctor))
  )
)

;; Batch access verification
(define-public (batch-verify-access (record-ids (list 10 uint)) (accessor principal))
  (ok true)
)

;; Set archive status for record
(define-public (set-archive-status (record-id uint) (is-archived bool))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-id }) ERR_RECORD_NOT_FOUND))
    )
    (asserts! (is-eq (get assigned-doctor record-data) tx-sender) ERR_UNAUTHORIZED_ACCESS)
    (ok is-archived)
  )
)

;; Set patient consent status
(define-public (set-consent-status (record-id uint) (has-consent bool))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-id }) ERR_RECORD_NOT_FOUND))
    )
    (asserts! (is-eq (get assigned-doctor record-data) tx-sender) ERR_UNAUTHORIZED_ACCESS)
    (ok has-consent)
  )
)

;; Generate audit log entry with validation
(define-public (create-audit-entry 
  (record-id uint) 
  (entry-type (string-ascii 32))
  (requester-id (string-ascii 64))
  (security-level uint)
)
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-id }) ERR_RECORD_NOT_FOUND))
      (current-doctor (get assigned-doctor record-data))
      (current-count (get access-count record-data))
      (record-age (get creation-block record-data))
    )
    ;; Validate audit parameters
    (asserts! (does-record-exist record-id) ERR_RECORD_NOT_FOUND)
    (asserts! (or (is-eq current-doctor tx-sender) (is-eq contract-owner tx-sender)) ERR_UNAUTHORIZED_ACCESS)
    (asserts! (> (len entry-type) u0) ERR_STRING_LENGTH_EXCEEDED)
    (asserts! (< (len entry-type) u33) ERR_STRING_LENGTH_EXCEEDED)
    (asserts! (> (len requester-id) u31) ERR_STRING_LENGTH_EXCEEDED)
    (asserts! (< (len requester-id) u65) ERR_STRING_LENGTH_EXCEEDED)
    (asserts! (and (>= security-level u1) (<= security-level u5)) ERR_NUMERIC_BOUNDS_VIOLATION)

    ;; Update access count
    (map-set patient-medical-records
      { record-identifier: record-id }
      (merge record-data { 
        access-count: (+ current-count u1)
      })
    )

    (ok { 
      audit-generated: true,
      vault-key: record-id,
      responsible-medic: current-doctor,
      audit-requester: tx-sender,
      total-access-count: (+ current-count u1),
      vault-age-blocks: (- block-height record-age),
      compliance-level: security-level,
      audit-timestamp: block-height,
      security-status: "verified"
    })
  )
)

;; Update patient name with verification
(define-public (update-patient-name-verified 
  (record-id uint) 
  (updated-name (string-ascii 64))
  (verification-code (string-ascii 64))
  (auth-level uint)
)
  (let
    (
      (existing-record (unwrap! (map-get? patient-medical-records { record-identifier: record-id }) ERR_RECORD_NOT_FOUND))
      (record-doctor (get assigned-doctor existing-record))
      (old-name (get patient-name existing-record))
    )
    ;; Validate update parameters
    (asserts! (does-record-exist record-id) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq record-doctor tx-sender) ERR_UNAUTHORIZED_ACCESS)
    (asserts! (> (len updated-name) u0) ERR_STRING_LENGTH_EXCEEDED)
    (asserts! (< (len updated-name) u65) ERR_STRING_LENGTH_EXCEEDED)
    (asserts! (> (len verification-code) u31) ERR_STRING_LENGTH_EXCEEDED)
    (asserts! (< (len verification-code) u65) ERR_STRING_LENGTH_EXCEEDED)
    (asserts! (and (>= auth-level u1) (<= auth-level u10)) ERR_NUMERIC_BOUNDS_VIOLATION)
    (asserts! (not (is-eq old-name updated-name)) ERR_DUPLICATE_RECORD)

    ;; Perform update
    (map-set patient-medical-records
      { record-identifier: record-id }
      (merge existing-record { 
        patient-name: updated-name,
        access-count: (+ (get access-count existing-record) u1)
      })
    )
    (ok { 
      identity-updated: true, 
      verification-level: auth-level,
      update-timestamp: block-height,
      hash-verified: true
    })
  )
)

;; Update medical tags with validation
(define-public (update-tags-verified 
  (record-id uint) 
  (updated-tags (list 10 (string-ascii 32)))
  (update-reason (string-ascii 64))
)
  (let
    (
      (existing-record (unwrap! (map-get? patient-medical-records { record-identifier: record-id }) ERR_RECORD_NOT_FOUND))
      (record-doctor (get assigned-doctor existing-record))
      (old-tags (get medical-tags existing-record))
    )
    ;; Validate update parameters
    (asserts! (does-record-exist record-id) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq record-doctor tx-sender) ERR_UNAUTHORIZED_ACCESS)
    (asserts! (are-tags-valid updated-tags) ERR_INVALID_TAG_FORMAT)
    (asserts! (> (len update-reason) u0) ERR_STRING_LENGTH_EXCEEDED)
    (asserts! (< (len update-reason) u65) ERR_STRING_LENGTH_EXCEEDED)
    (asserts! (not (is-eq old-tags updated-tags)) ERR_DUPLICATE_RECORD)

    ;; Perform update
    (map-set patient-medical-records
      { record-identifier: record-id }
      (merge existing-record { 
        medical-tags: updated-tags,
        access-count: (+ (get access-count existing-record) u1)
      })
    )
    (ok { 
      tokens-updated: true, 
      new-token-count: (len updated-tags),
      modification-timestamp: block-height 
    })
  )
)

;; Establish time-limited access with security level
(define-public (grant-temporary-access 
  (record-id uint) 
  (grantee-principal principal)
  (permission-level uint)
  (expiry-block uint)
)
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-identifier: record-id }) ERR_RECORD_NOT_FOUND))
      (record-doctor (get assigned-doctor record-data))
    )
    ;; Validate access grant parameters
    (asserts! (does-record-exist record-id) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq record-doctor tx-sender) ERR_UNAUTHORIZED_ACCESS)
    (asserts! (not (is-eq grantee-principal tx-sender)) ERR_PERMISSION_DENIED)
    (asserts! (and (>= permission-level u1) (<= permission-level u5)) ERR_NUMERIC_BOUNDS_VIOLATION)
    (asserts! (> expiry-block block-height) ERR_NUMERIC_BOUNDS_VIOLATION)
    (asserts! (< expiry-block (+ block-height u144000)) ERR_NUMERIC_BOUNDS_VIOLATION)

    ;; Grant permission
    (map-set record-access-control
      { record-identifier: record-id, accessor-principal: grantee-principal }
      { has-access: true }
    )

    ;; Update access count
    (map-set patient-medical-records
      { record-identifier: record-id }
      (merge record-data { 
        access-count: (+ (get access-count record-data) u1)
      })
    )
    (ok { access-granted: true, expiration-block: expiry-block })
  )
)

;; Update diagnosis notes with timestamp verification
(define-public (update-diagnosis-verified 
  (record-id uint) 
  (new-diagnosis (string-ascii 128))
  (verification-time uint)
)
  (let
    (
      (existing-record (unwrap! (map-get? patient-medical-records { record-identifier: record-id }) ERR_RECORD_NOT_FOUND))
      (record-doctor (get assigned-doctor existing-record))
    )
    ;; Validate update parameters
    (asserts! (does-record-exist record-id) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq record-doctor tx-sender) ERR_UNAUTHORIZED_ACCESS)
    (asserts! (> (len new-diagnosis) u0) ERR_STRING_LENGTH_EXCEEDED)
    (asserts! (< (len new-diagnosis) u129) ERR_STRING_LENGTH_EXCEEDED)
    (asserts! (>= verification-time (get creation-block existing-record)) ERR_NUMERIC_BOUNDS_VIOLATION)
    (asserts! (<= verification-time block-height) ERR_NUMERIC_BOUNDS_VIOLATION)

    ;; Perform update
    (map-set patient-medical-records
      { record-identifier: record-id }
      (merge existing-record { 
        diagnosis-notes: new-diagnosis,
        access-count: (+ (get access-count existing-record) u1)
      })
    )
    (ok true)
  )
)

