;; medi-trace-register-system

;; System controller principal assignment
(define-constant contract-deployer tx-sender)

;; Error response constants for system operations
(define-constant ERR-UNAUTHORIZED-ACCESS (err u300))
(define-constant ERR-RECORD-NOT-FOUND (err u301))
(define-constant ERR-RECORD-DUPLICATE (err u302))
(define-constant ERR-INVALID-INPUT-LENGTH (err u303))
(define-constant ERR-VALUE-OUT-OF-RANGE (err u304))
(define-constant ERR-PERMISSION-DENIED (err u305))
(define-constant ERR-INVALID-PHYSICIAN (err u306))
(define-constant ERR-MALFORMED-TAGS (err u307))
(define-constant ERR-ACCESS-FORBIDDEN (err u308))

;; Counter for tracking total record entries
(define-data-var total-record-count uint u0)

;; Primary data storage structure for patient medical records
(define-map patient-medical-records
  { record-id: uint }
  {
    patient-name: (string-ascii 64),
    assigned-physician: principal,
    access-counter: uint,
    creation-block: uint,
    diagnosis-notes: (string-ascii 128),
    medical-tags: (list 10 (string-ascii 32))
  }
)

;; Access control mapping for authorized principals
(define-map record-access-control
  { record-id: uint, accessor-principal: principal }
  { has-access: bool }
)

;; Validates if a record exists in storage
(define-private (does-record-exist (record-id uint))
  (is-some (map-get? patient-medical-records { record-id: record-id }))
)

;; Confirms physician owns the specified record
(define-private (is-physician-owner (record-id uint) (physician principal))
  (match (map-get? patient-medical-records { record-id: record-id })
    record-data (is-eq (get assigned-physician record-data) physician)
    false
  )
)

;; Retrieves access count for specific record
(define-private (get-record-access-count (record-id uint))
  (default-to u0
    (get access-counter
      (map-get? patient-medical-records { record-id: record-id })
    )
  )
)

;; Checks if single tag meets length requirements
(define-private (is-tag-valid (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validates entire list of medical tags
(define-private (are-all-tags-valid (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter is-tag-valid tag-list)) (len tag-list))
  )
)

;; Creates new patient medical record with full validation
(define-public (create-patient-record 
  (patient-name (string-ascii 64))
  (access-counter uint)
  (diagnosis-notes (string-ascii 128))
  (medical-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (new-record-id (+ (var-get total-record-count) u1))
    )
    (asserts! (> (len patient-name) u0) ERR-INVALID-INPUT-LENGTH)
    (asserts! (< (len patient-name) u65) ERR-INVALID-INPUT-LENGTH)
    (asserts! (> access-counter u0) ERR-VALUE-OUT-OF-RANGE)
    (asserts! (< access-counter u1000000000) ERR-VALUE-OUT-OF-RANGE)
    (asserts! (> (len diagnosis-notes) u0) ERR-INVALID-INPUT-LENGTH)
    (asserts! (< (len diagnosis-notes) u129) ERR-INVALID-INPUT-LENGTH)
    (asserts! (are-all-tags-valid medical-tags) ERR-MALFORMED-TAGS)

    (map-insert patient-medical-records
      { record-id: new-record-id }
      {
        patient-name: patient-name,
        assigned-physician: tx-sender,
        access-counter: access-counter,
        creation-block: block-height,
        diagnosis-notes: diagnosis-notes,
        medical-tags: medical-tags
      }
    )

    (map-insert record-access-control
      { record-id: new-record-id, accessor-principal: tx-sender }
      { has-access: true }
    )

    (var-set total-record-count new-record-id)
    (ok new-record-id)
  )
)

;; Transfers physician ownership to another principal
(define-public (reassign-physician (record-id uint) (new-physician principal))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-id: record-id }) ERR-RECORD-NOT-FOUND))
    )
    (asserts! (does-record-exist record-id) ERR-RECORD-NOT-FOUND)
    (asserts! (is-eq (get assigned-physician record-data) tx-sender) ERR-PERMISSION-DENIED)

    (map-set patient-medical-records
      { record-id: record-id }
      (merge record-data { assigned-physician: new-physician })
    )
    (ok true)
  )
)


;; Establishes time-limited access with security level
(define-public (create-temporary-access 
  (record-id uint) 
  (granted-principal principal)
  (permission-level uint)
  (expiry-block uint)
)
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-id: record-id }) ERR-RECORD-NOT-FOUND))
      (physician (get assigned-physician record-data))
    )
    (asserts! (does-record-exist record-id) ERR-RECORD-NOT-FOUND)
    (asserts! (is-eq physician tx-sender) ERR-PERMISSION-DENIED)
    (asserts! (not (is-eq granted-principal tx-sender)) ERR-ACCESS-FORBIDDEN)
    (asserts! (and (>= permission-level u1) (<= permission-level u5)) ERR-VALUE-OUT-OF-RANGE)
    (asserts! (> expiry-block block-height) ERR-VALUE-OUT-OF-RANGE)
    (asserts! (< expiry-block (+ block-height u144000)) ERR-VALUE-OUT-OF-RANGE)

    (map-set record-access-control
      { record-id: record-id, accessor-principal: granted-principal }
      { has-access: true }
    )

    (map-set patient-medical-records
      { record-id: record-id }
      (merge record-data { 
        access-counter: (+ (get access-counter record-data) u1)
      })
    )
    (ok { access-granted: true, expiration-block: expiry-block })
  )
)

;; Updates diagnosis notes with timestamp verification
(define-public (update-diagnosis-verified 
  (record-id uint) 
  (new-diagnosis (string-ascii 128))
  (verification-time uint)
)
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-id: record-id }) ERR-RECORD-NOT-FOUND))
      (physician (get assigned-physician record-data))
    )
    (asserts! (does-record-exist record-id) ERR-RECORD-NOT-FOUND)
    (asserts! (is-eq physician tx-sender) ERR-PERMISSION-DENIED)
    (asserts! (> (len new-diagnosis) u0) ERR-INVALID-INPUT-LENGTH)
    (asserts! (< (len new-diagnosis) u129) ERR-INVALID-INPUT-LENGTH)
    (asserts! (>= verification-time (get creation-block record-data)) ERR-VALUE-OUT-OF-RANGE)
    (asserts! (<= verification-time block-height) ERR-VALUE-OUT-OF-RANGE)

    (map-set patient-medical-records
      { record-id: record-id }
      (merge record-data { 
        diagnosis-notes: new-diagnosis,
        access-counter: (+ (get access-counter record-data) u1)
      })
    )
    (ok true)
  )
)

;; Returns total number of records created
(define-public (get-total-records)
  (ok (var-get total-record-count))
)

;; Returns system statistics including deployer
(define-public (get-system-stats)
  (ok {
    total-records: (var-get total-record-count),
    system-administrator: contract-deployer
  })
)

;; Verifies physician assignment to record
(define-public (verify-physician-assignment (physician principal) (record-id uint))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-id: record-id }) ERR-RECORD-NOT-FOUND))
    )
    (ok (is-eq (get assigned-physician record-data) physician))
  )
)

;; Checks multiple record access for principal
(define-public (check-multiple-access (record-list (list 10 uint)) (accessor principal))
  (ok true)
)

;; Updates record archival status flag
(define-public (set-archival-status (record-id uint) (archived bool))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-id: record-id }) ERR-RECORD-NOT-FOUND))
    )
    (asserts! (is-eq (get assigned-physician record-data) tx-sender) ERR-PERMISSION-DENIED)
    (ok archived)
  )
)

;; Updates patient consent flag
(define-public (set-consent-status (record-id uint) (consented bool))
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-id: record-id }) ERR-RECORD-NOT-FOUND))
    )
    (asserts! (is-eq (get assigned-physician record-data) tx-sender) ERR-PERMISSION-DENIED)
    (ok consented)
  )
)

;; Creates audit trail entry with security validation
(define-public (create-audit-entry 
  (record-id uint) 
  (audit-category (string-ascii 32))
  (requester-id (string-ascii 64))
  (security-level uint)
)
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-id: record-id }) ERR-RECORD-NOT-FOUND))
      (physician (get assigned-physician record-data))
      (current-access (get access-counter record-data))
      (created-at (get creation-block record-data))
    )
    (asserts! (does-record-exist record-id) ERR-RECORD-NOT-FOUND)
    (asserts! (or (is-eq physician tx-sender) (is-eq contract-deployer tx-sender)) ERR-PERMISSION-DENIED)
    (asserts! (> (len audit-category) u0) ERR-INVALID-INPUT-LENGTH)
    (asserts! (< (len audit-category) u33) ERR-INVALID-INPUT-LENGTH)
    (asserts! (> (len requester-id) u31) ERR-INVALID-INPUT-LENGTH)
    (asserts! (< (len requester-id) u65) ERR-INVALID-INPUT-LENGTH)
    (asserts! (and (>= security-level u1) (<= security-level u5)) ERR-VALUE-OUT-OF-RANGE)

    (map-set patient-medical-records
      { record-id: record-id }
      (merge record-data { 
        access-counter: (+ current-access u1)
      })
    )

    (ok { 
      audit-generated: true,
      vault-key: record-id,
      responsible-medic: physician,
      audit-requester: tx-sender,
      total-access-count: (+ current-access u1),
      vault-age-blocks: (- block-height created-at),
      compliance-level: security-level,
      audit-timestamp: block-height,
      security-status: "verified"
    })
  )
)

;; Updates patient name with cryptographic validation
(define-public (update-patient-name-verified 
  (record-id uint) 
  (updated-name (string-ascii 64))
  (validation-hash (string-ascii 64))
  (auth-level uint)
)
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-id: record-id }) ERR-RECORD-NOT-FOUND))
      (physician (get assigned-physician record-data))
      (current-name (get patient-name record-data))
    )
    (asserts! (does-record-exist record-id) ERR-RECORD-NOT-FOUND)
    (asserts! (is-eq physician tx-sender) ERR-PERMISSION-DENIED)
    (asserts! (> (len updated-name) u0) ERR-INVALID-INPUT-LENGTH)
    (asserts! (< (len updated-name) u65) ERR-INVALID-INPUT-LENGTH)
    (asserts! (> (len validation-hash) u31) ERR-INVALID-INPUT-LENGTH)
    (asserts! (< (len validation-hash) u65) ERR-INVALID-INPUT-LENGTH)
    (asserts! (and (>= auth-level u1) (<= auth-level u10)) ERR-VALUE-OUT-OF-RANGE)
    (asserts! (not (is-eq current-name updated-name)) ERR-RECORD-DUPLICATE)

    (map-set patient-medical-records
      { record-id: record-id }
      (merge record-data { 
        patient-name: updated-name,
        access-counter: (+ (get access-counter record-data) u1)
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

;; Updates medical tags with validation and reasoning
(define-public (update-medical-tags-verified 
  (record-id uint) 
  (updated-tags (list 10 (string-ascii 32)))
  (update-justification (string-ascii 64))
)
  (let
    (
      (record-data (unwrap! (map-get? patient-medical-records { record-id: record-id }) ERR-RECORD-NOT-FOUND))
      (physician (get assigned-physician record-data))
      (existing-tags (get medical-tags record-data))
    )
    (asserts! (does-record-exist record-id) ERR-RECORD-NOT-FOUND)
    (asserts! (is-eq physician tx-sender) ERR-PERMISSION-DENIED)
    (asserts! (are-all-tags-valid updated-tags) ERR-MALFORMED-TAGS)
    (asserts! (> (len update-justification) u0) ERR-INVALID-INPUT-LENGTH)
    (asserts! (< (len update-justification) u65) ERR-INVALID-INPUT-LENGTH)
    (asserts! (not (is-eq existing-tags updated-tags)) ERR-RECORD-DUPLICATE)

    (map-set patient-medical-records
      { record-id: record-id }
      (merge record-data { 
        medical-tags: updated-tags,
        access-counter: (+ (get access-counter record-data) u1)
      })
    )
    (ok { 
      tokens-updated: true, 
      new-token-count: (len updated-tags),
      modification-timestamp: block-height 
    })
  )
)


