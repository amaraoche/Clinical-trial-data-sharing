;; title: research-data-manager  
;; version: 1.0.0
;; summary: Manages secure clinical trial data sharing
;; description: Handles trial data storage, access permissions, anonymization, and compliance

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u400))
(define-constant err-not-found (err u401))
(define-constant err-unauthorized (err u403))
(define-constant err-invalid-permission (err u404))
(define-constant err-not-anonymized (err u406))

;; Data Variables
(define-data-var total-trials uint u0)
(define-data-var total-researchers uint u0)
(define-data-var total-access-grants uint u0)
(define-data-var total-data-entries uint u0)

;; Data Maps
(define-map clinical-trials
  uint
  {
    trial-name: (string-ascii 100),
    sponsor: principal,
    start-date: uint,
    end-date: uint,
    trial-phase: uint,
    is-active: bool,
    is-anonymized: bool,
    compliance-verified: bool
  }
)

(define-map researchers
  principal
  {
    organization-name: (string-ascii 100),
    registered-at: uint,
    clearance-level: uint,
    is-verified: bool,
    total-trials-accessed: uint
  }
)

(define-map trial-data
  { trial-id: uint, entry-id: uint }
  {
    data-hash: (buff 32),
    entry-type: (string-ascii 30),
    timestamp: uint,
    anonymized: bool,
    data-category: (string-ascii 50)
  }
)

(define-map trial-entry-count uint uint)

(define-map access-permissions
  { trial-id: uint, researcher: principal }
  {
    granted-by: principal,
    granted-at: uint,
    permission-level: uint,
    expiry-block: uint,
    is-active: bool
  }
)

(define-map access-logs
  { trial-id: uint, researcher: principal, access-id: uint }
  {
    accessed-at: uint,
    access-type: (string-ascii 20),
    data-entries-accessed: uint
  }
)

(define-map researcher-access-count { trial-id: uint, researcher: principal } uint)

(define-map collaboration-requests
  { trial-id: uint, requester: principal }
  {
    requested-at: uint,
    justification: (string-ascii 200),
    status: (string-ascii 15),
    reviewed-at: (optional uint)
  }
)

(define-map compliance-checks
  { trial-id: uint, check-id: uint }
  {
    check-type: (string-ascii 30),
    performed-at: uint,
    performed-by: principal,
    passed: bool,
    notes: (string-ascii 150)
  }
)

(define-map trial-compliance-count uint uint)

;; Public Functions

(define-public (register-trial
    (trial-name (string-ascii 100))
    (trial-phase uint)
    (start-date uint)
    (end-date uint))
  (let
    ((trial-id (var-get total-trials)))
    (asserts! (<= trial-phase u4) err-invalid-permission)
    (map-set clinical-trials trial-id {
      trial-name: trial-name,
      sponsor: tx-sender,
      start-date: start-date,
      end-date: end-date,
      trial-phase: trial-phase,
      is-active: true,
      is-anonymized: false,
      compliance-verified: false
    })
    (var-set total-trials (+ trial-id u1))
    (ok trial-id)
  )
)

(define-public (register-researcher
    (organization-name (string-ascii 100))
    (clearance-level uint))
  (begin
    (asserts! (<= clearance-level u5) err-invalid-permission)
    (map-set researchers tx-sender {
      organization-name: organization-name,
      registered-at: block-height,
      clearance-level: clearance-level,
      is-verified: false,
      total-trials-accessed: u0
    })
    (var-set total-researchers (+ (var-get total-researchers) u1))
    (ok true)
  )
)

(define-public (verify-researcher (researcher principal))
  (let
    ((researcher-data (unwrap! (map-get? researchers researcher) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set researchers researcher
      (merge researcher-data { is-verified: true }))
    (ok true)
  )
)

(define-public (add-trial-data
    (trial-id uint)
    (data-hash (buff 32))
    (entry-type (string-ascii 30))
    (data-category (string-ascii 50))
    (anonymized bool))
  (let
    (
      (trial-info (unwrap! (map-get? clinical-trials trial-id) err-not-found))
      (entry-id (default-to u0 (map-get? trial-entry-count trial-id)))
    )
    (asserts! (is-eq tx-sender (get sponsor trial-info)) err-unauthorized)
    (map-set trial-data
      { trial-id: trial-id, entry-id: entry-id }
      {
        data-hash: data-hash,
        entry-type: entry-type,
        timestamp: block-height,
        anonymized: anonymized,
        data-category: data-category
      })
    (map-set trial-entry-count trial-id (+ entry-id u1))
    (var-set total-data-entries (+ (var-get total-data-entries) u1))
    (ok entry-id)
  )
)

(define-public (mark-trial-anonymized (trial-id uint))
  (let
    ((trial-info (unwrap! (map-get? clinical-trials trial-id) err-not-found)))
    (asserts! (is-eq tx-sender (get sponsor trial-info)) err-unauthorized)
    (map-set clinical-trials trial-id
      (merge trial-info { is-anonymized: true }))
    (ok true)
  )
)

(define-public (request-access
    (trial-id uint)
    (justification (string-ascii 200)))
  (let
    (
      (researcher-data (unwrap! (map-get? researchers tx-sender) err-not-found))
      (trial-info (unwrap! (map-get? clinical-trials trial-id) err-not-found))
    )
    (asserts! (get is-verified researcher-data) err-unauthorized)
    (asserts! (get is-anonymized trial-info) err-not-anonymized)
    (map-set collaboration-requests
      { trial-id: trial-id, requester: tx-sender }
      {
        requested-at: block-height,
        justification: justification,
        status: "pending",
        reviewed-at: none
      })
    (ok true)
  )
)

(define-public (grant-access
    (trial-id uint)
    (researcher principal)
    (permission-level uint)
    (duration uint))
  (let
    (
      (trial-info (unwrap! (map-get? clinical-trials trial-id) err-not-found))
      (request-data (unwrap! (map-get? collaboration-requests { trial-id: trial-id, requester: researcher }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get sponsor trial-info)) err-unauthorized)
    (asserts! (<= permission-level u3) err-invalid-permission)
    (map-set access-permissions
      { trial-id: trial-id, researcher: researcher }
      {
        granted-by: tx-sender,
        granted-at: block-height,
        permission-level: permission-level,
        expiry-block: (+ block-height duration),
        is-active: true
      })
    (map-set collaboration-requests
      { trial-id: trial-id, requester: researcher }
      (merge request-data {
        status: "approved",
        reviewed-at: (some block-height)
      }))
    (var-set total-access-grants (+ (var-get total-access-grants) u1))
    (ok true)
  )
)

(define-public (access-trial-data (trial-id uint) (entries-accessed uint))
  (let
    (
      (permission (unwrap! (map-get? access-permissions { trial-id: trial-id, researcher: tx-sender }) err-unauthorized))
      (researcher-data (unwrap! (map-get? researchers tx-sender) err-not-found))
      (access-count (default-to u0 (map-get? researcher-access-count { trial-id: trial-id, researcher: tx-sender })))
    )
    (asserts! (get is-active permission) err-unauthorized)
    (asserts! (< block-height (get expiry-block permission)) err-unauthorized)
    (map-set access-logs
      { trial-id: trial-id, researcher: tx-sender, access-id: access-count }
      {
        accessed-at: block-height,
        access-type: "data-read",
        data-entries-accessed: entries-accessed
      })
    (map-set researcher-access-count
      { trial-id: trial-id, researcher: tx-sender }
      (+ access-count u1))
    (map-set researchers tx-sender
      (merge researcher-data {
        total-trials-accessed: (+ (get total-trials-accessed researcher-data) u1)
      }))
    (ok true)
  )
)

(define-public (record-compliance-check
    (trial-id uint)
    (check-type (string-ascii 30))
    (passed bool)
    (notes (string-ascii 150)))
  (let
    (
      (trial-info (unwrap! (map-get? clinical-trials trial-id) err-not-found))
      (check-id (default-to u0 (map-get? trial-compliance-count trial-id)))
    )
    (asserts! (is-eq tx-sender (get sponsor trial-info)) err-unauthorized)
    (map-set compliance-checks
      { trial-id: trial-id, check-id: check-id }
      {
        check-type: check-type,
        performed-at: block-height,
        performed-by: tx-sender,
        passed: passed,
        notes: notes
      })
    (map-set trial-compliance-count trial-id (+ check-id u1))
    (if passed
      (map-set clinical-trials trial-id
        (merge trial-info { compliance-verified: true }))
      true)
    (ok check-id)
  )
)

(define-public (revoke-access (trial-id uint) (researcher principal))
  (let
    (
      (trial-info (unwrap! (map-get? clinical-trials trial-id) err-not-found))
      (permission (unwrap! (map-get? access-permissions { trial-id: trial-id, researcher: researcher }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get sponsor trial-info)) err-unauthorized)
    (map-set access-permissions
      { trial-id: trial-id, researcher: researcher }
      (merge permission { is-active: false }))
    (ok true)
  )
)

;; Read-Only Functions

(define-read-only (get-trial-info (trial-id uint))
  (ok (map-get? clinical-trials trial-id)))

(define-read-only (get-researcher-info (researcher principal))
  (ok (map-get? researchers researcher)))

(define-read-only (get-trial-data-entry (trial-id uint) (entry-id uint))
  (ok (map-get? trial-data { trial-id: trial-id, entry-id: entry-id })))

(define-read-only (get-access-permission (trial-id uint) (researcher principal))
  (ok (map-get? access-permissions { trial-id: trial-id, researcher: researcher })))

(define-read-only (get-access-log (trial-id uint) (researcher principal) (access-id uint))
  (ok (map-get? access-logs { trial-id: trial-id, researcher: researcher, access-id: access-id })))

(define-read-only (get-collaboration-request (trial-id uint) (requester principal))
  (ok (map-get? collaboration-requests { trial-id: trial-id, requester: requester })))

(define-read-only (get-compliance-check (trial-id uint) (check-id uint))
  (ok (map-get? compliance-checks { trial-id: trial-id, check-id: check-id })))

(define-read-only (get-total-trials)
  (ok (var-get total-trials)))

(define-read-only (get-total-researchers)
  (ok (var-get total-researchers)))

(define-read-only (get-total-access-grants)
  (ok (var-get total-access-grants)))

(define-read-only (get-total-data-entries)
  (ok (var-get total-data-entries)))

(define-read-only (get-trial-entry-count (trial-id uint))
  (ok (default-to u0 (map-get? trial-entry-count trial-id))))

(define-read-only (get-researcher-access-count (trial-id uint) (researcher principal))
  (ok (default-to u0 (map-get? researcher-access-count { trial-id: trial-id, researcher: researcher }))))

(define-read-only (has-active-access (trial-id uint) (researcher principal))
  (match (map-get? access-permissions { trial-id: trial-id, researcher: researcher })
    permission
      (ok (and 
        (get is-active permission)
        (< block-height (get expiry-block permission))))
    (ok false)))
