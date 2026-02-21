;; title: clinical_trial_patient_enrollment
;; version: 1.0.0
;; summary: Smart contract for Clinical Trial Patient Enrollment

;; Error constants
(define-constant ERR-NOT-FOUND (err u100))
(define-constant ERR-UNAUTHORIZED (err u101))
(define-constant ERR-INVALID-STATUS (err u102))
(define-constant ERR-ALREADY-ENROLLED (err u103))
(define-constant ERR-TRIAL-CLOSED (err u104))
(define-constant ERR-INVALID-AGE (err u105))
(define-constant ERR-INSUFFICIENT-BALANCE (err u106))

;; Data structures
(define-map clinical-trials
  { trial-id: uint }
  {
    sponsor: principal,
    title: (string-ascii 256),
    status: (string-ascii 20),
    max-participants: uint,
    current-participants: uint,
    min-age: uint,
    max-age: uint,
    created-at: uint,
    enrollment-fee: uint,
    description: (string-ascii 512)
  }
)

(define-map patient-enrollments
  { trial-id: uint, patient: principal }
  {
    enrollment-date: uint,
    status: (string-ascii 20),
    consent-signed: bool,
    medical-history-submitted: bool,
    last-updated: uint
  }
)

(define-map patient-profiles
  { patient: principal }
  {
    age: uint,
    medical-conditions: (string-ascii 256),
    medications: (string-ascii 256),
    insurance-provider: (string-ascii 128),
    contact-email: (string-ascii 128),
    registered-at: uint
  }
)

(define-map trial-eligibility-criteria
  { trial-id: uint }
  {
    excluded-conditions: (string-ascii 512),
    required-lab-values: (string-ascii 256),
    pregnancy-exclusion: bool,
    smoker-exclusion: bool
  }
)

(define-data-var next-trial-id uint u0)
(define-data-var contract-owner principal tx-sender)
(define-data-var total-enrollments uint u0)

;; Create a new clinical trial
(define-public (create-trial
  (title (string-ascii 256))
  (description (string-ascii 512))
  (max-participants uint)
  (min-age uint)
  (max-age uint)
  (enrollment-fee uint)
)
  (let
    (
      (trial-id (var-get next-trial-id))
      (sender tx-sender)
    )
    (asserts! (is-eq sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (asserts! (> max-participants u0) (err u107))
    (asserts! (< min-age max-age) (err u108))
    
    (map-insert clinical-trials
      { trial-id: trial-id }
      {
        sponsor: sender,
        title: title,
        status: "active",
        max-participants: max-participants,
        current-participants: u0,
        min-age: min-age,
        max-age: max-age,
        created-at: burn-block-height,
        enrollment-fee: enrollment-fee,
        description: description
      }
    )
    
    (var-set next-trial-id (+ trial-id u1))
    (ok trial-id)
  )
)

;; Register patient profile
(define-public (register-patient
  (age uint)
  (medical-conditions (string-ascii 256))
  (medications (string-ascii 256))
  (insurance-provider (string-ascii 128))
  (contact-email (string-ascii 128))
)
  (let ((sender tx-sender))
    (asserts! (and (>= age u18) (<= age u120)) ERR-INVALID-AGE)
    
    (map-set patient-profiles
      { patient: sender }
      {
        age: age,
        medical-conditions: medical-conditions,
        medications: medications,
        insurance-provider: insurance-provider,
        contact-email: contact-email,
        registered-at: burn-block-height
      }
    )
    (ok true)
  )
)

;; Enroll patient in clinical trial
(define-public (enroll-in-trial (trial-id uint))
  (let
    (
      (sender tx-sender)
      (trial (map-get? clinical-trials { trial-id: trial-id }))
      (patient-profile (map-get? patient-profiles { patient: sender }))
      (existing-enrollment (map-get? patient-enrollments { trial-id: trial-id, patient: sender }))
    )
    (asserts! (is-some trial) ERR-NOT-FOUND)
    (asserts! (is-some patient-profile) (err u109))
    (asserts! (is-none existing-enrollment) ERR-ALREADY-ENROLLED)
    
    (let
      (
        (trial-data (unwrap-panic trial))
        (patient-data (unwrap-panic patient-profile))
      )
      (asserts! (is-eq (get status trial-data) "active") ERR-TRIAL-CLOSED)
      (asserts! (< (get current-participants trial-data) (get max-participants trial-data)) (err u110))
      (asserts! (>= (get age patient-data) (get min-age trial-data)) ERR-INVALID-AGE)
      (asserts! (<= (get age patient-data) (get max-age trial-data)) ERR-INVALID-AGE)
      
      (try! (stx-transfer? (get enrollment-fee trial-data) sender (get sponsor trial-data)))
      
      (map-set patient-enrollments
        { trial-id: trial-id, patient: sender }
        {
          enrollment-date: burn-block-height,
          status: "enrolled",
          consent-signed: false,
          medical-history-submitted: false,
          last-updated: burn-block-height
        }
      )
      
      (map-set clinical-trials
        { trial-id: trial-id }
        (merge trial-data { current-participants: (+ (get current-participants trial-data) u1) })
      )
      
      (var-set total-enrollments (+ (var-get total-enrollments) u1))
      (ok true)
    )
  )
)

;; Sign consent form
(define-public (sign-consent (trial-id uint))
  (let
    (
      (sender tx-sender)
      (enrollment (map-get? patient-enrollments { trial-id: trial-id, patient: sender }))
    )
    (asserts! (is-some enrollment) ERR-NOT-FOUND)
    
    (let ((enrollment-data (unwrap-panic enrollment)))
      (map-set patient-enrollments
        { trial-id: trial-id, patient: sender }
        (merge enrollment-data { consent-signed: true, last-updated: burn-block-height })
      )
      (ok true)
    )
  )
)

;; Submit medical history
(define-public (submit-medical-history (trial-id uint))
  (let
    (
      (sender tx-sender)
      (enrollment (map-get? patient-enrollments { trial-id: trial-id, patient: sender }))
    )
    (asserts! (is-some enrollment) ERR-NOT-FOUND)
    
    (let ((enrollment-data (unwrap-panic enrollment)))
      (asserts! (get consent-signed enrollment-data) (err u111))
      (map-set patient-enrollments
        { trial-id: trial-id, patient: sender }
        (merge enrollment-data { medical-history-submitted: true, last-updated: burn-block-height })
      )
      (ok true)
    )
  )
)

;; Update trial status
(define-public (update-trial-status (trial-id uint) (new-status (string-ascii 20)))
  (let
    (
      (sender tx-sender)
      (trial (map-get? clinical-trials { trial-id: trial-id }))
    )
    (asserts! (is-some trial) ERR-NOT-FOUND)
    (asserts! (is-eq sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (let ((trial-data (unwrap-panic trial)))
      (map-set clinical-trials
        { trial-id: trial-id }
        (merge trial-data { status: new-status })
      )
      (ok true)
    )
  )
)

;; Read-only functions
(define-read-only (get-trial (trial-id uint))
  (map-get? clinical-trials { trial-id: trial-id })
)

(define-read-only (get-enrollment (trial-id uint) (patient principal))
  (map-get? patient-enrollments { trial-id: trial-id, patient: patient })
)

(define-read-only (get-patient-profile (patient principal))
  (map-get? patient-profiles { patient: patient })
)

(define-read-only (get-total-enrollments)
  (var-get total-enrollments)
)

(define-read-only (get-next-trial-id)
  (var-get next-trial-id)
)
