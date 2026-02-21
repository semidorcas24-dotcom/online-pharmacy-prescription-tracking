;; title: online_pharmacy_prescription_tracking
;; version: 1.0.0
;; summary: Smart contract for Online Pharmacy Prescription Tracking

;; Error codes
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-STATUS (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-EXPIRED (err u410))
(define-constant ERR-INSUFFICIENT-REFILLS (err u411))

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant PRESCRIPTION-ACTIVE u1)
(define-constant PRESCRIPTION-FILLED u2)
(define-constant PRESCRIPTION-EXPIRED u3)
(define-constant PRESCRIPTION-CANCELLED u4)
(define-constant DAYS-UNTIL-EXPIRATION u365)

;; Data structures
(define-map prescriptions
  { prescription-id: (string-ascii 64) }
  {
    patient-address: principal,
    pharmacy-address: principal,
    medication-name: (string-ascii 128),
    dosage: (string-ascii 64),
    quantity: uint,
    refills-remaining: uint,
    status: uint,
    created-at: uint,
    expires-at: uint,
    last-filled-at: (optional uint)
  }
)

(define-map pharmacies
  { pharmacy-address: principal }
  {
    name: (string-ascii 128),
    license-number: (string-ascii 64),
    is-active: bool,
    registered-at: uint
  }
)

(define-map patients
  { patient-address: principal }
  {
    name: (string-ascii 128),
    date-of-birth: uint,
    registered-at: uint,
    is-active: bool
  }
)

(define-map prescription-history
  { patient-address: principal, index: uint }
  { prescription-id: (string-ascii 64) }
)

;; Data variables
(define-data-var prescription-counter uint u0)
(define-data-var total-prescriptions uint u0)
(define-data-var total-refills-dispensed uint u0)

;; Register a new pharmacy
(define-public (register-pharmacy (pharmacy-address principal) (name (string-ascii 128)) (license-number (string-ascii 64)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (is-none (map-get? pharmacies { pharmacy-address: pharmacy-address })) ERR-ALREADY-EXISTS)
    (ok (map-set pharmacies
      { pharmacy-address: pharmacy-address }
      {
        name: name,
        license-number: license-number,
        is-active: true,
        registered-at: burn-block-height
      }
    ))
  )
)

;; Register a new patient
(define-public (register-patient (patient-address principal) (name (string-ascii 128)) (date-of-birth uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (is-none (map-get? patients { patient-address: patient-address })) ERR-ALREADY-EXISTS)
    (ok (map-set patients
      { patient-address: patient-address }
      {
        name: name,
        date-of-birth: date-of-birth,
        registered-at: burn-block-height,
        is-active: true
      }
    ))
  )
)

;; Create a new prescription
(define-public (create-prescription (prescription-id (string-ascii 64)) (patient-address principal) (pharmacy-address principal) (medication-name (string-ascii 128)) (dosage (string-ascii 64)) (quantity uint) (refills uint))
  (begin
    (asserts! (is-eq tx-sender pharmacy-address) ERR-UNAUTHORIZED)
    (asserts! (is-some (map-get? patients { patient-address: patient-address })) ERR-NOT-FOUND)
    (asserts! (is-some (map-get? pharmacies { pharmacy-address: pharmacy-address })) ERR-NOT-FOUND)
    (asserts! (is-none (map-get? prescriptions { prescription-id: prescription-id })) ERR-ALREADY-EXISTS)
    (let ((expires-at (+ burn-block-height DAYS-UNTIL-EXPIRATION)))
      (begin
        (map-set prescriptions
          { prescription-id: prescription-id }
          {
            patient-address: patient-address,
            pharmacy-address: pharmacy-address,
            medication-name: medication-name,
            dosage: dosage,
            quantity: quantity,
            refills-remaining: refills,
            status: PRESCRIPTION-ACTIVE,
            created-at: burn-block-height,
            expires-at: expires-at,
            last-filled-at: none
          }
        )
        (map-set prescription-history
          { patient-address: patient-address, index: (var-get prescription-counter) }
          { prescription-id: prescription-id }
        )
        (var-set prescription-counter (+ (var-get prescription-counter) u1))
        (var-set total-prescriptions (+ (var-get total-prescriptions) u1))
        (ok true)
      )
    )
  )
)

;; Fill a prescription
(define-public (fill-prescription (prescription-id (string-ascii 64)) (quantity-filled uint))
  (let ((prescription (unwrap! (map-get? prescriptions { prescription-id: prescription-id }) ERR-NOT-FOUND)))
    (begin
      (asserts! (is-eq tx-sender (get pharmacy-address prescription)) ERR-UNAUTHORIZED)
      (asserts! (is-eq (get status prescription) PRESCRIPTION-ACTIVE) ERR-INVALID-STATUS)
      (asserts! (<= burn-block-height (get expires-at prescription)) ERR-EXPIRED)
      (asserts! (> (get refills-remaining prescription) u0) ERR-INSUFFICIENT-REFILLS)
      (map-set prescriptions
        { prescription-id: prescription-id }
        (merge prescription {
          refills-remaining: (- (get refills-remaining prescription) u1),
          last-filled-at: (some burn-block-height),
          status: (if (is-eq (get refills-remaining prescription) u1) PRESCRIPTION-FILLED PRESCRIPTION-ACTIVE)
        })
      )
      (var-set total-refills-dispensed (+ (var-get total-refills-dispensed) u1))
      (ok true)
    )
  )
)

;; Cancel a prescription
(define-public (cancel-prescription (prescription-id (string-ascii 64)))
  (let ((prescription (unwrap! (map-get? prescriptions { prescription-id: prescription-id }) ERR-NOT-FOUND)))
    (begin
      (asserts! (or (is-eq tx-sender (get patient-address prescription)) (is-eq tx-sender (get pharmacy-address prescription))) ERR-UNAUTHORIZED)
      (asserts! (not (is-eq (get status prescription) PRESCRIPTION-CANCELLED)) ERR-INVALID-STATUS)
      (map-set prescriptions
        { prescription-id: prescription-id }
        (merge prescription { status: PRESCRIPTION-CANCELLED })
      )
      (ok true)
    )
  )
)

;; Get prescription details
(define-read-only (get-prescription (prescription-id (string-ascii 64)))
  (map-get? prescriptions { prescription-id: prescription-id })
)

;; Get patient prescription count
(define-read-only (get-patient-prescription-count (patient-address principal))
  (ok (var-get prescription-counter))
)

;; Get pharmacy details
(define-read-only (get-pharmacy (pharmacy-address principal))
  (map-get? pharmacies { pharmacy-address: pharmacy-address })
)

;; Get patient details
(define-read-only (get-patient (patient-address principal))
  (map-get? patients { patient-address: patient-address })
)
