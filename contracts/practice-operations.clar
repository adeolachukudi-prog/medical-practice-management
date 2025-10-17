;; Medical Practice Operations Smart Contract
;; Manages scheduling optimization, billing services, HR management, and performance analytics

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_APPOINTMENT_NOT_FOUND (err u101))
(define-constant ERR_STAFF_NOT_FOUND (err u102))
(define-constant ERR_INVALID_SCHEDULE (err u103))
(define-constant ERR_BILLING_NOT_FOUND (err u104))

;; Data variables
(define-data-var next-appointment-id uint u0)
(define-data-var next-staff-id uint u0)
(define-data-var next-billing-id uint u0)

;; Data maps
(define-map appointments
  { appointment-id: uint }
  {
    patient-id: (string-ascii 50),
    provider-id: uint,
    appointment-date: uint,
    duration-minutes: uint,
    appointment-type: (string-ascii 100),
    status: (string-ascii 20),
    room-number: uint,
    practice-manager: principal
  }
)

(define-map staff-records
  { staff-id: uint }
  {
    staff-name: (string-ascii 100),
    position: (string-ascii 50),
    department: (string-ascii 50),
    hire-date: uint,
    performance-rating: uint,
    active-status: bool,
    supervisor: principal
  }
)

(define-map billing-records
  { billing-id: uint }
  {
    patient-id: (string-ascii 50),
    service-code: (string-ascii 20),
    charge-amount: uint,
    insurance-covered: uint,
    patient-responsibility: uint,
    payment-status: (string-ascii 20),
    billing-date: uint,
    billing-manager: principal
  }
)

(define-map practice-analytics
  { practice-id: uint }
  {
    total-appointments: uint,
    completed-appointments: uint,
    cancelled-appointments: uint,
    revenue-generated: uint,
    patient-satisfaction: uint,
    staff-utilization: uint
  }
)

;; Public functions

;; Schedule a new appointment
(define-public (schedule-appointment (patient-id (string-ascii 50)) (provider-id uint) (appointment-date uint) (duration-minutes uint) (appointment-type (string-ascii 100)) (room-number uint))
  (let
    (
      (appointment-id (var-get next-appointment-id))
    )
    (asserts! (> duration-minutes u0) ERR_INVALID_SCHEDULE)
    (asserts! (> room-number u0) ERR_INVALID_SCHEDULE)
    (map-set appointments
      { appointment-id: appointment-id }
      {
        patient-id: patient-id,
        provider-id: provider-id,
        appointment-date: appointment-date,
        duration-minutes: duration-minutes,
        appointment-type: appointment-type,
        status: "scheduled",
        room-number: room-number,
        practice-manager: tx-sender
      }
    )
    (var-set next-appointment-id (+ appointment-id u1))
    (ok appointment-id)
  )
)

;; Add staff member
(define-public (add-staff (staff-name (string-ascii 100)) (position (string-ascii 50)) (department (string-ascii 50)) (hire-date uint) (performance-rating uint))
  (let
    (
      (staff-id (var-get next-staff-id))
    )
    (asserts! (<= performance-rating u10) ERR_INVALID_SCHEDULE)
    (map-set staff-records
      { staff-id: staff-id }
      {
        staff-name: staff-name,
        position: position,
        department: department,
        hire-date: hire-date,
        performance-rating: performance-rating,
        active-status: true,
        supervisor: tx-sender
      }
    )
    (var-set next-staff-id (+ staff-id u1))
    (ok staff-id)
  )
)

;; Process billing
(define-public (process-billing (patient-id (string-ascii 50)) (service-code (string-ascii 20)) (charge-amount uint) (insurance-covered uint) (billing-date uint))
  (let
    (
      (billing-id (var-get next-billing-id))
      (patient-responsibility (- charge-amount insurance-covered))
    )
    (asserts! (>= charge-amount insurance-covered) ERR_INVALID_SCHEDULE)
    (map-set billing-records
      { billing-id: billing-id }
      {
        patient-id: patient-id,
        service-code: service-code,
        charge-amount: charge-amount,
        insurance-covered: insurance-covered,
        patient-responsibility: patient-responsibility,
        payment-status: "pending",
        billing-date: billing-date,
        billing-manager: tx-sender
      }
    )
    (var-set next-billing-id (+ billing-id u1))
    (ok billing-id)
  )
)

;; Update appointment status
(define-public (update-appointment-status (appointment-id uint) (new-status (string-ascii 20)))
  (let
    (
      (appointment (unwrap! (map-get? appointments { appointment-id: appointment-id }) ERR_APPOINTMENT_NOT_FOUND))
    )
    (asserts! (is-eq (get practice-manager appointment) tx-sender) ERR_UNAUTHORIZED)
    (map-set appointments
      { appointment-id: appointment-id }
      (merge appointment { status: new-status })
    )
    (ok true)
  )
)

;; Update staff performance
(define-public (update-staff-performance (staff-id uint) (new-rating uint))
  (let
    (
      (staff (unwrap! (map-get? staff-records { staff-id: staff-id }) ERR_STAFF_NOT_FOUND))
    )
    (asserts! (is-eq (get supervisor staff) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (<= new-rating u10) ERR_INVALID_SCHEDULE)
    (map-set staff-records
      { staff-id: staff-id }
      (merge staff { performance-rating: new-rating })
    )
    (ok true)
  )
)

;; Update payment status
(define-public (update-payment-status (billing-id uint) (new-status (string-ascii 20)))
  (let
    (
      (billing (unwrap! (map-get? billing-records { billing-id: billing-id }) ERR_BILLING_NOT_FOUND))
    )
    (asserts! (is-eq (get billing-manager billing) tx-sender) ERR_UNAUTHORIZED)
    (map-set billing-records
      { billing-id: billing-id }
      (merge billing { payment-status: new-status })
    )
    (ok true)
  )
)

;; Read-only functions

;; Get appointment details
(define-read-only (get-appointment (appointment-id uint))
  (map-get? appointments { appointment-id: appointment-id })
)

;; Get staff details
(define-read-only (get-staff (staff-id uint))
  (map-get? staff-records { staff-id: staff-id })
)

;; Get billing details
(define-read-only (get-billing (billing-id uint))
  (map-get? billing-records { billing-id: billing-id })
)

;; Get practice analytics
(define-read-only (get-analytics (practice-id uint))
  (map-get? practice-analytics { practice-id: practice-id })
)

;; Get total counts
(define-read-only (get-appointment-count)
  (var-get next-appointment-id)
)

(define-read-only (get-staff-count)
  (var-get next-staff-id)
)

(define-read-only (get-billing-count)
  (var-get next-billing-id)
)

