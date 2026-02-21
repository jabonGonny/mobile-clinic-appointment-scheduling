;; title: mobile_clinic_appointment_scheduling
;; version: 1.0.0
;; summary: Smart contract for Mobile Clinic Appointment Scheduling

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-SLOT-UNAVAILABLE u409)
(define-constant ERR-INVALID-TIME u400)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var next-appointment-id uint u1)
(define-data-var clinic-name (string-ascii 256) "Mobile Health Clinic")

(define-map appointments
  { appointment-id: uint }
  { patient-address: principal, clinic-location: (string-ascii 128), appointment-time: uint, status: (string-ascii 20), created-at: uint }
)

(define-map appointment-slots
  { slot-id: uint }
  { location: (string-ascii 128), time-block: uint, is-available: bool, clinic-fee: uint }
)

(define-map clinic-staff
  { staff-address: principal }
  { name: (string-ascii 100), role: (string-ascii 50), location: (string-ascii 128) }
)

(define-read-only (get-appointment (appointment-id uint))
  (map-get? appointments { appointment-id: appointment-id })
)

(define-read-only (get-available-slots (location (string-ascii 128)))
  (let ((slot-count (var-get next-appointment-id)))
    (ok slot-count)
  )
)

(define-read-only (get-appointment-status (appointment-id uint))
  (match (map-get? appointments { appointment-id: appointment-id })
    appointment (ok (get status appointment))
    (err ERR-NOT-FOUND)
  )
)

(define-public (register-staff (staff-address principal) (name (string-ascii 100)) (role (string-ascii 50)) (location (string-ascii 128)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (map-set clinic-staff
      { staff-address: staff-address }
      { name: name, role: role, location: location }
    )
    (ok true)
  )
)

(define-public (create-appointment-slot (location (string-ascii 128)) (time-block uint) (clinic-fee uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (asserts! (> time-block burn-block-height) (err ERR-INVALID-TIME))
    (let ((slot-id (var-get next-appointment-id)))
      (map-set appointment-slots
        { slot-id: slot-id }
        { location: location, time-block: time-block, is-available: true, clinic-fee: clinic-fee }
      )
      (var-set next-appointment-id (+ slot-id u1))
      (ok slot-id)
    )
  )
)

(define-public (book-appointment (slot-id uint) (location (string-ascii 128)))
  (let ((slot (map-get? appointment-slots { slot-id: slot-id })))
    (match slot
      slot-data (begin
        (asserts! (get is-available slot-data) (err ERR-SLOT-UNAVAILABLE))
        (let ((appointment-id (var-get next-appointment-id)))
          (map-set appointments
            { appointment-id: appointment-id }
            { patient-address: tx-sender, clinic-location: location, appointment-time: (get time-block slot-data), status: "confirmed", created-at: burn-block-height }
          )
          (map-set appointment-slots
            { slot-id: slot-id }
            { location: location, time-block: (get time-block slot-data), is-available: false, clinic-fee: (get clinic-fee slot-data) }
          )
          (var-set next-appointment-id (+ appointment-id u1))
          (ok appointment-id)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (cancel-appointment (appointment-id uint))
  (let ((appointment (map-get? appointments { appointment-id: appointment-id })))
    (match appointment
      appt-data (begin
        (asserts! (is-eq (get patient-address appt-data) tx-sender) (err ERR-UNAUTHORIZED))
        (map-set appointments
          { appointment-id: appointment-id }
          { patient-address: (get patient-address appt-data), clinic-location: (get clinic-location appt-data), appointment-time: (get appointment-time appt-data), status: "cancelled", created-at: (get created-at appt-data) }
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-appointment-status (appointment-id uint) (new-status (string-ascii 20)))
  (let ((appointment (map-get? appointments { appointment-id: appointment-id })))
    (match appointment
      appt-data (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
        (map-set appointments
          { appointment-id: appointment-id }
          { patient-address: (get patient-address appt-data), clinic-location: (get clinic-location appt-data), appointment-time: (get appointment-time appt-data), status: new-status, created-at: (get created-at appt-data) }
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
