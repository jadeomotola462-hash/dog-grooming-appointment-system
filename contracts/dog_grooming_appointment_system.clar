;; title: dog_grooming_appointment_system
;; version: 1.0.0
;; summary: Smart contract for Dog Grooming Appointment System

(define-constant ERR-INVALID-TIME u1)
(define-constant ERR-SLOT-TAKEN u2)
(define-constant ERR-NOT-FOUND u3)
(define-constant ERR-UNAUTHORIZED u4)
(define-constant ERR-INVALID-SERVICE u5)

(define-data-var next-appointment-id uint u0)
(define-data-var owner principal tx-sender)

(define-map appointments
  { appointment-id: uint }
  {
    owner: principal,
    dog-name: (string-ascii 50),
    service-type: (string-ascii 30),
    scheduled-time: uint,
    groomer: principal,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map groomer-availability
  { groomer: principal, time-slot: uint }
  { available: bool }
)

(define-map service-prices
  { service: (string-ascii 30) }
  { price: uint }
)

(define-map customer-appointments
  { customer: principal, dog-name: (string-ascii 50) }
  { last-appointment-id: uint }
)

(define-public (book-appointment (dog-name (string-ascii 50)) (service-type (string-ascii 30)) (scheduled-time uint) (groomer principal))
  (let ((appointment-id (var-get next-appointment-id)))
    (asserts! (> scheduled-time burn-block-height) (err ERR-INVALID-TIME))
    (asserts! (match (map-get? groomer-availability { groomer: groomer, time-slot: scheduled-time }) slot (get available slot) false) (err ERR-SLOT-TAKEN))
    (map-set appointments
      { appointment-id: appointment-id }
      {
        owner: tx-sender,
        dog-name: dog-name,
        service-type: service-type,
        scheduled-time: scheduled-time,
        groomer: groomer,
        status: "scheduled",
        created-at: burn-block-height
      }
    )
    (map-set groomer-availability { groomer: groomer, time-slot: scheduled-time } { available: false })
    (map-set customer-appointments { customer: tx-sender, dog-name: dog-name } { last-appointment-id: appointment-id })
    (var-set next-appointment-id (+ appointment-id u1))
    (ok appointment-id)
  )
)

(define-public (cancel-appointment (appointment-id uint))
  (let ((appointment (map-get? appointments { appointment-id: appointment-id })))
    (asserts! (is-some appointment) (err ERR-NOT-FOUND))
    (let ((apt (unwrap! appointment (err ERR-NOT-FOUND))))
      (asserts! (is-eq (get owner apt) tx-sender) (err ERR-UNAUTHORIZED))
      (map-set appointments
        { appointment-id: appointment-id }
        (merge apt { status: "cancelled" })
      )
      (map-set groomer-availability { groomer: (get groomer apt), time-slot: (get scheduled-time apt) } { available: true })
      (ok true)
    )
  )
)

(define-public (complete-appointment (appointment-id uint))
  (let ((appointment (map-get? appointments { appointment-id: appointment-id })))
    (asserts! (is-some appointment) (err ERR-NOT-FOUND))
    (let ((apt (unwrap! appointment (err ERR-NOT-FOUND))))
      (asserts! (is-eq (get groomer apt) tx-sender) (err ERR-UNAUTHORIZED))
      (map-set appointments
        { appointment-id: appointment-id }
        (merge apt { status: "completed" })
      )
      (ok true)
    )
  )
)

(define-public (set-service-price (service (string-ascii 30)) (price uint))
  (begin
    (asserts! (is-eq tx-sender (var-get owner)) (err ERR-UNAUTHORIZED))
    (map-set service-prices { service: service } { price: price })
    (ok true)
  )
)

(define-public (register-groomer-slot (groomer principal) (time-slot uint))
  (begin
    (asserts! (is-eq tx-sender (var-get owner)) (err ERR-UNAUTHORIZED))
    (map-set groomer-availability { groomer: groomer, time-slot: time-slot } { available: true })
    (ok true)
  )
)

(define-read-only (get-appointment (appointment-id uint))
  (map-get? appointments { appointment-id: appointment-id })
)

(define-read-only (get-service-price (service (string-ascii 30)))
  (map-get? service-prices { service: service })
)

(define-read-only (get-groomer-slot-availability (groomer principal) (time-slot uint))
  (map-get? groomer-availability { groomer: groomer, time-slot: time-slot })
)
