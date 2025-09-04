;; Live Event Production Management Smart Contract
;; Manages concert and festival coordination with vendor management, crew scheduling, and equipment tracking

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-EVENT-NOT-FOUND (err u404))
(define-constant ERR-VENDOR-NOT-FOUND (err u405))
(define-constant ERR-CREW-NOT-FOUND (err u406))
(define-constant ERR-EQUIPMENT-NOT-FOUND (err u407))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-INVALID-STATUS (err u422))

;; Data Variables
(define-data-var next-event-id uint u1)
(define-data-var next-vendor-id uint u1)
(define-data-var next-crew-id uint u1)
(define-data-var next-equipment-id uint u1)

;; Data Maps
(define-map events
  uint ;; event-id
  {
    name: (string-ascii 100),
    venue: (string-ascii 100),
    date: uint,
    status: (string-ascii 20), ;; planning, active, completed, cancelled
    organizer: principal,
    capacity: uint,
    budget: uint
  }
)

(define-map vendors
  uint ;; vendor-id
  {
    name: (string-ascii 100),
    service-type: (string-ascii 50), ;; catering, security, sound, lighting, etc
    contact: (string-ascii 100),
    rate: uint,
    status: (string-ascii 20), ;; available, booked, unavailable
    event-id: (optional uint)
  }
)

(define-map crew-members
  uint ;; crew-id
  {
    name: (string-ascii 50),
    role: (string-ascii 50), ;; stage-manager, sound-tech, security, etc
    shift-start: uint,
    shift-end: uint,
    hourly-rate: uint,
    event-id: (optional uint),
    status: (string-ascii 20) ;; scheduled, working, completed
  }
)

(define-map equipment
  uint ;; equipment-id
  {
    name: (string-ascii 100),
    category: (string-ascii 50), ;; sound, lighting, staging, security
    condition: (string-ascii 20), ;; excellent, good, fair, needs-repair
    location: (string-ascii 100),
    event-id: (optional uint),
    status: (string-ascii 20) ;; available, in-use, maintenance
  }
)

;; Event Management Functions
(define-public (create-event (name (string-ascii 100)) (venue (string-ascii 100)) (date uint) (capacity uint) (budget uint))
  (let
    (
      (event-id (var-get next-event-id))
    )
    (map-set events event-id
      {
        name: name,
        venue: venue,
        date: date,
        status: "planning",
        organizer: tx-sender,
        capacity: capacity,
        budget: budget
      }
    )
    (var-set next-event-id (+ event-id u1))
    (ok event-id)
  )
)

(define-public (update-event-status (event-id uint) (new-status (string-ascii 20)))
  (match (map-get? events event-id)
    event-data
    (if (is-eq (get organizer event-data) tx-sender)
      (begin
        (map-set events event-id (merge event-data { status: new-status }))
        (ok true)
      )
      ERR-NOT-AUTHORIZED
    )
    ERR-EVENT-NOT-FOUND
  )
)

;; Vendor Management Functions
(define-public (register-vendor (name (string-ascii 100)) (service-type (string-ascii 50)) (contact (string-ascii 100)) (rate uint))
  (let
    (
      (vendor-id (var-get next-vendor-id))
    )
    (map-set vendors vendor-id
      {
        name: name,
        service-type: service-type,
        contact: contact,
        rate: rate,
        status: "available",
        event-id: none
      }
    )
    (var-set next-vendor-id (+ vendor-id u1))
    (ok vendor-id)
  )
)

(define-public (assign-vendor-to-event (vendor-id uint) (event-id uint))
  (match (map-get? vendors vendor-id)
    vendor-data
    (match (map-get? events event-id)
      event-data
      (if (is-eq (get organizer event-data) tx-sender)
        (if (is-eq (get status vendor-data) "available")
          (begin
            (map-set vendors vendor-id (merge vendor-data { status: "booked", event-id: (some event-id) }))
            (ok true)
          )
          ERR-INVALID-STATUS
        )
        ERR-NOT-AUTHORIZED
      )
      ERR-EVENT-NOT-FOUND
    )
    ERR-VENDOR-NOT-FOUND
  )
)

;; Crew Scheduling Functions
(define-public (schedule-crew-member (name (string-ascii 50)) (role (string-ascii 50)) (shift-start uint) (shift-end uint) (hourly-rate uint) (event-id uint))
  (let
    (
      (crew-id (var-get next-crew-id))
    )
    (match (map-get? events event-id)
      event-data
      (if (is-eq (get organizer event-data) tx-sender)
        (begin
          (map-set crew-members crew-id
            {
              name: name,
              role: role,
              shift-start: shift-start,
              shift-end: shift-end,
              hourly-rate: hourly-rate,
              event-id: (some event-id),
              status: "scheduled"
            }
          )
          (var-set next-crew-id (+ crew-id u1))
          (ok crew-id)
        )
        ERR-NOT-AUTHORIZED
      )
      ERR-EVENT-NOT-FOUND
    )
  )
)

(define-public (update-crew-status (crew-id uint) (new-status (string-ascii 20)))
  (match (map-get? crew-members crew-id)
    crew-data
    (match (get event-id crew-data)
      event-id
      (match (map-get? events event-id)
        event-data
        (if (is-eq (get organizer event-data) tx-sender)
          (begin
            (map-set crew-members crew-id (merge crew-data { status: new-status }))
            (ok true)
          )
          ERR-NOT-AUTHORIZED
        )
        ERR-EVENT-NOT-FOUND
      )
      ERR-CREW-NOT-FOUND
    )
    ERR-CREW-NOT-FOUND
  )
)

;; Equipment Tracking Functions
(define-public (register-equipment (name (string-ascii 100)) (category (string-ascii 50)) (condition (string-ascii 20)) (location (string-ascii 100)))
  (let
    (
      (equipment-id (var-get next-equipment-id))
    )
    (map-set equipment equipment-id
      {
        name: name,
        category: category,
        condition: condition,
        location: location,
        event-id: none,
        status: "available"
      }
    )
    (var-set next-equipment-id (+ equipment-id u1))
    (ok equipment-id)
  )
)

(define-public (assign-equipment-to-event (equipment-id uint) (event-id uint))
  (match (map-get? equipment equipment-id)
    equipment-data
    (match (map-get? events event-id)
      event-data
      (if (is-eq (get organizer event-data) tx-sender)
        (if (is-eq (get status equipment-data) "available")
          (begin
            (map-set equipment equipment-id (merge equipment-data { status: "in-use", event-id: (some event-id) }))
            (ok true)
          )
          ERR-INVALID-STATUS
        )
        ERR-NOT-AUTHORIZED
      )
      ERR-EVENT-NOT-FOUND
    )
    ERR-EQUIPMENT-NOT-FOUND
  )
)

;; Read-Only Functions
(define-read-only (get-event (event-id uint))
  (map-get? events event-id)
)

(define-read-only (get-vendor (vendor-id uint))
  (map-get? vendors vendor-id)
)

(define-read-only (get-crew-member (crew-id uint))
  (map-get? crew-members crew-id)
)

(define-read-only (get-equipment (equipment-id uint))
  (map-get? equipment equipment-id)
)

(define-read-only (get-next-event-id)
  (var-get next-event-id)
)

(define-read-only (get-next-vendor-id)
  (var-get next-vendor-id)
)

(define-read-only (get-next-crew-id)
  (var-get next-crew-id)
)

(define-read-only (get-next-equipment-id)
  (var-get next-equipment-id)
)
