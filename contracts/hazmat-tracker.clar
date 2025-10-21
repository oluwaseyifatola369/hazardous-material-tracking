;; HAZMAT Tracker Smart Contract
;; Tracks hazardous material shipments with safety compliance monitoring and emergency alerts

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-shipment (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-invalid-status (err u105))
(define-constant err-emergency-active (err u106))

;; Shipment Status Constants
(define-constant status-created u1)
(define-constant status-in-transit u2)
(define-constant status-delivered u3)
(define-constant status-emergency u4)
(define-constant status-cancelled u5)

;; Hazmat Class Constants
(define-constant class-explosives u1)
(define-constant class-gases u2)
(define-constant class-flammable-liquids u3)
(define-constant class-flammable-solids u4)
(define-constant class-oxidizing u5)
(define-constant class-toxic u6)
(define-constant class-radioactive u7)
(define-constant class-corrosive u8)
(define-constant class-miscellaneous u9)

;; Alert Level Constants
(define-constant alert-normal u1)
(define-constant alert-warning u2)
(define-constant alert-critical u3)
(define-constant alert-emergency u4)

;; Data Variables
(define-data-var next-shipment-id uint u1)
(define-data-var next-incident-id uint u1)
(define-data-var next-checkpoint-id uint u1)
(define-data-var total-shipments uint u0)
(define-data-var total-incidents uint u0)
(define-data-var active-emergencies uint u0)

;; Data Maps
;; Shipment tracking information
(define-map shipments
  { shipment-id: uint }
  {
    shipper: principal,
    receiver: principal,
    carrier: principal,
    material-name: (string-ascii 100),
    hazmat-class: uint,
    quantity: uint,
    weight-kg: uint,
    container-type: (string-ascii 50),
    origin: (string-ascii 100),
    destination: (string-ascii 100),
    route: (list 20 (string-ascii 100)),
    created-at: uint,
    estimated-arrival: uint,
    status: uint,
    permit-number: (string-ascii 50),
    driver-license: (string-ascii 20),
    vehicle-id: (string-ascii 50),
    last-update: uint
  }
)

;; Real-time location and sensor data
(define-map shipment-tracking
  { shipment-id: uint }
  {
    current-location: (string-ascii 100),
    latitude: int,
    longitude: int,
    temperature: int,
    pressure: uint,
    container-integrity: bool,
    last-ping: uint,
    alert-level: uint,
    next-checkpoint: (optional (string-ascii 100))
  }
)

;; Authorized carriers and personnel
(define-map authorized-carriers
  { carrier: principal }
  {
    company-name: (string-ascii 100),
    dot-number: (string-ascii 20),
    hazmat-certification: (string-ascii 50),
    insurance-policy: (string-ascii 50),
    authorized-classes: (list 9 uint),
    registration-date: uint,
    active: bool,
    violation-count: uint
  }
)

;; Emergency incidents and safety violations
(define-map incidents
  { incident-id: uint }
  {
    shipment-id: uint,
    incident-type: uint,
    severity: uint,
    location: (string-ascii 100),
    description: (string-ascii 500),
    reported-by: principal,
    report-time: uint,
    response-time: (optional uint),
    resolved: bool,
    damage-assessment: (optional (string-ascii 300)),
    authorities-notified: (list 5 (string-ascii 100))
  }
)

;; Route checkpoints and compliance verification
(define-map checkpoints
  { checkpoint-id: uint }
  {
    shipment-id: uint,
    location: (string-ascii 100),
    checkpoint-type: uint,
    passed-at: uint,
    inspector: (optional principal),
    compliance-status: bool,
    notes: (optional (string-ascii 200)),
    temperature-reading: (optional int),
    pressure-reading: (optional uint)
  }
)

;; Emergency contacts and response protocols
(define-map emergency-contacts
  { contact-id: uint }
  {
    contact-type: (string-ascii 50),
    organization: (string-ascii 100),
    phone: (string-ascii 20),
    email: (string-ascii 100),
    jurisdiction: (string-ascii 50),
    hazmat-classes: (list 9 uint),
    response-time-minutes: uint
  }
)

;; Driver certifications and qualifications
(define-map certified-drivers
  { driver-license: (string-ascii 20) }
  {
    driver-name: (string-ascii 100),
    hazmat-endorsement: (string-ascii 20),
    endorsement-expiry: uint,
    training-certificates: (list 5 (string-ascii 100)),
    carrier: principal,
    active: bool,
    violation-history: uint
  }
)

(define-data-var next-contact-id uint u1)

;; Private Functions

;; Check if caller is contract owner
(define-private (is-contract-owner)
  (is-eq tx-sender contract-owner)
)

;; Check if carrier is authorized
(define-private (is-authorized-carrier (carrier principal))
  (match (map-get? authorized-carriers { carrier: carrier })
    carrier-info (get active carrier-info)
    false
  )
)

;; Check if driver is certified for hazmat class
(define-private (is-driver-certified (driver-license (string-ascii 20)) (hazmat-class uint))
  (match (map-get? certified-drivers { driver-license: driver-license })
    driver-info
      (and
        (get active driver-info)
        (> (get endorsement-expiry driver-info) (get-current-time))
      )
    false
  )
)

;; Get current timestamp
(define-private (get-current-time)
  stacks-block-height
)

;; Validate shipment data
(define-private (validate-shipment-data
                  (material-name (string-ascii 100))
                  (hazmat-class uint)
                  (quantity uint)
                  (weight-kg uint))
  (and
    (> (len material-name) u0)
    (and (>= hazmat-class u1) (<= hazmat-class u9))
    (> quantity u0)
    (> weight-kg u0)
  )
)

;; Check if shipment requires emergency response
(define-private (requires-emergency-response (alert-level uint))
  (>= alert-level alert-emergency)
)

;; Public Functions

;; Register authorized carrier
(define-public (register-carrier
                 (carrier principal)
                 (company-name (string-ascii 100))
                 (dot-number (string-ascii 20))
                 (hazmat-certification (string-ascii 50))
                 (insurance-policy (string-ascii 50))
                 (authorized-classes (list 9 uint)))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (map-set authorized-carriers
      { carrier: carrier }
      {
        company-name: company-name,
        dot-number: dot-number,
        hazmat-certification: hazmat-certification,
        insurance-policy: insurance-policy,
        authorized-classes: authorized-classes,
        registration-date: (get-current-time),
        active: true,
        violation-count: u0
      }
    )
    (ok true)
  )
)

;; Register certified driver
(define-public (register-driver
                 (driver-license (string-ascii 20))
                 (driver-name (string-ascii 100))
                 (hazmat-endorsement (string-ascii 20))
                 (endorsement-expiry uint)
                 (training-certificates (list 5 (string-ascii 100)))
                 (carrier principal))
  (begin
    (asserts! (is-authorized-carrier carrier) err-unauthorized)
    (map-set certified-drivers
      { driver-license: driver-license }
      {
        driver-name: driver-name,
        hazmat-endorsement: hazmat-endorsement,
        endorsement-expiry: endorsement-expiry,
        training-certificates: training-certificates,
        carrier: carrier,
        active: true,
        violation-history: u0
      }
    )
    (ok true)
  )
)

;; Create new hazmat shipment
(define-public (create-shipment
                 (receiver principal)
                 (carrier principal)
                 (material-name (string-ascii 100))
                 (hazmat-class uint)
                 (quantity uint)
                 (weight-kg uint)
                 (container-type (string-ascii 50))
                 (origin (string-ascii 100))
                 (destination (string-ascii 100))
                 (route (list 20 (string-ascii 100)))
                 (estimated-arrival uint)
                 (permit-number (string-ascii 50))
                 (driver-license (string-ascii 20))
                 (vehicle-id (string-ascii 50)))
  (let
    (
      (shipment-id (var-get next-shipment-id))
      (current-time (get-current-time))
    )
    (begin
      ;; Validate input data
      (asserts! (validate-shipment-data material-name hazmat-class quantity weight-kg) err-invalid-shipment)
      
      ;; Verify carrier authorization
      (asserts! (is-authorized-carrier carrier) err-unauthorized)
      
      ;; Verify driver certification
      (asserts! (is-driver-certified driver-license hazmat-class) err-unauthorized)
      
      ;; Create shipment record
      (map-set shipments
        { shipment-id: shipment-id }
        {
          shipper: tx-sender,
          receiver: receiver,
          carrier: carrier,
          material-name: material-name,
          hazmat-class: hazmat-class,
          quantity: quantity,
          weight-kg: weight-kg,
          container-type: container-type,
          origin: origin,
          destination: destination,
          route: route,
          created-at: current-time,
          estimated-arrival: estimated-arrival,
          status: status-created,
          permit-number: permit-number,
          driver-license: driver-license,
          vehicle-id: vehicle-id,
          last-update: current-time
        }
      )
      
      ;; Initialize tracking data
      (map-set shipment-tracking
        { shipment-id: shipment-id }
        {
          current-location: origin,
          latitude: 0,
          longitude: 0,
          temperature: 20,
          pressure: u1000,
          container-integrity: true,
          last-ping: current-time,
          alert-level: alert-normal,
          next-checkpoint: none
        }
      )
      
      ;; Update counters
      (var-set next-shipment-id (+ shipment-id u1))
      (var-set total-shipments (+ (var-get total-shipments) u1))
      
      (ok shipment-id)
    )
  )
)

;; Update shipment location and sensor data
(define-public (update-tracking
                 (shipment-id uint)
                 (current-location (string-ascii 100))
                 (latitude int)
                 (longitude int)
                 (temperature int)
                 (pressure uint)
                 (container-integrity bool))
  (let
    (
      (shipment-info (unwrap! (map-get? shipments { shipment-id: shipment-id }) err-not-found))
      (tracking-info (unwrap! (map-get? shipment-tracking { shipment-id: shipment-id }) err-not-found))
      (current-time (get-current-time))
      (new-alert-level 
        (if (or (not container-integrity) (< temperature -10) (> temperature 50) (> pressure u2000))
          alert-critical
          alert-normal
        )
      )
    )
    (begin
      ;; Verify caller is authorized (carrier or shipper)
      (asserts! (or
        (is-eq tx-sender (get carrier shipment-info))
        (is-eq tx-sender (get shipper shipment-info))
        (is-contract-owner)
      ) err-unauthorized)
      
      ;; Update tracking information
      (map-set shipment-tracking
        { shipment-id: shipment-id }
        (merge tracking-info {
          current-location: current-location,
          latitude: latitude,
          longitude: longitude,
          temperature: temperature,
          pressure: pressure,
          container-integrity: container-integrity,
          last-ping: current-time,
          alert-level: new-alert-level
        })
      )
      
      ;; Update shipment last-update timestamp
      (map-set shipments
        { shipment-id: shipment-id }
        (merge shipment-info { last-update: current-time })
      )
      
      ;; Check if emergency response needed
      (if (requires-emergency-response new-alert-level)
        (begin
          (var-set active-emergencies (+ (var-get active-emergencies) u1))
          (ok { emergency-triggered: true, alert-level: new-alert-level })
        )
        (ok { emergency-triggered: false, alert-level: new-alert-level })
      )
    )
  )
)

;; Report safety incident
(define-public (report-incident
                 (shipment-id uint)
                 (incident-type uint)
                 (severity uint)
                 (location (string-ascii 100))
                 (description (string-ascii 500))
                 (authorities-notified (list 5 (string-ascii 100))))
  (let
    (
      (incident-id (var-get next-incident-id))
      (current-time (get-current-time))
      (shipment-info (unwrap! (map-get? shipments { shipment-id: shipment-id }) err-not-found))
    )
    (begin
      ;; Verify caller is authorized
      (asserts! (or
        (is-eq tx-sender (get carrier shipment-info))
        (is-eq tx-sender (get shipper shipment-info))
        (is-contract-owner)
      ) err-unauthorized)
      
      ;; Record incident
      (map-set incidents
        { incident-id: incident-id }
        {
          shipment-id: shipment-id,
          incident-type: incident-type,
          severity: severity,
          location: location,
          description: description,
          reported-by: tx-sender,
          report-time: current-time,
          response-time: none,
          resolved: false,
          damage-assessment: none,
          authorities-notified: authorities-notified
        }
      )
      
      ;; Update shipment status to emergency if severe
      (if (>= severity alert-emergency)
        (map-set shipments
          { shipment-id: shipment-id }
          (merge shipment-info {
            status: status-emergency,
            last-update: current-time
          })
        )
        true
      )
      
      ;; Update counters
      (var-set next-incident-id (+ incident-id u1))
      (var-set total-incidents (+ (var-get total-incidents) u1))
      
      (ok incident-id)
    )
  )
)

;; Add route checkpoint
(define-public (add-checkpoint
                 (shipment-id uint)
                 (location (string-ascii 100))
                 (checkpoint-type uint)
                 (compliance-status bool)
                 (notes (optional (string-ascii 200)))
                 (temperature-reading (optional int))
                 (pressure-reading (optional uint)))
  (let
    (
      (checkpoint-id (var-get next-checkpoint-id))
      (current-time (get-current-time))
      (shipment-info (unwrap! (map-get? shipments { shipment-id: shipment-id }) err-not-found))
    )
    (begin
      ;; Verify caller is authorized
      (asserts! (or
        (is-eq tx-sender (get carrier shipment-info))
        (is-contract-owner)
      ) err-unauthorized)
      
      ;; Record checkpoint
      (map-set checkpoints
        { checkpoint-id: checkpoint-id }
        {
          shipment-id: shipment-id,
          location: location,
          checkpoint-type: checkpoint-type,
          passed-at: current-time,
          inspector: (some tx-sender),
          compliance-status: compliance-status,
          notes: notes,
          temperature-reading: temperature-reading,
          pressure-reading: pressure-reading
        }
      )
      
      (var-set next-checkpoint-id (+ checkpoint-id u1))
      
      (ok checkpoint-id)
    )
  )
)

;; Update shipment status
(define-public (update-shipment-status
                 (shipment-id uint)
                 (new-status uint))
  (let
    (
      (shipment-info (unwrap! (map-get? shipments { shipment-id: shipment-id }) err-not-found))
      (current-time (get-current-time))
    )
    (begin
      ;; Verify caller is authorized
      (asserts! (or
        (is-eq tx-sender (get carrier shipment-info))
        (is-eq tx-sender (get shipper shipment-info))
        (is-eq tx-sender (get receiver shipment-info))
        (is-contract-owner)
      ) err-unauthorized)
      
      ;; Update shipment status
      (map-set shipments
        { shipment-id: shipment-id }
        (merge shipment-info {
          status: new-status,
          last-update: current-time
        })
      )
      
      (ok true)
    )
  )
)

;; Read-only functions

;; Get shipment information
(define-read-only (get-shipment (shipment-id uint))
  (map-get? shipments { shipment-id: shipment-id })
)

;; Get shipment tracking data
(define-read-only (get-shipment-tracking (shipment-id uint))
  (map-get? shipment-tracking { shipment-id: shipment-id })
)

;; Get incident information
(define-read-only (get-incident (incident-id uint))
  (map-get? incidents { incident-id: incident-id })
)

;; Get checkpoint information
(define-read-only (get-checkpoint (checkpoint-id uint))
  (map-get? checkpoints { checkpoint-id: checkpoint-id })
)

;; Get carrier information
(define-read-only (get-carrier-info (carrier principal))
  (map-get? authorized-carriers { carrier: carrier })
)

;; Get driver information
(define-read-only (get-driver-info (driver-license (string-ascii 20)))
  (map-get? certified-drivers { driver-license: driver-license })
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-shipments: (var-get total-shipments),
    total-incidents: (var-get total-incidents),
    active-emergencies: (var-get active-emergencies),
    next-shipment-id: (var-get next-shipment-id)
  }
)

;; Check if carrier is authorized
(define-read-only (is-carrier-authorized (carrier principal))
  (is-authorized-carrier carrier)
)

;; Check if driver is certified
(define-read-only (is-driver-certified-for-class (driver-license (string-ascii 20)) (hazmat-class uint))
  (is-driver-certified driver-license hazmat-class)
)
