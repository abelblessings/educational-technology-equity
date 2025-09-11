;; ===============================================
;; DIGITAL DIVIDE REDUCTION AND DEVICE ACCESS
;; ===============================================
;; Smart contract for managing device inventory, distribution,
;; student eligibility, and bridging the digital divide.

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u300))
(define-constant ERR-STUDENT-NOT-FOUND (err u301))
(define-constant ERR-DEVICE-NOT-FOUND (err u302))
(define-constant ERR-INSUFFICIENT-INVENTORY (err u303))
(define-constant ERR-STUDENT-NOT-ELIGIBLE (err u304))
(define-constant ERR-DEVICE-ALREADY-ASSIGNED (err u305))
(define-constant ERR-INVALID-PARAMETERS (err u306))
(define-constant ERR-PARTNER-NOT-FOUND (err u307))
(define-constant ERR-DISTRIBUTION-NOT-FOUND (err u308))
(define-constant ERR-ALREADY-REGISTERED (err u309))
(define-constant ERR-INCOME-THRESHOLD-EXCEEDED (err u310))
(define-constant ERR-DEVICE-TYPE-NOT_SUPPORTED (err u311))
(define-constant ERR-INVALID-CONDITION (err u312))

;; Contract constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant MAX-INCOME-THRESHOLD u300) ;; 300% of poverty line
(define-constant MIN-GRADE-LEVEL u1)
(define-constant MAX-GRADE-LEVEL u12)
(define-constant DEVICE-CONDITION-NEW u100)
(define-constant DEVICE-CONDITION-REFURBISHED u75)
(define-constant DEVICE-CONDITION-USED u50)

;; Data variables
(define-data-var next-student-id uint u1)
(define-data-var next-device-id uint u1)
(define-data-var next-partner-id uint u1)
(define-data-var next-distribution-id uint u1)
(define-data-var total-students-registered uint u0)
(define-data-var total-devices-distributed uint u0)
(define-data-var total-partners uint u0)

;; Student eligibility and profile
(define-map students
  { student-id: uint }
  {
    name: (string-ascii 100),
    email: (string-ascii 100),
    school: (string-ascii 100),
    grade-level: uint,
    income-level: uint, ;; Percentage of poverty line
    household-size: uint,
    registration-date: uint,
    eligibility-score: uint,
    is-eligible: bool,
    devices-received: uint,
    last-verification-date: uint
  })

;; Device inventory management
(define-map devices
  { device-id: uint }
  {
    device-type: (string-ascii 50), ;; laptop, tablet, smartphone, etc.
    brand: (string-ascii 50),
    model: (string-ascii 100),
    condition: uint, ;; 100=new, 75=refurbished, 50=used
    specifications: (string-ascii 200),
    serial-number: (string-ascii 100),
    donor: (string-ascii 100),
    acquisition-date: uint,
    is-available: bool,
    assigned-student: (optional uint),
    distribution-date: (optional uint)
  })

;; Device inventory by type
(define-map device-inventory
  { device-type: (string-ascii 50) }
  {
    total-count: uint,
    available-count: uint,
    distributed-count: uint,
    reserved-count: uint
  })

;; Partner organizations (donors, schools, NGOs)
(define-map partners
  { partner-id: uint }
  {
    name: (string-ascii 100),
    organization-type: (string-ascii 50), ;; donor, school, ngo, corporate
    contact-email: (string-ascii 100),
    location: (string-ascii 100),
    devices-donated: uint,
    students-served: uint,
    partnership-date: uint,
    is-active: bool
  })

;; Device distribution records
(define-map distributions
  { distribution-id: uint }
  {
    student-id: uint,
    device-id: uint,
    distribution-date: uint,
    pickup-location: (string-ascii 100),
    delivery-method: (string-ascii 50), ;; pickup, delivery, mail
    support-provided: (list 5 (string-ascii 100)), ;; training, warranty, etc.
    distribution-status: (string-ascii 20), ;; pending, completed, returned
    follow-up-date: (optional uint),
    satisfaction-score: (optional uint)
  })

;; Eligibility criteria weights
(define-map eligibility-criteria
  { criteria-name: (string-ascii 50) }
  {
    weight: uint, ;; Out of 100
    threshold: uint,
    is-active: bool
  })

;; Device request queue
(define-map device-requests
  { student-id: uint }
  {
    requested-device-type: (string-ascii 50),
    request-date: uint,
    priority-score: uint,
    justification: (string-ascii 300),
    status: (string-ascii 20), ;; pending, approved, fulfilled, denied
    approval-date: (optional uint)
  })

;; Impact tracking
(define-map student-impact
  { student-id: uint }
  {
    academic-improvement: uint, ;; Percentage improvement
    engagement-level: uint, ;; 1-10 scale
    digital-literacy-score: uint, ;; Before/after assessment
    device-utilization: uint, ;; Hours per week
    support-requests: uint,
    last-assessment-date: uint
  })

;; ===============================================
;; PUBLIC FUNCTIONS - STUDENT MANAGEMENT
;; ===============================================

;; Register a student for digital equity program
(define-public (register-student
  (name (string-ascii 100))
  (email (string-ascii 100))
  (school (string-ascii 100))
  (grade-level uint)
  (income-level uint)
  (household-size uint))
  (let (
    (student-id (var-get next-student-id))
    (current-block-height block-height)
    (eligibility-score (calculate-eligibility-score income-level household-size grade-level))
  )
    ;; Validate parameters
    (asserts! (and (> (len name) u0) (> (len email) u0) (> (len school) u0)) ERR-INVALID-PARAMETERS)
    (asserts! (and (>= grade-level MIN-GRADE-LEVEL) (<= grade-level MAX-GRADE-LEVEL)) ERR-INVALID-PARAMETERS)
    (asserts! (<= income-level MAX-INCOME-THRESHOLD) ERR-INCOME-THRESHOLD-EXCEEDED)
    (asserts! (> household-size u0) ERR-INVALID-PARAMETERS)
    
    ;; Check if not already registered
    (asserts! (is-none (map-get? students { student-id: student-id })) ERR-ALREADY-REGISTERED)
    
    ;; Create student record
    (map-set students
      { student-id: student-id }
      {
        name: name,
        email: email,
        school: school,
        grade-level: grade-level,
        income-level: income-level,
        household-size: household-size,
        registration-date: current-block-height,
        eligibility-score: eligibility-score,
        is-eligible: (>= eligibility-score u70), ;; 70% threshold for eligibility
        devices-received: u0,
        last-verification-date: current-block-height
      })
    
    ;; Update counters
    (var-set next-student-id (+ student-id u1))
    (var-set total-students-registered (+ (var-get total-students-registered) u1))
    
    (ok student-id)))

;; Update student eligibility verification
(define-public (verify-student-eligibility
  (student-id uint)
  (new-income-level uint)
  (new-household-size uint))
  (let (
    (student (unwrap! (map-get? students { student-id: student-id }) ERR-STUDENT-NOT-FOUND))
    (new-score (calculate-eligibility-score new-income-level new-household-size (get grade-level student)))
  )
    ;; Validate parameters
    (asserts! (<= new-income-level MAX-INCOME-THRESHOLD) ERR-INCOME-THRESHOLD-EXCEEDED)
    (asserts! (> new-household-size u0) ERR-INVALID-PARAMETERS)
    
    ;; Update student record
    (map-set students
      { student-id: student-id }
      (merge student {
        income-level: new-income-level,
        household-size: new-household-size,
        eligibility-score: new-score,
        is-eligible: (>= new-score u70),
        last-verification-date: block-height
      }))
    
    (ok new-score)))

;; ===============================================
;; PUBLIC FUNCTIONS - DEVICE MANAGEMENT
;; ===============================================

;; Add device to inventory
(define-public (add-device-to-inventory
  (device-type (string-ascii 50))
  (brand (string-ascii 50))
  (model (string-ascii 100))
  (condition uint)
  (specifications (string-ascii 200))
  (serial-number (string-ascii 100))
  (donor (string-ascii 100)))
  (let (
    (device-id (var-get next-device-id))
    (current-block-height block-height)
    (current-inventory (default-to
      { total-count: u0, available-count: u0, distributed-count: u0, reserved-count: u0 }
      (map-get? device-inventory { device-type: device-type })))
  )
    ;; Validate parameters
    (asserts! (and (> (len device-type) u0) (> (len brand) u0) (> (len model) u0)) ERR-INVALID-PARAMETERS)
    (asserts! (or (is-eq condition DEVICE-CONDITION-NEW)
                  (or (is-eq condition DEVICE-CONDITION-REFURBISHED)
                      (is-eq condition DEVICE-CONDITION-USED))) ERR-INVALID-CONDITION)
    
    ;; Create device record
    (map-set devices
      { device-id: device-id }
      {
        device-type: device-type,
        brand: brand,
        model: model,
        condition: condition,
        specifications: specifications,
        serial-number: serial-number,
        donor: donor,
        acquisition-date: current-block-height,
        is-available: true,
        assigned-student: none,
        distribution-date: none
      })
    
    ;; Update inventory counts
    (map-set device-inventory
      { device-type: device-type }
      {
        total-count: (+ (get total-count current-inventory) u1),
        available-count: (+ (get available-count current-inventory) u1),
        distributed-count: (get distributed-count current-inventory),
        reserved-count: (get reserved-count current-inventory)
      })
    
    ;; Update counter
    (var-set next-device-id (+ device-id u1))
    
    (ok device-id)))

;; Reserve device for student
(define-public (reserve-device (student-id uint) (device-id uint))
  (let (
    (student (unwrap! (map-get? students { student-id: student-id }) ERR-STUDENT-NOT-FOUND))
    (device (unwrap! (map-get? devices { device-id: device-id }) ERR-DEVICE-NOT-FOUND))
    (device-type (get device-type device))
    (inventory (unwrap! (map-get? device-inventory { device-type: device-type }) ERR-DEVICE-NOT-FOUND))
  )
    ;; Check eligibility and availability
    (asserts! (get is-eligible student) ERR-STUDENT-NOT-ELIGIBLE)
    (asserts! (get is-available device) ERR-DEVICE-ALREADY-ASSIGNED)
    (asserts! (is-none (get assigned-student device)) ERR-DEVICE-ALREADY-ASSIGNED)
    
    ;; Reserve device
    (map-set devices
      { device-id: device-id }
      (merge device {
        is-available: false,
        assigned-student: (some student-id)
      }))
    
    ;; Update inventory
    (map-set device-inventory
      { device-type: device-type }
      (merge inventory {
        available-count: (- (get available-count inventory) u1),
        reserved-count: (+ (get reserved-count inventory) u1)
      }))
    
    (ok device-id)))

;; ===============================================
;; PUBLIC FUNCTIONS - DISTRIBUTION MANAGEMENT
;; ===============================================

;; Distribute device to student
(define-public (distribute-device
  (student-id uint)
  (device-id uint)
  (pickup-location (string-ascii 100))
  (delivery-method (string-ascii 50))
  (support-provided (list 5 (string-ascii 100))))
  (let (
    (distribution-id (var-get next-distribution-id))
    (student (unwrap! (map-get? students { student-id: student-id }) ERR-STUDENT-NOT-FOUND))
    (device (unwrap! (map-get? devices { device-id: device-id }) ERR-DEVICE-NOT-FOUND))
    (device-type (get device-type device))
    (inventory (unwrap! (map-get? device-inventory { device-type: device-type }) ERR-DEVICE-NOT-FOUND))
    (current-block-height block-height)
  )
    ;; Validate preconditions
    (asserts! (get is-eligible student) ERR-STUDENT-NOT-ELIGIBLE)
    (asserts! (is-some (get assigned-student device)) ERR-DEVICE-NOT-FOUND)
    (asserts! (is-eq (unwrap-panic (get assigned-student device)) student-id) ERR-NOT-AUTHORIZED)
    
    ;; Create distribution record
    (map-set distributions
      { distribution-id: distribution-id }
      {
        student-id: student-id,
        device-id: device-id,
        distribution-date: current-block-height,
        pickup-location: pickup-location,
        delivery-method: delivery-method,
        support-provided: support-provided,
        distribution-status: "completed",
        follow-up-date: (some (+ current-block-height u1440)), ;; 10 days follow-up
        satisfaction-score: none
      })
    
    ;; Update device record
    (map-set devices
      { device-id: device-id }
      (merge device {
        distribution-date: (some current-block-height)
      }))
    
    ;; Update student record
    (map-set students
      { student-id: student-id }
      (merge student {
        devices-received: (+ (get devices-received student) u1)
      }))
    
    ;; Update inventory
    (map-set device-inventory
      { device-type: device-type }
      (merge inventory {
        reserved-count: (- (get reserved-count inventory) u1),
        distributed-count: (+ (get distributed-count inventory) u1)
      }))
    
    ;; Update counters
    (var-set next-distribution-id (+ distribution-id u1))
    (var-set total-devices-distributed (+ (var-get total-devices-distributed) u1))
    
    (ok distribution-id)))

;; ===============================================
;; PUBLIC FUNCTIONS - PARTNER MANAGEMENT
;; ===============================================

;; Register partner organization
(define-public (register-partner
  (name (string-ascii 100))
  (organization-type (string-ascii 50))
  (contact-email (string-ascii 100))
  (location (string-ascii 100)))
  (let (
    (partner-id (var-get next-partner-id))
    (current-block-height block-height)
  )
    ;; Validate parameters
    (asserts! (and (> (len name) u0) (> (len organization-type) u0)
                   (> (len contact-email) u0) (> (len location) u0)) ERR-INVALID-PARAMETERS)
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED) ;; Only contract owner can register partners
    
    ;; Create partner record
    (map-set partners
      { partner-id: partner-id }
      {
        name: name,
        organization-type: organization-type,
        contact-email: contact-email,
        location: location,
        devices-donated: u0,
        students-served: u0,
        partnership-date: current-block-height,
        is-active: true
      })
    
    ;; Update counters
    (var-set next-partner-id (+ partner-id u1))
    (var-set total-partners (+ (var-get total-partners) u1))
    
    (ok partner-id)))

;; ===============================================
;; PRIVATE FUNCTIONS
;; ===============================================

;; Calculate eligibility score based on multiple factors
(define-private (calculate-eligibility-score (income-level uint) (household-size uint) (grade-level uint))
  (let (
    (income-score (if (<= income-level u150) u40 ;; Very low income gets 40 points
                   (if (<= income-level u200) u30 ;; Low income gets 30 points
                    (if (<= income-level u250) u20 u10)))) ;; Higher income gets fewer points
    (household-score (if (>= household-size u5) u25 ;; Large families get more points
                      (if (>= household-size u3) u15 u10)))
    (grade-score (if (and (>= grade-level u6) (<= grade-level u12)) u25 ;; Middle/high school priority
                  (if (and (>= grade-level u3) (< grade-level u6)) u20 u15))) ;; Elementary gets less
    (base-score u10) ;; Everyone gets 10 base points
  )
    (+ income-score (+ household-score (+ grade-score base-score)))))

;; ===============================================
;; READ ONLY FUNCTIONS
;; ===============================================

;; Get student profile
(define-read-only (get-student-profile (student-id uint))
  (map-get? students { student-id: student-id }))

;; Get device details
(define-read-only (get-device-details (device-id uint))
  (map-get? devices { device-id: device-id }))

;; Get device inventory by type
(define-read-only (get-device-inventory (device-type (string-ascii 50)))
  (map-get? device-inventory { device-type: device-type }))

;; Get partner information
(define-read-only (get-partner-info (partner-id uint))
  (map-get? partners { partner-id: partner-id }))

;; Get distribution details
(define-read-only (get-distribution-details (distribution-id uint))
  (map-get? distributions { distribution-id: distribution-id }))

;; Get student impact data
(define-read-only (get-student-impact (student-id uint))
  (map-get? student-impact { student-id: student-id }))

;; Get platform statistics
(define-read-only (get-platform-statistics)
  {
    total-students-registered: (var-get total-students-registered),
    total-devices-distributed: (var-get total-devices-distributed),
    total-partners: (var-get total-partners)
  })

;; Check student eligibility
(define-read-only (check-eligibility (student-id uint))
  (match (map-get? students { student-id: student-id })
    student (ok (get is-eligible student))
    ERR-STUDENT-NOT-FOUND))


;; title: digital-divide-reduction-and-device-access
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

