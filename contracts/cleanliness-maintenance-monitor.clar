;; Cleanliness Maintenance Monitor Contract
;; Coordinate regular cleaning, graffiti removal, and replacement of damaged mirrors

;; Error constants
(define-constant ERR-UNAUTHORIZED (err u200))
(define-constant ERR-NOT-FOUND (err u201))
(define-constant ERR-ALREADY-EXISTS (err u202))
(define-constant ERR-INVALID-INPUT (err u203))
(define-constant ERR-SCHEDULING-CONFLICT (err u204))
(define-constant ERR-INSUFFICIENT-SUPPLIES (err u205))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Cleaning schedule data structure
(define-map cleaning-schedules
    { schedule-id: uint }
    {
        mirror-id: uint,
        frequency-days: uint, ;; cleaning frequency in days
        last-cleaned: uint, ;; timestamp of last cleaning
        next-scheduled: uint, ;; timestamp of next scheduled cleaning
        priority-level: uint, ;; 1=urgent, 2=high, 3=normal, 4=low
        assigned-cleaner: (optional principal),
        estimated-duration: uint, ;; minutes
        cleaning-type: (string-ascii 50), ;; basic, deep, graffiti-removal, etc.
        special-requirements: (string-ascii 200),
        is-active: bool
    }
)

;; Cleaning crews and their capabilities
(define-map cleaning-crews
    { crew-id: principal }
    {
        crew-name: (string-ascii 100),
        specializations: (list 5 (string-ascii 50)),
        max-daily-cleanings: uint,
        equipment-level: uint, ;; 1=basic, 2=standard, 3=advanced, 4=specialized
        current-assignments: uint,
        total-completed: uint,
        average-rating: uint, ;; out of 100
        is-available: bool,
        registration-date: uint
    }
)

;; Supply inventory tracking
(define-map supply-inventory
    { supply-id: uint }
    {
        supply-name: (string-ascii 100),
        current-quantity: uint,
        minimum-threshold: uint,
        unit-cost: uint, ;; in microSTX
        supplier: (string-ascii 100),
        last-restocked: uint,
        expiration-date: uint,
        supply-category: (string-ascii 50) ;; cleaning-solution, tools, protective-gear
    }
)

;; Cleaning completion records
(define-map cleaning-records
    { record-id: uint }
    {
        schedule-id: uint,
        mirror-id: uint,
        performed-by: principal,
        start-time: uint,
        completion-time: uint,
        cleaning-quality: uint, ;; 1-10 scale
        supplies-used: (list 10 uint), ;; supply IDs
        before-condition: uint, ;; 0-3 cleanliness scale
        after-condition: uint, ;; 0-3 cleanliness scale
        issues-found: (string-ascii 500),
        photos-hash: (optional (string-ascii 64)), ;; IPFS hash for before/after photos
        cost: uint
    }
)

;; Graffiti removal tracking
(define-map graffiti-incidents
    { incident-id: uint }
    {
        mirror-id: uint,
        reported-by: principal,
        report-time: uint,
        severity: uint, ;; 1=minor, 2=moderate, 3=severe, 4=extensive
        graffiti-type: (string-ascii 50), ;; paint, marker, etching, sticker
        removal-difficulty: uint, ;; 1=easy, 2=moderate, 3=difficult, 4=requires-replacement
        assigned-crew: (optional principal),
        estimated-cost: uint,
        removal-scheduled: uint,
        removal-completed: uint,
        before-photo: (optional (string-ascii 64)),
        after-photo: (optional (string-ascii 64)),
        is-resolved: bool
    }
)

;; Data variables for counters
(define-data-var next-schedule-id uint u1)
(define-data-var next-record-id uint u1)
(define-data-var next-supply-id uint u1)
(define-data-var next-incident-id uint u1)
(define-data-var total-cleanings-this-month uint u0)

;; Create a new cleaning schedule
(define-public (create-cleaning-schedule
    (mirror-id uint)
    (frequency-days uint)
    (priority-level uint)
    (cleaning-type (string-ascii 50))
    (estimated-duration uint)
    (special-requirements (string-ascii 200))
)
    (let (
        (schedule-id (var-get next-schedule-id))
        (current-time u1000000)
        (next-cleaning (+ current-time (* frequency-days u86400))) ;; convert days to seconds
    )
        (asserts! (or (is-eq tx-sender CONTRACT-OWNER)
                     (is-some (map-get? cleaning-crews { crew-id: tx-sender })))
                 ERR-UNAUTHORIZED)
        (asserts! (and (> frequency-days u0) (<= frequency-days u365)
                      (<= priority-level u4) (> priority-level u0))
                 ERR-INVALID-INPUT)
        
        (map-set cleaning-schedules
            { schedule-id: schedule-id }
            {
                mirror-id: mirror-id,
                frequency-days: frequency-days,
                last-cleaned: u0,
                next-scheduled: next-cleaning,
                priority-level: priority-level,
                assigned-cleaner: none,
                estimated-duration: estimated-duration,
                cleaning-type: cleaning-type,
                special-requirements: special-requirements,
                is-active: true
            }
        )
        
        (var-set next-schedule-id (+ schedule-id u1))
        (ok schedule-id)
    )
)

;; Register a new cleaning crew
(define-public (register-cleaning-crew
    (crew-name (string-ascii 100))
    (specializations (list 5 (string-ascii 50)))
    (max-daily-cleanings uint)
    (equipment-level uint)
)
    (let (
        (current-time u1000000)
    )
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
        (asserts! (is-none (map-get? cleaning-crews { crew-id: tx-sender })) ERR-ALREADY-EXISTS)
        (asserts! (and (> max-daily-cleanings u0) (<= equipment-level u4) (> equipment-level u0))
                 ERR-INVALID-INPUT)
        
        (map-set cleaning-crews
            { crew-id: tx-sender }
            {
                crew-name: crew-name,
                specializations: specializations,
                max-daily-cleanings: max-daily-cleanings,
                equipment-level: equipment-level,
                current-assignments: u0,
                total-completed: u0,
                average-rating: u80, ;; default rating
                is-available: true,
                registration-date: current-time
            }
        )
        (ok true)
    )
)

;; Assign cleaning crew to a schedule
(define-public (assign-crew-to-schedule (schedule-id uint) (crew-id principal))
    (let (
        (schedule-data (map-get? cleaning-schedules { schedule-id: schedule-id }))
        (crew-data (map-get? cleaning-crews { crew-id: crew-id }))
    )
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
        (asserts! (is-some schedule-data) ERR-NOT-FOUND)
        (asserts! (is-some crew-data) ERR-NOT-FOUND)
        (asserts! (get is-available (unwrap! crew-data ERR-NOT-FOUND)) ERR-SCHEDULING-CONFLICT)
        
        ;; Update schedule with assigned crew
        (map-set cleaning-schedules
            { schedule-id: schedule-id }
            (merge (unwrap! schedule-data ERR-NOT-FOUND)
                { assigned-cleaner: (some crew-id) }
            )
        )
        
        ;; Update crew assignments
        (map-set cleaning-crews
            { crew-id: crew-id }
            (merge (unwrap! crew-data ERR-NOT-FOUND)
                { current-assignments: (+ (get current-assignments (unwrap! crew-data ERR-NOT-FOUND)) u1) }
            )
        )
        
        (ok true)
    )
)

;; Record completion of a cleaning task
(define-public (complete-cleaning
    (schedule-id uint)
    (start-time uint)
    (completion-time uint)
    (cleaning-quality uint)
    (before-condition uint)
    (after-condition uint)
    (supplies-used (list 10 uint))
    (issues-found (string-ascii 500))
    (cost uint)
)
    (let (
        (record-id (var-get next-record-id))
        (schedule-data (map-get? cleaning-schedules { schedule-id: schedule-id }))
        (crew-data (map-get? cleaning-crews { crew-id: tx-sender }))
        (next-cleaning (+ completion-time (* (get frequency-days (unwrap! schedule-data ERR-NOT-FOUND)) u86400)))
    )
        (asserts! (is-some schedule-data) ERR-NOT-FOUND)
        (asserts! (is-some crew-data) ERR-NOT-FOUND)
        (asserts! (and (<= cleaning-quality u10) (> cleaning-quality u0)
                      (<= before-condition u3) (<= after-condition u3)
                      (> completion-time start-time))
                 ERR-INVALID-INPUT)
        
        ;; Record the cleaning completion
        (map-set cleaning-records
            { record-id: record-id }
            {
                schedule-id: schedule-id,
                mirror-id: (get mirror-id (unwrap! schedule-data ERR-NOT-FOUND)),
                performed-by: tx-sender,
                start-time: start-time,
                completion-time: completion-time,
                cleaning-quality: cleaning-quality,
                supplies-used: supplies-used,
                before-condition: before-condition,
                after-condition: after-condition,
                issues-found: issues-found,
                photos-hash: none,
                cost: cost
            }
        )
        
        ;; Update schedule with last cleaned time and next scheduled time
        (map-set cleaning-schedules
            { schedule-id: schedule-id }
            (merge (unwrap! schedule-data ERR-NOT-FOUND)
                {
                    last-cleaned: completion-time,
                    next-scheduled: next-cleaning
                }
            )
        )
        
        ;; Update crew statistics
        (map-set cleaning-crews
            { crew-id: tx-sender }
            (merge (unwrap! crew-data ERR-NOT-FOUND)
                {
                    total-completed: (+ (get total-completed (unwrap! crew-data ERR-NOT-FOUND)) u1),
                    current-assignments: (- (get current-assignments (unwrap! crew-data ERR-NOT-FOUND)) u1)
                }
            )
        )
        
        (var-set next-record-id (+ record-id u1))
        (var-set total-cleanings-this-month (+ (var-get total-cleanings-this-month) u1))
        (ok record-id)
    )
)

;; Report graffiti incident
(define-public (report-graffiti
    (mirror-id uint)
    (severity uint)
    (graffiti-type (string-ascii 50))
    (removal-difficulty uint)
    (estimated-cost uint)
)
    (let (
        (incident-id (var-get next-incident-id))
        (current-time u1000000)
    )
        (asserts! (and (<= severity u4) (> severity u0)
                      (<= removal-difficulty u4) (> removal-difficulty u0))
                 ERR-INVALID-INPUT)
        
        (map-set graffiti-incidents
            { incident-id: incident-id }
            {
                mirror-id: mirror-id,
                reported-by: tx-sender,
                report-time: current-time,
                severity: severity,
                graffiti-type: graffiti-type,
                removal-difficulty: removal-difficulty,
                assigned-crew: none,
                estimated-cost: estimated-cost,
                removal-scheduled: u0,
                removal-completed: u0,
                before-photo: none,
                after-photo: none,
                is-resolved: false
            }
        )
        
        (var-set next-incident-id (+ incident-id u1))
        (ok incident-id)
    )
)

;; Add supply to inventory
(define-public (add-supply
    (supply-name (string-ascii 100))
    (initial-quantity uint)
    (minimum-threshold uint)
    (unit-cost uint)
    (supplier (string-ascii 100))
    (expiration-date uint)
    (supply-category (string-ascii 50))
)
    (let (
        (supply-id (var-get next-supply-id))
        (current-time u1000000)
    )
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
        
        (map-set supply-inventory
            { supply-id: supply-id }
            {
                supply-name: supply-name,
                current-quantity: initial-quantity,
                minimum-threshold: minimum-threshold,
                unit-cost: unit-cost,
                supplier: supplier,
                last-restocked: current-time,
                expiration-date: expiration-date,
                supply-category: supply-category
            }
        )
        
        (var-set next-supply-id (+ supply-id u1))
        (ok supply-id)
    )
)

;; Read-only functions
(define-read-only (get-cleaning-schedule (schedule-id uint))
    (map-get? cleaning-schedules { schedule-id: schedule-id })
)

(define-read-only (get-crew-info (crew-id principal))
    (map-get? cleaning-crews { crew-id: crew-id })
)

(define-read-only (get-cleaning-record (record-id uint))
    (map-get? cleaning-records { record-id: record-id })
)

(define-read-only (get-graffiti-incident (incident-id uint))
    (map-get? graffiti-incidents { incident-id: incident-id })
)

(define-read-only (get-supply-info (supply-id uint))
    (map-get? supply-inventory { supply-id: supply-id })
)

(define-read-only (get-monthly-cleaning-count)
    (var-get total-cleanings-this-month)
)

(define-read-only (get-next-schedule-id)
    (var-get next-schedule-id)
)

;; title: cleanliness-maintenance-monitor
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

