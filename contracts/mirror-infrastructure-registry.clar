;; Mirror Infrastructure Registry Contract
;; Tracks public mirrors with cleanliness status, crack assessments, and mounting security

;; Constants for error handling
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-STATUS (err u103))
(define-constant ERR-INVALID-CONDITION (err u104))

;; Define the contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Data structure for mirror information
(define-map mirrors
    { mirror-id: uint }
    {
        location: (string-ascii 200),
        installation-date: uint,
        mirror-type: (string-ascii 50),
        dimensions: (string-ascii 50),
        mounting-type: (string-ascii 50),
        cleanliness-status: uint, ;; 0=dirty, 1=acceptable, 2=clean, 3=pristine
        structural-integrity: uint, ;; 0=damaged, 1=fair, 2=good, 3=excellent
        crack-assessment: uint, ;; 0=severe, 1=moderate, 2=minor, 3=none
        mounting-security: uint, ;; 0=loose, 1=stable, 2=secure, 3=reinforced
        accessibility-rating: uint, ;; 0=poor, 1=limited, 2=good, 3=excellent
        last-inspection: uint,
        maintenance-priority: uint, ;; 1=urgent, 2=high, 3=medium, 4=low
        usage-frequency: uint, ;; daily usage count estimate
        vandalism-incidents: uint,
        total-cleanings: uint,
        is-active: bool
    }
)

;; Map to track mirror inspectors
(define-map authorized-inspectors
    { inspector: principal }
    { authorized: bool, registration-date: uint }
)

;; Map for maintenance history
(define-map maintenance-history
    { mirror-id: uint, maintenance-id: uint }
    {
        maintenance-type: (string-ascii 100),
        performed-by: principal,
        date-performed: uint,
        cost: uint,
        notes: (string-ascii 500)
    }
)

;; Counter for mirrors and maintenance records
(define-data-var next-mirror-id uint u1)
(define-data-var next-maintenance-id uint u1)
(define-data-var total-mirrors uint u0)

;; Public function to register a new mirror
(define-public (register-mirror 
    (location (string-ascii 200))
    (mirror-type (string-ascii 50))
    (dimensions (string-ascii 50))
    (mounting-type (string-ascii 50))
    (accessibility-rating uint)
)
    (let (
        (mirror-id (var-get next-mirror-id))
        (timestamp u1000000)
    )
        (asserts! (or (is-eq tx-sender CONTRACT-OWNER) 
                     (is-some (map-get? authorized-inspectors { inspector: tx-sender })))
                 ERR-UNAUTHORIZED)
        (asserts! (<= accessibility-rating u3) ERR-INVALID-CONDITION)
        
        (map-set mirrors
            { mirror-id: mirror-id }
            {
                location: location,
                installation-date: timestamp,
                mirror-type: mirror-type,
                dimensions: dimensions,
                mounting-type: mounting-type,
                cleanliness-status: u2, ;; default to clean
                structural-integrity: u3, ;; default to excellent
                crack-assessment: u3, ;; default to no cracks
                mounting-security: u2, ;; default to secure
                accessibility-rating: accessibility-rating,
                last-inspection: timestamp,
                maintenance-priority: u4, ;; default to low priority
                usage-frequency: u10, ;; default estimate
                vandalism-incidents: u0,
                total-cleanings: u0,
                is-active: true
            }
        )
        
        (var-set next-mirror-id (+ mirror-id u1))
        (var-set total-mirrors (+ (var-get total-mirrors) u1))
        (ok mirror-id)
    )
)

;; Function to update mirror status after inspection
(define-public (update-mirror-status
    (mirror-id uint)
    (cleanliness-status uint)
    (structural-integrity uint)
    (crack-assessment uint)
    (mounting-security uint)
    (maintenance-priority uint)
    (usage-frequency uint)
)
    (let (
        (mirror-data (map-get? mirrors { mirror-id: mirror-id }))
        (timestamp u1000000)
    )
        (asserts! (or (is-eq tx-sender CONTRACT-OWNER)
                     (is-some (map-get? authorized-inspectors { inspector: tx-sender })))
                 ERR-UNAUTHORIZED)
        (asserts! (is-some mirror-data) ERR-NOT-FOUND)
        (asserts! (and (<= cleanliness-status u3) (<= structural-integrity u3) 
                      (<= crack-assessment u3) (<= mounting-security u3)
                      (<= maintenance-priority u4) (> maintenance-priority u0))
                 ERR-INVALID-CONDITION)
        
        (map-set mirrors
            { mirror-id: mirror-id }
            (merge (unwrap! mirror-data ERR-NOT-FOUND)
                {
                    cleanliness-status: cleanliness-status,
                    structural-integrity: structural-integrity,
                    crack-assessment: crack-assessment,
                    mounting-security: mounting-security,
                    last-inspection: timestamp,
                    maintenance-priority: maintenance-priority,
                    usage-frequency: usage-frequency
                }
            )
        )
        (ok true)
    )
)

;; Function to record vandalism incident
(define-public (report-vandalism (mirror-id uint) (severity uint))
    (let (
        (mirror-data (map-get? mirrors { mirror-id: mirror-id }))
    )
        (asserts! (is-some mirror-data) ERR-NOT-FOUND)
        (asserts! (<= severity u3) ERR-INVALID-CONDITION)
        
        (map-set mirrors
            { mirror-id: mirror-id }
            (merge (unwrap! mirror-data ERR-NOT-FOUND)
                {
                    vandalism-incidents: (+ (get vandalism-incidents (unwrap! mirror-data ERR-NOT-FOUND)) u1),
                    maintenance-priority: (if (> severity u1) u1 u2) ;; urgent if severe
                }
            )
        )
        (ok true)
    )
)

;; Function to record maintenance completion
(define-public (record-maintenance
    (mirror-id uint)
    (maintenance-type (string-ascii 100))
    (cost uint)
    (notes (string-ascii 500))
)
    (let (
        (mirror-data (map-get? mirrors { mirror-id: mirror-id }))
        (maintenance-id (var-get next-maintenance-id))
        (timestamp u1000000)
    )
        (asserts! (or (is-eq tx-sender CONTRACT-OWNER)
                     (is-some (map-get? authorized-inspectors { inspector: tx-sender })))
                 ERR-UNAUTHORIZED)
        (asserts! (is-some mirror-data) ERR-NOT-FOUND)
        
        ;; Record maintenance history
        (map-set maintenance-history
            { mirror-id: mirror-id, maintenance-id: maintenance-id }
            {
                maintenance-type: maintenance-type,
                performed-by: tx-sender,
                date-performed: timestamp,
                cost: cost,
                notes: notes
            }
        )
        
        ;; Update mirror cleaning count if it's a cleaning
        (if (is-eq maintenance-type "cleaning")
            (map-set mirrors
                { mirror-id: mirror-id }
                (merge (unwrap! mirror-data ERR-NOT-FOUND)
                    {
                        total-cleanings: (+ (get total-cleanings (unwrap! mirror-data ERR-NOT-FOUND)) u1),
                        cleanliness-status: u3 ;; set to pristine after cleaning
                    }
                )
            )
            true
        )
        
        (var-set next-maintenance-id (+ maintenance-id u1))
        (ok maintenance-id)
    )
)

;; Function to authorize new inspectors
(define-public (authorize-inspector (inspector principal))
    (let (
        (timestamp u1000000)
    )
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
        (asserts! (is-none (map-get? authorized-inspectors { inspector: inspector })) ERR-ALREADY-EXISTS)
        
        (map-set authorized-inspectors
            { inspector: inspector }
            { authorized: true, registration-date: timestamp }
        )
        (ok true)
    )
)

;; Function to deactivate a mirror
(define-public (deactivate-mirror (mirror-id uint))
    (let (
        (mirror-data (map-get? mirrors { mirror-id: mirror-id }))
    )
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
        (asserts! (is-some mirror-data) ERR-NOT-FOUND)
        
        (map-set mirrors
            { mirror-id: mirror-id }
            (merge (unwrap! mirror-data ERR-NOT-FOUND)
                { is-active: false }
            )
        )
        (ok true)
    )
)

;; Read-only functions for querying data
(define-read-only (get-mirror-info (mirror-id uint))
    (map-get? mirrors { mirror-id: mirror-id })
)

(define-read-only (get-maintenance-record (mirror-id uint) (maintenance-id uint))
    (map-get? maintenance-history { mirror-id: mirror-id, maintenance-id: maintenance-id })
)

(define-read-only (is-inspector-authorized (inspector principal))
    (is-some (map-get? authorized-inspectors { inspector: inspector }))
)

(define-read-only (get-total-mirrors)
    (var-get total-mirrors)
)

(define-read-only (get-next-mirror-id)
    (var-get next-mirror-id)
)

;; Function to get mirrors requiring urgent maintenance
(define-read-only (get-urgent-maintenance-count)
    ;; This would require iteration in a full implementation
    ;; For now, return a placeholder
    u0
)

;; title: mirror-infrastructure-registry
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

