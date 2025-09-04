;; Farm Labor Management Contract
;; Manages seasonal workers, visa tracking, housing arrangements, and wage compliance for agricultural employers

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-WORKER-NOT-FOUND (err u101))
(define-constant ERR-INVALID-VISA-STATUS (err u102))
(define-constant ERR-HOUSING-OCCUPIED (err u103))
(define-constant ERR-INVALID-WAGE-AMOUNT (err u104))
(define-constant ERR-EMPLOYER-NOT-FOUND (err u105))

;; Data Variables
(define-data-var next-worker-id uint u1)
(define-data-var next-employer-id uint u1)
(define-data-var next-housing-id uint u1)

;; Data Maps
(define-map Workers
  { worker-id: uint }
  {
    name: (string-ascii 50),
    visa-type: (string-ascii 20),
    visa-expiry: uint,
    status: (string-ascii 20),
    employer-id: (optional uint),
    housing-id: (optional uint),
    hourly-wage: uint,
    total-hours-worked: uint
  }
)

(define-map Employers
  { employer-id: uint }
  {
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    contact-info: (string-ascii 100),
    active-workers: uint,
    compliance-status: bool
  }
)

(define-map Housing
  { housing-id: uint }
  {
    location: (string-ascii 100),
    capacity: uint,
    occupied: uint,
    employer-id: uint,
    safety-certified: bool
  }
)

(define-map WorkerHours
  { worker-id: uint, period: uint }
  { hours: uint, wage-paid: uint }
)

;; Private Functions
(define-private (is-valid-visa-status (status (string-ascii 20)))
  (or (is-eq status "active")
      (is-eq status "expired")
      (is-eq status "pending"))
)

(define-private (calculate-wages (hours uint) (rate uint))
  (* hours rate)
)

;; Read-Only Functions
(define-read-only (get-worker (worker-id uint))
  (map-get? Workers { worker-id: worker-id })
)

(define-read-only (get-employer (employer-id uint))
  (map-get? Employers { employer-id: employer-id })
)

(define-read-only (get-housing (housing-id uint))
  (map-get? Housing { housing-id: housing-id })
)

(define-read-only (get-worker-hours (worker-id uint) (period uint))
  (map-get? WorkerHours { worker-id: worker-id, period: period })
)

(define-read-only (check-visa-status (worker-id uint))
  (match (get-worker worker-id)
    worker (if (>= stacks-block-height (get visa-expiry worker))
             "expired"
             "active")
    "not-found"
  )
)

;; Public Functions
(define-public (register-employer (name (string-ascii 100)) (license (string-ascii 50)) (contact (string-ascii 100)))
  (let ((employer-id (var-get next-employer-id)))
    (map-set Employers
      { employer-id: employer-id }
      {
        name: name,
        license-number: license,
        contact-info: contact,
        active-workers: u0,
        compliance-status: true
      }
    )
    (var-set next-employer-id (+ employer-id u1))
    (ok employer-id)
  )
)

(define-public (register-worker 
    (name (string-ascii 50)) 
    (visa-type (string-ascii 20)) 
    (visa-expiry uint)
    (hourly-wage uint))
  (begin
    (asserts! (> hourly-wage u0) ERR-INVALID-WAGE-AMOUNT)
    (let ((worker-id (var-get next-worker-id)))
      (map-set Workers
        { worker-id: worker-id }
        {
          name: name,
          visa-type: visa-type,
          visa-expiry: visa-expiry,
          status: "available",
          employer-id: none,
          housing-id: none,
          hourly-wage: hourly-wage,
          total-hours-worked: u0
        }
      )
      (var-set next-worker-id (+ worker-id u1))
      (ok worker-id)
    )
  )
)

(define-public (create-housing 
    (location (string-ascii 100)) 
    (capacity uint) 
    (employer-id uint))
  (begin
    (asserts! (is-some (get-employer employer-id)) ERR-EMPLOYER-NOT-FOUND)
    (let ((housing-id (var-get next-housing-id)))
      (map-set Housing
        { housing-id: housing-id }
        {
          location: location,
          capacity: capacity,
          occupied: u0,
          employer-id: employer-id,
          safety-certified: false
        }
      )
      (var-set next-housing-id (+ housing-id u1))
      (ok housing-id)
    )
  )
)

(define-public (assign-worker (worker-id uint) (employer-id uint) (housing-id uint))
  (let ((worker (unwrap! (get-worker worker-id) ERR-WORKER-NOT-FOUND))
        (employer (unwrap! (get-employer employer-id) ERR-EMPLOYER-NOT-FOUND))
        (housing (unwrap! (get-housing housing-id) ERR-WORKER-NOT-FOUND)))
    (asserts! (< (get occupied housing) (get capacity housing)) ERR-HOUSING-OCCUPIED)
    (asserts! (is-eq (check-visa-status worker-id) "active") ERR-INVALID-VISA-STATUS)
    
    ;; Update worker assignment
    (map-set Workers
      { worker-id: worker-id }
      (merge worker {
        status: "assigned",
        employer-id: (some employer-id),
        housing-id: (some housing-id)
      })
    )
    
    ;; Update employer active workers
    (map-set Employers
      { employer-id: employer-id }
      (merge employer { active-workers: (+ (get active-workers employer) u1) })
    )
    
    ;; Update housing occupancy
    (map-set Housing
      { housing-id: housing-id }
      (merge housing { occupied: (+ (get occupied housing) u1) })
    )
    
    (ok true)
  )
)

(define-public (record-work-hours (worker-id uint) (period uint) (hours uint))
  (let ((worker (unwrap! (get-worker worker-id) ERR-WORKER-NOT-FOUND))
        (wage-amount (calculate-wages hours (get hourly-wage worker))))
    (asserts! (is-some (get employer-id worker)) ERR-NOT-AUTHORIZED)
    
    ;; Record hours and wages
    (map-set WorkerHours
      { worker-id: worker-id, period: period }
      { hours: hours, wage-paid: wage-amount }
    )
    
    ;; Update total hours worked
    (map-set Workers
      { worker-id: worker-id }
      (merge worker { total-hours-worked: (+ (get total-hours-worked worker) hours) })
    )
    
    (ok wage-amount)
  )
)

(define-public (update-visa-status (worker-id uint) (new-expiry uint))
  (let ((worker (unwrap! (get-worker worker-id) ERR-WORKER-NOT-FOUND)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (map-set Workers
      { worker-id: worker-id }
      (merge worker { visa-expiry: new-expiry })
    )
    (ok true)
  )
)

(define-public (certify-housing (housing-id uint))
  (let ((housing (unwrap! (get-housing housing-id) ERR-WORKER-NOT-FOUND)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (map-set Housing
      { housing-id: housing-id }
      (merge housing { safety-certified: true })
    )
    (ok true)
  )
)

