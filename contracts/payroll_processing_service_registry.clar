;; title: payroll_processing_service_registry
;; version: 1.0.0
;; summary: Smart contract for Payroll Processing Service Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-NOT-ACTIVE u403)

(define-data-var contract-owner principal tx-sender)
(define-data-var service-counter uint u0)

(define-map services
  { service-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    description: (string-ascii 256),
    fee-percentage: uint,
    is-active: bool,
    created-at: uint,
    total-payrolls-processed: uint
  }
)

(define-map service-registrations
  { principal: principal }
  { service-id: uint }
)

(define-map payroll-records
  { payroll-id: uint }
  {
    service-id: uint,
    employer: principal,
    employee-count: uint,
    total-amount: uint,
    processed-at: uint,
    status: (string-ascii 20)
  }
)

(define-data-var payroll-counter uint u0)

(define-public (register-service (name (string-ascii 100)) (description (string-ascii 256)) (fee-percentage uint))
  (let
    ((service-id (var-get service-counter))
     (caller tx-sender))
    (if (> fee-percentage u100)
      (err ERR-INVALID-INPUT)
      (begin
        (map-set services
          { service-id: service-id }
          {
            owner: caller,
            name: name,
            description: description,
            fee-percentage: fee-percentage,
            is-active: true,
            created-at: burn-block-height,
            total-payrolls-processed: u0
          }
        )
        (map-set service-registrations
          { principal: caller }
          { service-id: service-id }
        )
        (var-set service-counter (+ service-id u1))
        (ok service-id)
      )
    )
  )
)

(define-public (deactivate-service (service-id uint))
  (match (map-get? services { service-id: service-id })
    service
    (if (is-eq (get owner service) tx-sender)
      (begin
        (map-set services
          { service-id: service-id }
          (merge service { is-active: false })
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (process-payroll (service-id uint) (employer principal) (employee-count uint) (total-amount uint))
  (match (map-get? services { service-id: service-id })
    service
    (if (not (get is-active service))
      (err ERR-NOT-ACTIVE)
      (let ((payroll-id (var-get payroll-counter)))
        (map-set payroll-records
          { payroll-id: payroll-id }
          {
            service-id: service-id,
            employer: employer,
            employee-count: employee-count,
            total-amount: total-amount,
            processed-at: burn-block-height,
            status: "completed"
          }
        )
        (map-set services
          { service-id: service-id }
          (merge service { total-payrolls-processed: (+ (get total-payrolls-processed service) u1) })
        )
        (var-set payroll-counter (+ payroll-id u1))
        (ok payroll-id)
      )
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (update-service-fee (service-id uint) (new-fee uint))
  (if (> new-fee u100)
    (err ERR-INVALID-INPUT)
    (match (map-get? services { service-id: service-id })
      service
      (if (is-eq (get owner service) tx-sender)
        (begin
          (map-set services
            { service-id: service-id }
            (merge service { fee-percentage: new-fee })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-service (service-id uint))
  (map-get? services { service-id: service-id })
)

(define-read-only (get-service-by-owner (owner principal))
  (map-get? service-registrations { principal: owner })
)

(define-read-only (get-payroll-record (payroll-id uint))
  (map-get? payroll-records { payroll-id: payroll-id })
)
