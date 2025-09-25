(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-account-suspended (err u102))
(define-constant err-payment-overdue (err u103))
(define-constant err-invalid-amount (err u104))

(define-map customer-accounts
  { account-id: uint }
  {
    customer: principal,
    service-address: (string-ascii 150),
    account-type: (string-ascii 30),
    connection-date: uint,
    status: (string-ascii 20),
    current-balance: uint,
    last-payment: uint
  }
)

(define-map billing-records
  { bill-id: uint }
  {
    account-id: uint,
    billing-period: uint,
    kwh-used: uint,
    rate-per-kwh: uint,
    base-charge: uint,
    taxes-fees: uint,
    total-amount: uint,
    due-date: uint,
    paid: bool
  }
)

(define-map outage-reports
  { report-id: uint }
  {
    reporter: principal,
    location: (string-ascii 150),
    outage-type: (string-ascii 50),
    report-time: uint,
    estimated-restoration: (optional uint),
    status: (string-ascii 20),
    affected-customers: uint
  }
)

(define-map efficiency-programs
  { program-id: uint }
  {
    program-name: (string-ascii 100),
    description: (string-ascii 200),
    incentive-amount: uint,
    eligibility-criteria: (string-ascii 150),
    active: bool,
    total-participants: uint
  }
)

(define-map program-enrollments
  { enrollment-id: uint }
  {
    account-id: uint,
    program-id: uint,
    enrollment-date: uint,
    completion-status: (string-ascii 20),
    incentive-earned: uint
  }
)

(define-data-var next-account-id uint u1)
(define-data-var next-bill-id uint u1)
(define-data-var next-report-id uint u1)
(define-data-var next-program-id uint u1)
(define-data-var next-enrollment-id uint u1)

(define-public (create-customer-account (service-address (string-ascii 150)) (account-type (string-ascii 30)))
  (let ((account-id (var-get next-account-id)))
    (begin
      (map-set customer-accounts
        { account-id: account-id }
        {
          customer: tx-sender,
          service-address: service-address,
          account-type: account-type,
          connection-date: stacks-block-height,
          status: "active",
          current-balance: u0,
          last-payment: u0
        }
      )
      (var-set next-account-id (+ account-id u1))
      (ok account-id)
    )
  )
)

(define-public (generate-bill (account-id uint) (billing-period uint) (kwh-used uint) (rate-per-kwh uint) (base-charge uint) (taxes-fees uint))
  (if (is-eq tx-sender contract-owner)
    (let 
      (
        (bill-id (var-get next-bill-id))
        (total-amount (+ base-charge (+ (* kwh-used rate-per-kwh) taxes-fees)))
        (due-date (+ stacks-block-height u2016))
      )
      (begin
        (map-set billing-records
          { bill-id: bill-id }
          {
            account-id: account-id,
            billing-period: billing-period,
            kwh-used: kwh-used,
            rate-per-kwh: rate-per-kwh,
            base-charge: base-charge,
            taxes-fees: taxes-fees,
            total-amount: total-amount,
            due-date: due-date,
            paid: false
          }
        )
        (var-set next-bill-id (+ bill-id u1))
        (ok bill-id)
      )
    )
    err-owner-only
  )
)

(define-public (process-payment (bill-id uint) (payment-amount uint))
  (let ((bill (map-get? billing-records { bill-id: bill-id })))
    (match bill
      bill-data
      (if (is-eq payment-amount (get total-amount bill-data))
        (begin
          (map-set billing-records
            { bill-id: bill-id }
            (merge bill-data { paid: true })
          )
          (ok true)
        )
        err-invalid-amount
      )
      err-not-found
    )
  )
)

(define-public (report-outage (location (string-ascii 150)) (outage-type (string-ascii 50)) (affected-customers uint))
  (let ((report-id (var-get next-report-id)))
    (begin
      (map-set outage-reports
        { report-id: report-id }
        {
          reporter: tx-sender,
          location: location,
          outage-type: outage-type,
          report-time: stacks-block-height,
          estimated-restoration: none,
          status: "reported",
          affected-customers: affected-customers
        }
      )
      (var-set next-report-id (+ report-id u1))
      (ok report-id)
    )
  )
)

(define-public (update-outage-status (report-id uint) (new-status (string-ascii 20)) (estimated-restoration (optional uint)))
  (if (is-eq tx-sender contract-owner)
    (let ((report (map-get? outage-reports { report-id: report-id })))
      (match report
        report-data
        (begin
          (map-set outage-reports
            { report-id: report-id }
            (merge report-data {
              status: new-status,
              estimated-restoration: estimated-restoration
            })
          )
          (ok true)
        )
        err-not-found
      )
    )
    err-owner-only
  )
)

(define-public (create-efficiency-program (program-name (string-ascii 100)) (description (string-ascii 200)) (incentive-amount uint) (eligibility-criteria (string-ascii 150)))
  (if (is-eq tx-sender contract-owner)
    (let ((program-id (var-get next-program-id)))
      (begin
        (map-set efficiency-programs
          { program-id: program-id }
          {
            program-name: program-name,
            description: description,
            incentive-amount: incentive-amount,
            eligibility-criteria: eligibility-criteria,
            active: true,
            total-participants: u0
          }
        )
        (var-set next-program-id (+ program-id u1))
        (ok program-id)
      )
    )
    err-owner-only
  )
)

(define-public (enroll-in-program (account-id uint) (program-id uint))
  (let ((enrollment-id (var-get next-enrollment-id)))
    (begin
      (map-set program-enrollments
        { enrollment-id: enrollment-id }
        {
          account-id: account-id,
          program-id: program-id,
          enrollment-date: stacks-block-height,
          completion-status: "enrolled",
          incentive-earned: u0
        }
      )
      (var-set next-enrollment-id (+ enrollment-id u1))
      (ok enrollment-id)
    )
  )
)

(define-public (complete-program (enrollment-id uint))
  (if (is-eq tx-sender contract-owner)
    (let ((enrollment (map-get? program-enrollments { enrollment-id: enrollment-id })))
      (match enrollment
        enrollment-data
        (let ((program (map-get? efficiency-programs { program-id: (get program-id enrollment-data) })))
          (match program
            program-data
            (begin
              (map-set program-enrollments
                { enrollment-id: enrollment-id }
                (merge enrollment-data {
                  completion-status: "completed",
                  incentive-earned: (get incentive-amount program-data)
                })
              )
              (ok true)
            )
            err-not-found
          )
        )
        err-not-found
      )
    )
    err-owner-only
  )
)

(define-read-only (get-customer-account (account-id uint))
  (map-get? customer-accounts { account-id: account-id })
)

(define-read-only (get-billing-record (bill-id uint))
  (map-get? billing-records { bill-id: bill-id })
)

(define-read-only (get-outage-report (report-id uint))
  (map-get? outage-reports { report-id: report-id })
)

(define-read-only (get-efficiency-program (program-id uint))
  (map-get? efficiency-programs { program-id: program-id })
)

(define-read-only (get-program-enrollment (enrollment-id uint))
  (map-get? program-enrollments { enrollment-id: enrollment-id })
)

