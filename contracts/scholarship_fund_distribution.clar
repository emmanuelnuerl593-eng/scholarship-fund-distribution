;; title: scholarship_fund_distribution
;; version: 1.0.0
;; summary: Smart contract for Scholarship Fund Distribution

(define-constant ERR-NOT-FOUND (err u100))
(define-constant ERR-UNAUTHORIZED (err u101))
(define-constant ERR-INSUFFICIENT-BALANCE (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-ALREADY-DISTRIBUTED (err u104))
(define-constant ERR-NOT-ELIGIBLE (err u105))

(define-constant CONTRACT-OWNER tx-sender)

(define-data-var total-fund-balance uint u0)
(define-data-var scholarship-fund-name (string-ascii 256) "Global Scholarship Fund")
(define-data-var admin-address principal tx-sender)

(define-map scholars
  { scholar-id: uint }
  {
    name: (string-ascii 128),
    email: (string-ascii 256),
    school: (string-ascii 256),
    gpa: uint,
    registration-block: uint,
    status: (string-ascii 32)
  }
)

(define-map scholarships
  { scholarship-id: uint }
  {
    scholar-id: uint,
    amount: uint,
    distributed-amount: uint,
    distribution-date: uint,
    deadline: uint,
    status: (string-ascii 32)
  }
)

(define-map distributions
  { distribution-id: uint }
  {
    scholarship-id: uint,
    scholar-id: uint,
    amount: uint,
    distribution-block: uint,
    recipient-address: principal,
    status: (string-ascii 32)
  }
)

(define-data-var next-scholar-id uint u1)
(define-data-var next-scholarship-id uint u1)
(define-data-var next-distribution-id uint u1)

(define-public (register-scholar
  (name (string-ascii 128))
  (email (string-ascii 256))
  (school (string-ascii 256))
  (gpa uint))
  (let ((scholar-id (var-get next-scholar-id)))
    (begin
      (if (and (> gpa u0) (< gpa u400))
        (begin
          (map-set scholars
            { scholar-id: scholar-id }
            {
              name: name,
              email: email,
              school: school,
              gpa: gpa,
              registration-block: burn-block-height,
              status: "active"
            }
          )
          (var-set next-scholar-id (+ scholar-id u1))
          (ok scholar-id)
        )
        ERR-NOT-ELIGIBLE
      )
    )
  )
)

(define-public (create-scholarship
  (scholar-id uint)
  (amount uint)
  (deadline uint))
  (begin
    (if (or (not (is-eq tx-sender (var-get admin-address))) (not (is-eq tx-sender CONTRACT-OWNER)))
      ERR-UNAUTHORIZED
      (if (> amount u0)
        (let ((scholarship-id (var-get next-scholarship-id)))
          (begin
            (map-set scholarships
              { scholarship-id: scholarship-id }
              {
                scholar-id: scholar-id,
                amount: amount,
                distributed-amount: u0,
                distribution-date: burn-block-height,
                deadline: deadline,
                status: "pending"
              }
            )
            (var-set next-scholarship-id (+ scholarship-id u1))
            (var-set total-fund-balance (+ (var-get total-fund-balance) amount))
            (ok scholarship-id)
          )
        )
        ERR-INVALID-AMOUNT
      )
    )
  )
)

(define-public (distribute-scholarship
  (scholarship-id uint)
  (recipient-address principal)
  (distribution-amount uint))
  (begin
    (if (or (not (is-eq tx-sender (var-get admin-address))) (not (is-eq tx-sender CONTRACT-OWNER)))
      ERR-UNAUTHORIZED
      (match (map-get? scholarships { scholarship-id: scholarship-id })
        scholarship
          (if (> (var-get total-fund-balance) distribution-amount)
            (let ((distribution-id (var-get next-distribution-id)))
              (begin
                (map-set distributions
                  { distribution-id: distribution-id }
                  {
                    scholarship-id: scholarship-id,
                    scholar-id: (get scholar-id scholarship),
                    amount: distribution-amount,
                    distribution-block: burn-block-height,
                    recipient-address: recipient-address,
                    status: "completed"
                  }
                )
                (map-set scholarships
                  { scholarship-id: scholarship-id }
                  (merge scholarship {
                    distributed-amount: (+ (get distributed-amount scholarship) distribution-amount),
                    status: "distributed"
                  })
                )
                (var-set total-fund-balance (- (var-get total-fund-balance) distribution-amount))
                (var-set next-distribution-id (+ distribution-id u1))
                (ok distribution-id)
              )
            )
            ERR-INSUFFICIENT-BALANCE
          )
        ERR-NOT-FOUND
      )
    )
  )
)

(define-public (deposit-to-fund (amount uint))
  (begin
    (if (is-eq tx-sender CONTRACT-OWNER)
      (if (> amount u0)
        (begin
          (var-set total-fund-balance (+ (var-get total-fund-balance) amount))
          (ok amount)
        )
        ERR-INVALID-AMOUNT
      )
      ERR-UNAUTHORIZED
    )
  )
)

(define-read-only (get-scholar (scholar-id uint))
  (map-get? scholars { scholar-id: scholar-id })
)

(define-read-only (get-scholarship (scholarship-id uint))
  (map-get? scholarships { scholarship-id: scholarship-id })
)

(define-read-only (get-distribution (distribution-id uint))
  (map-get? distributions { distribution-id: distribution-id })
)

(define-read-only (get-fund-balance)
  (var-get total-fund-balance)
)

(define-read-only (get-fund-name)
  (var-get scholarship-fund-name)
)
