(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-status (err u104))

(define-map grant-consultants principal
  {
    consultant-name: (string-ascii 100),
    active: bool,
    total-applications: uint,
    successful-grants: uint
  }
)

(define-map grant-opportunities uint
  {
    opportunity-name: (string-ascii 200),
    funding-agency: (string-ascii 100),
    deadline-block: uint,
    max-award-amount: uint,
    consultant: principal,
    identified-block: uint
  }
)

(define-map grant-applications uint
  {
    opportunity-id: uint,
    applicant: principal,
    consultant: principal,
    budget-amount: uint,
    status: (string-ascii 20),
    submission-block: uint
  }
)

(define-data-var opportunity-nonce uint u0)
(define-data-var application-nonce uint u0)

(define-read-only (get-consultant (consultant principal))
  (map-get? grant-consultants consultant)
)

(define-read-only (get-opportunity (opportunity-id uint))
  (map-get? grant-opportunities opportunity-id)
)

(define-read-only (get-application (application-id uint))
  (map-get? grant-applications application-id)
)

(define-public (register-consultant (consultant-name (string-ascii 100)))
  (let ((consultant tx-sender))
    (asserts! (is-none (map-get? grant-consultants consultant)) err-already-exists)
    (ok (map-set grant-consultants consultant
      {
        consultant-name: consultant-name,
        active: true,
        total-applications: u0,
        successful-grants: u0
      }
    ))
  )
)

(define-public (create-opportunity (opportunity-name (string-ascii 200)) (funding-agency (string-ascii 100)) (deadline-block uint) (max-award uint))
  (let
    (
      (consultant tx-sender)
      (opportunity-id (+ (var-get opportunity-nonce) u1))
      (consultant-data (unwrap! (map-get? grant-consultants consultant) err-not-found))
    )
    (asserts! (get active consultant-data) err-unauthorized)
    (map-set grant-opportunities opportunity-id
      {
        opportunity-name: opportunity-name,
        funding-agency: funding-agency,
        deadline-block: deadline-block,
        max-award-amount: max-award,
        consultant: consultant,
        identified-block: stacks-block-height
      }
    )
    (var-set opportunity-nonce opportunity-id)
    (ok opportunity-id)
  )
)

(define-public (submit-application (opportunity-id uint) (applicant principal) (budget-amount uint))
  (let
    (
      (consultant tx-sender)
      (application-id (+ (var-get application-nonce) u1))
      (opportunity (unwrap! (map-get? grant-opportunities opportunity-id) err-not-found))
      (consultant-data (unwrap! (map-get? grant-consultants consultant) err-not-found))
    )
    (asserts! (is-eq consultant (get consultant opportunity)) err-unauthorized)
    (map-set grant-applications application-id
      {
        opportunity-id: opportunity-id,
        applicant: applicant,
        consultant: consultant,
        budget-amount: budget-amount,
        status: "submitted",
        submission-block: stacks-block-height
      }
    )
    (map-set grant-consultants consultant
      (merge consultant-data {
        total-applications: (+ (get total-applications consultant-data) u1)
      })
    )
    (var-set application-nonce application-id)
    (ok application-id)
  )
)

(define-public (update-application-status (application-id uint) (new-status (string-ascii 20)))
  (let
    (
      (application (unwrap! (map-get? grant-applications application-id) err-not-found))
      (consultant-data (unwrap! (map-get? grant-consultants (get consultant application)) err-not-found))
    )
    (asserts! (is-eq tx-sender (get consultant application)) err-unauthorized)
    (map-set grant-applications application-id
      (merge application { status: new-status })
    )
    (if (is-eq new-status "awarded")
      (ok (map-set grant-consultants (get consultant application)
        (merge consultant-data {
          successful-grants: (+ (get successful-grants consultant-data) u1)
        })
      ))
      (ok true)
    )
  )
)

(define-public (deactivate-consultant)
  (let
    (
      (consultant tx-sender)
      (consultant-data (unwrap! (map-get? grant-consultants consultant) err-not-found))
    )
    (ok (map-set grant-consultants consultant
      (merge consultant-data { active: false })
    ))
  )
)

