(define-data-var admin principal tx-sender)

(define-map infrastructure-projects
  { project-id: uint }
  {
    name: (string-ascii 200),
    total-cost: uint,
    funding-required: uint,
    status: (string-ascii 50),
    completion-percentage: uint
  })

(define-map financing-options
  { option-id: uint }
  {
    project-id: uint,
    option-type: (string-ascii 100),
    amount: uint,
    interest-rate: uint,
    repayment-term: uint,
    available: bool
  })

(define-map credit-ratings
  { project-id: uint }
  {
    rating-score: uint,
    rating-category: (string-ascii 50),
    last-updated: uint,
    recommendation: (string-ascii 150)
  })

(define-map investor-relations
  { investor-id: uint, project-id: uint }
  {
    investment-amount: uint,
    investment-date: uint,
    expected-return: uint,
    status: (string-ascii 50)
  })

(define-map debt-management
  { debt-id: uint }
  {
    project-id: uint,
    principal-amount: uint,
    outstanding-balance: uint,
    monthly-payment: uint,
    maturity-date: uint
  })

(define-data-var next-project-id uint u0)
(define-data-var next-option-id uint u0)
(define-data-var next-investor-id uint u0)
(define-data-var next-debt-id uint u0)

(define-public (create-infrastructure-project (name (string-ascii 200)) (cost uint) (funding uint))
  (let ((project-id (var-get next-project-id)))
    (begin
      (asserts! (is-eq tx-sender (var-get admin)) (err u101))
      (asserts! (>= cost funding) (err u102))
      (map-set infrastructure-projects
        { project-id: project-id }
        {
          name: name,
          total-cost: cost,
          funding-required: funding,
          status: "PLANNING",
          completion-percentage: u0
        })
      (var-set next-project-id (+ project-id u1))
      (ok project-id))))

(define-public (add-financing-option (project-id uint) (opt-type (string-ascii 100)) (amount uint) (rate uint) (term uint))
  (let ((option-id (var-get next-option-id)))
    (begin
      (asserts! (is-eq tx-sender (var-get admin)) (err u101))
      (asserts! (is-some (map-get? infrastructure-projects { project-id: project-id })) (err u103))
      (asserts! (<= rate u100) (err u104))
      (map-set financing-options
        { option-id: option-id }
        {
          project-id: project-id,
          option-type: opt-type,
          amount: amount,
          interest-rate: rate,
          repayment-term: term,
          available: true
        })
      (var-set next-option-id (+ option-id u1))
      (ok option-id))))

(define-public (assign-credit-rating (project-id uint) (score uint) (category (string-ascii 50)) (rec (string-ascii 150)))
  (begin
    (asserts! (is-eq tx-sender (var-get admin)) (err u101))
    (asserts! (is-some (map-get? infrastructure-projects { project-id: project-id })) (err u103))
    (asserts! (<= score u1000) (err u105))
    (map-set credit-ratings
      { project-id: project-id }
      {
        rating-score: score,
        rating-category: category,
        last-updated: u0,
        recommendation: rec
      })
    (ok true)))

(define-public (register-investor (investor-id uint) (project-id uint) (amount uint) (expected-return uint))
  (begin
    (asserts! (is-some (map-get? infrastructure-projects { project-id: project-id })) (err u103))
    (map-set investor-relations
      { investor-id: investor-id, project-id: project-id }
      {
        investment-amount: amount,
        investment-date: u0,
        expected-return: expected-return,
        status: "ACTIVE"
      })
    (ok true)))

(define-public (record-debt (project-id uint) (principal uint) (monthly-pmt uint) (maturity uint))
  (let ((debt-id (var-get next-debt-id)))
    (begin
      (asserts! (is-eq tx-sender (var-get admin)) (err u101))
      (asserts! (is-some (map-get? infrastructure-projects { project-id: project-id })) (err u103))
      (map-set debt-management
        { debt-id: debt-id }
        {
          project-id: project-id,
          principal-amount: principal,
          outstanding-balance: principal,
          monthly-payment: monthly-pmt,
          maturity-date: maturity
        })
      (var-set next-debt-id (+ debt-id u1))
      (ok debt-id))))

(define-public (update-project-status (project-id uint) (status (string-ascii 50)) (completion uint))
  (begin
    (asserts! (is-eq tx-sender (var-get admin)) (err u101))
    (asserts! (<= completion u100) (err u106))
    (match (map-get? infrastructure-projects { project-id: project-id })
      project (begin
        (map-set infrastructure-projects
          { project-id: project-id }
          (merge project { status: status, completion-percentage: completion }))
        (ok true))
      (err u107))))

(define-read-only (get-project (project-id uint))
  (map-get? infrastructure-projects { project-id: project-id }))

(define-read-only (get-financing-option (option-id uint))
  (map-get? financing-options { option-id: option-id }))

(define-read-only (get-credit-rating (project-id uint))
  (map-get? credit-ratings { project-id: project-id }))

(define-read-only (get-investor-info (investor-id uint) (project-id uint))
  (map-get? investor-relations { investor-id: investor-id, project-id: project-id }))

(define-read-only (get-debt-info (debt-id uint))
  (map-get? debt-management { debt-id: debt-id }))

