(define-map employees
  { employee-id: uint }
  {
    name: (string-ascii 50),
    position: (string-ascii 40),
    salary: uint,
    classification: (string-ascii 30),
    hire-date: uint,
    department: (string-ascii 30)
  }
)

(define-map salary-surveys
  { survey-id: uint }
  {
    market-position: (string-ascii 40),
    median-salary: uint,
    percentile-25: uint,
    percentile-75: uint,
    survey-date: uint,
    active: bool
  }
)

(define-map pay-bands
  { grade-level: uint }
  {
    minimum-salary: uint,
    midpoint-salary: uint,
    maximum-salary: uint,
    adjustments-available: uint,
    updated-date: uint
  }
)

(define-map equity-reviews
  { review-id: uint }
  {
    employee-id: uint,
    current-salary: uint,
    market-rate: uint,
    adjustment-recommended: int,
    review-date: uint,
    status: (string-ascii 15)
  }
)

(define-data-var total-employees uint u0)
(define-data-var total-surveys uint u0)
(define-data-var total-reviews uint u0)

(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_EMPLOYEE_NOT_FOUND (err u101))
(define-constant ERR_INVALID_SALARY (err u102))
(define-constant ERR_SURVEY_NOT_FOUND (err u103))
(define-constant ERR_GRADE_NOT_FOUND (err u104))

(define-public (register-employee
  (employee-id uint)
  (name (string-ascii 50))
  (position (string-ascii 40))
  (salary uint)
  (classification (string-ascii 30))
  (department (string-ascii 30))
)
  (if (> salary u0)
    (begin
      (map-set employees
        { employee-id: employee-id }
        {
          name: name,
          position: position,
          salary: salary,
          classification: classification,
          hire-date: u0,
          department: department
        }
      )
      (var-set total-employees (+ (var-get total-employees) u1))
      (ok employee-id)
    )
    ERR_INVALID_SALARY
  )
)

(define-public (record-salary-survey
  (survey-id uint)
  (market-position (string-ascii 40))
  (median-salary uint)
  (percentile-25 uint)
  (percentile-75 uint)
)
  (if (> median-salary u0)
    (begin
      (map-set salary-surveys
        { survey-id: survey-id }
        {
          market-position: market-position,
          median-salary: median-salary,
          percentile-25: percentile-25,
          percentile-75: percentile-75,
          survey-date: u0,
          active: true
        }
      )
      (var-set total-surveys (+ (var-get total-surveys) u1))
      (ok survey-id)
    )
    ERR_INVALID_SALARY
  )
)

(define-public (establish-pay-band
  (grade-level uint)
  (minimum-salary uint)
  (midpoint-salary uint)
  (maximum-salary uint)
)
  (if (and (> minimum-salary u0) (>= midpoint-salary minimum-salary) (>= maximum-salary midpoint-salary))
    (begin
      (map-set pay-bands
        { grade-level: grade-level }
        {
          minimum-salary: minimum-salary,
          midpoint-salary: midpoint-salary,
          maximum-salary: maximum-salary,
          adjustments-available: u0,
          updated-date: u0
        }
      )
      (ok grade-level)
    )
    ERR_INVALID_SALARY
  )
)

(define-public (review-employee-equity
  (review-id uint)
  (employee-id uint)
  (market-rate uint)
)
  (if (is-some (map-get? employees { employee-id: employee-id }))
    (let ((employee (unwrap-panic (map-get? employees { employee-id: employee-id }))))
      (let ((adjustment (- (to-int market-rate) (to-int (get salary employee)))))
        (map-set equity-reviews
          { review-id: review-id }
          {
            employee-id: employee-id,
            current-salary: (get salary employee),
            market-rate: market-rate,
            adjustment-recommended: adjustment,
            review-date: u0,
            status: "pending"
          }
        )
        (var-set total-reviews (+ (var-get total-reviews) u1))
        (ok review-id)
      )
    )
    ERR_EMPLOYEE_NOT_FOUND
  )
)

(define-public (apply-salary-adjustment
  (employee-id uint)
  (new-salary uint)
)
  (if (is-some (map-get? employees { employee-id: employee-id }))
    (let ((employee (unwrap-panic (map-get? employees { employee-id: employee-id }))))
      (if (> new-salary u0)
        (begin
          (map-set employees
            { employee-id: employee-id }
            (merge employee {
              salary: new-salary
            })
          )
          (ok new-salary)
        )
        ERR_INVALID_SALARY
      )
    )
    ERR_EMPLOYEE_NOT_FOUND
  )
)

(define-read-only (get-employee (employee-id uint))
  (map-get? employees { employee-id: employee-id })
)

(define-read-only (get-salary-survey (survey-id uint))
  (map-get? salary-surveys { survey-id: survey-id })
)

(define-read-only (get-pay-band (grade-level uint))
  (map-get? pay-bands { grade-level: grade-level })
)

(define-read-only (get-equity-review (review-id uint))
  (map-get? equity-reviews { review-id: review-id })
)

(define-read-only (get-total-employees)
  (var-get total-employees)
)

(define-read-only (get-total-surveys)
  (var-get total-surveys)
)

(define-read-only (get-total-reviews)
  (var-get total-reviews)
)

