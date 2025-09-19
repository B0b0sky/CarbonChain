;; CarbonChain - A decentralized carbon credit trading platform
;; Enables transparent carbon offset trading with verification

;; Data storage
(define-map validator-profiles principal {
  active: bool,
  certifications: (list 10 uint),
  trust-rating: uint,
  last-validation: uint,
  validation-count: uint
})

(define-map carbon-credits uint {
  issuer: principal,
  tonnes: uint,
  impact-score: uint,
  active: bool,
  project-type: uint,
  total-trades: uint,
  issued-at: uint
})

(define-map validation-records {validator: principal, credit-id: uint} {
  timestamp: uint,
  verified: bool
})

(define-map project-types uint (string-ascii 64))

;; Constants
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INVALID_PARAMS (err u101))
(define-constant ERR_VALIDATOR_NOT_FOUND (err u102))
(define-constant ERR_CREDIT_NOT_FOUND (err u103))
(define-constant ERR_INSUFFICIENT_TONNES (err u104))
(define-constant ERR_ALREADY_REGISTERED (err u105))
(define-constant ERR_ALREADY_VALIDATED (err u106))
(define-constant ERR_INVALID_PRINCIPAL (err u107))
(define-constant ERR_INVALID_VALUE (err u108))
(define-constant ERR_PROJECT_TYPE_NOT_FOUND (err u109))

(define-constant ZERO_ADDRESS 'SP000000000000000000002Q6VF78)
(define-constant MIN_IMPACT_SCORE u1)
(define-constant MAX_IMPACT_SCORE u1000)
(define-constant MIN_CREDIT_TONNES u1000)
(define-constant MAX_PROJECT_TYPE_ID u1000)

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var next-credit-id uint u1)
(define-data-var trading-fee-percent uint u5)
(define-data-var trading-balance uint u0)

;; Admin functions
(define-public (set-contract-owner (new-owner principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq new-owner ZERO_ADDRESS)) ERR_INVALID_PRINCIPAL)
    (ok (var-set contract-owner new-owner))))

(define-public (set-trading-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_NOT_AUTHORIZED)
    (asserts! (<= new-fee u20) ERR_INVALID_PARAMS)
    (ok (var-set trading-fee-percent new-fee))))

(define-public (add-project-type (type-id uint) (type-name (string-ascii 64)))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_NOT_AUTHORIZED)
    (asserts! (> (len type-name) u0) ERR_INVALID_PARAMS)
    (asserts! (< type-id MAX_PROJECT_TYPE_ID) ERR_INVALID_PARAMS)
    (asserts! (is-none (map-get? project-types type-id)) ERR_ALREADY_REGISTERED)
    (ok (map-set project-types type-id type-name))))

;; Validator functions
(define-public (register-validator (certifications (list 10 uint)))
  (begin
    (asserts! (is-none (map-get? validator-profiles tx-sender)) ERR_ALREADY_REGISTERED)
    (asserts! (validate-certifications certifications) ERR_INVALID_PARAMS)
    (ok (map-set validator-profiles tx-sender {
      active: true,
      certifications: certifications,
      trust-rating: u0,
      last-validation: u0,
      validation-count: u0
    }))))

(define-public (update-certifications (certifications (list 10 uint)))
  (let ((validator-profile (unwrap! (map-get? validator-profiles tx-sender) ERR_VALIDATOR_NOT_FOUND)))
    (asserts! (validate-certifications certifications) ERR_INVALID_PARAMS)
    (ok (map-set validator-profiles tx-sender (merge validator-profile {certifications: certifications})))))

(define-public (deactivate-validator)
  (let ((validator-profile (unwrap! (map-get? validator-profiles tx-sender) ERR_VALIDATOR_NOT_FOUND)))
    (ok (map-set validator-profiles tx-sender (merge validator-profile {active: false})))))

(define-public (reactivate-validator)
  (let ((validator-profile (unwrap! (map-get? validator-profiles tx-sender) ERR_VALIDATOR_NOT_FOUND)))
    (ok (map-set validator-profiles tx-sender (merge validator-profile {active: true})))))

;; Carbon credit issuance functions
(define-public (issue-credits (tonnes uint) (impact-score uint) (project-type uint) (stx-amount uint))
  (begin
    (asserts! (>= tonnes MIN_CREDIT_TONNES) ERR_INVALID_PARAMS)
    (asserts! (and (>= impact-score MIN_IMPACT_SCORE) (<= impact-score MAX_IMPACT_SCORE)) ERR_INVALID_PARAMS)
    (asserts! (is-some (map-get? project-types project-type)) ERR_PROJECT_TYPE_NOT_FOUND)
    (asserts! (>= stx-amount tonnes) ERR_INSUFFICIENT_TONNES)

    (try! (stx-transfer? stx-amount tx-sender (as-contract tx-sender)))

    (let ((credit-id (var-get next-credit-id)))
      (map-set carbon-credits credit-id {
        issuer: tx-sender,
        tonnes: tonnes,
        impact-score: impact-score,
        active: true,
        project-type: project-type,
        total-trades: u0,
        issued-at: u0
      })

      (var-set next-credit-id (+ credit-id u1))
      (ok credit-id))))

(define-public (retire-credits (credit-id uint))
  (let ((credit (unwrap! (map-get? carbon-credits credit-id) ERR_CREDIT_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get issuer credit)) ERR_NOT_AUTHORIZED)
    (ok (map-set carbon-credits credit-id (merge credit {active: false})))))

(define-public (reactivate-credits (credit-id uint))
  (let ((credit (unwrap! (map-get? carbon-credits credit-id) ERR_CREDIT_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get issuer credit)) ERR_NOT_AUTHORIZED)
    (ok (map-set carbon-credits credit-id (merge credit {active: true})))))

(define-public (add-credit-tonnes (credit-id uint) (additional-tonnes uint))
  (let ((credit (unwrap! (map-get? carbon-credits credit-id) ERR_CREDIT_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get issuer credit)) ERR_NOT_AUTHORIZED)
    (asserts! (> additional-tonnes u0) ERR_INVALID_PARAMS)

    (try! (stx-transfer? additional-tonnes tx-sender (as-contract tx-sender)))

    (ok (map-set carbon-credits credit-id
      (merge credit {tonnes: (+ (get tonnes credit) additional-tonnes)})))))

;; Helper function to check certification match
(define-private (check-certification-match (project-type uint) (certifications (list 10 uint)))
  (or
    (and (> (len certifications) u0) (is-eq project-type (unwrap-panic (element-at certifications u0))))
    (and (> (len certifications) u1) (is-eq project-type (unwrap-panic (element-at certifications u1))))
    (and (> (len certifications) u2) (is-eq project-type (unwrap-panic (element-at certifications u2))))
    (and (> (len certifications) u3) (is-eq project-type (unwrap-panic (element-at certifications u3))))
    (and (> (len certifications) u4) (is-eq project-type (unwrap-panic (element-at certifications u4))))
    (and (> (len certifications) u5) (is-eq project-type (unwrap-panic (element-at certifications u5))))
    (and (> (len certifications) u6) (is-eq project-type (unwrap-panic (element-at certifications u6))))
    (and (> (len certifications) u7) (is-eq project-type (unwrap-panic (element-at certifications u7))))
    (and (> (len certifications) u8) (is-eq project-type (unwrap-panic (element-at certifications u8))))
    (and (> (len certifications) u9) (is-eq project-type (unwrap-panic (element-at certifications u9))))
  ))

;; Validation functions
(define-public (validate-credits (credit-id uint))
  (let (
    (validator-profile (unwrap! (map-get? validator-profiles tx-sender) ERR_VALIDATOR_NOT_FOUND))
    (credit (unwrap! (map-get? carbon-credits credit-id) ERR_CREDIT_NOT_FOUND))
    (validation-key {validator: tx-sender, credit-id: credit-id})
  )
    (asserts! (get active validator-profile) ERR_VALIDATOR_NOT_FOUND)
    (asserts! (get active credit) ERR_CREDIT_NOT_FOUND)
    (asserts! (is-none (map-get? validation-records validation-key)) ERR_ALREADY_VALIDATED)
    (asserts! (>= (get tonnes credit) (get impact-score credit)) ERR_INSUFFICIENT_TONNES)
    (asserts! (check-certification-match (get project-type credit) (get certifications validator-profile)) ERR_INVALID_PARAMS)

    (let (
      (impact-score (get impact-score credit))
      (trading-fee (/ (* impact-score (var-get trading-fee-percent)) u100))
      (validator-reward (- impact-score trading-fee))
    )
      (map-set validation-records validation-key {timestamp: u0, verified: true})

      (map-set carbon-credits credit-id (merge credit {
        tonnes: (- (get tonnes credit) impact-score),
        total-trades: (+ (get total-trades credit) u1)
      }))

      (map-set validator-profiles tx-sender (merge validator-profile {
        trust-rating: (+ (get trust-rating validator-profile) validator-reward),
        validation-count: (+ (get validation-count validator-profile) u1)
      }))

      (var-set trading-balance (+ (var-get trading-balance) trading-fee))

      (ok validator-reward))))

(define-public (claim-trust-rewards)
  (let ((validator-profile (unwrap! (map-get? validator-profiles tx-sender) ERR_VALIDATOR_NOT_FOUND)))
    (let ((trust-rating (get trust-rating validator-profile)))
      (asserts! (> trust-rating u0) ERR_INSUFFICIENT_TONNES)

      (try! (as-contract (stx-transfer? trust-rating tx-sender tx-sender)))

      (map-set validator-profiles tx-sender (merge validator-profile {
        trust-rating: u0,
        last-validation: u0
      }))

      (ok trust-rating))))

(define-public (withdraw-trading-fees)
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_NOT_AUTHORIZED)
    (let ((amount (var-get trading-balance)))
      (asserts! (> amount u0) ERR_INSUFFICIENT_TONNES)

      (try! (as-contract (stx-transfer? amount tx-sender (var-get contract-owner))))

      (var-set trading-balance u0)

      (ok amount))))

;; Helper functions
(define-private (is-valid-project-type (project-type uint))
  (is-some (map-get? project-types project-type)))

(define-private (count-valid-project-types (certifications (list 10 uint)))
  (+
    (if (and (> (len certifications) u0) (is-valid-project-type (unwrap-panic (element-at certifications u0)))) u1 u0)
    (if (and (> (len certifications) u1) (is-valid-project-type (unwrap-panic (element-at certifications u1)))) u1 u0)
    (if (and (> (len certifications) u2) (is-valid-project-type (unwrap-panic (element-at certifications u2)))) u1 u0)
    (if (and (> (len certifications) u3) (is-valid-project-type (unwrap-panic (element-at certifications u3)))) u1 u0)
    (if (and (> (len certifications) u4) (is-valid-project-type (unwrap-panic (element-at certifications u4)))) u1 u0)
    (if (and (> (len certifications) u5) (is-valid-project-type (unwrap-panic (element-at certifications u5)))) u1 u0)
    (if (and (> (len certifications) u6) (is-valid-project-type (unwrap-panic (element-at certifications u6)))) u1 u0)
    (if (and (> (len certifications) u7) (is-valid-project-type (unwrap-panic (element-at certifications u7)))) u1 u0)
    (if (and (> (len certifications) u8) (is-valid-project-type (unwrap-panic (element-at certifications u8)))) u1 u0)
    (if (and (> (len certifications) u9) (is-valid-project-type (unwrap-panic (element-at certifications u9)))) u1 u0)
  ))

(define-private (validate-certifications (certifications (list 10 uint)))
  (let ((certs-len (len certifications)))
    (and
      (> certs-len u0)
      (<= certs-len u10)
      (is-eq certs-len (count-valid-project-types certifications)))))

;; Read-only functions
(define-read-only (get-validator-profile (validator principal))
  (map-get? validator-profiles validator))

(define-read-only (get-carbon-credit (credit-id uint))
  (map-get? carbon-credits credit-id))

(define-read-only (get-project-type (type-id uint))
  (map-get? project-types type-id))

(define-read-only (get-trading-fee)
  (var-get trading-fee-percent))

(define-read-only (get-trading-balance)
  (var-get trading-balance))

(define-read-only (get-validation-record (validator principal) (credit-id uint))
  (map-get? validation-records {validator: validator, credit-id: credit-id}))