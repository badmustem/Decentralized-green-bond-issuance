;; Environmental Impact Verifier for Green Bonds
;; Issues bonds, tracks metrics, verifies impact, manages returns, provides audit trails

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-target-not-met (err u104))

;; Data Variables
(define-data-var bond-nonce uint u0)
(define-data-var metric-nonce uint u0)

;; Bond Status
(define-constant status-active u1)
(define-constant status-matured u2)
(define-constant status-defaulted u3)

;; Data Maps
(define-map green-bonds
  { bond-id: uint }
  {
    issuer: principal,
    bond-name: (string-ascii 100),
    total-amount: uint,
    interest-rate: uint,
    maturity-date: uint,
    environmental-target: (string-ascii 200),
    target-value: uint,
    current-value: uint,
    status: uint,
    issued-at: uint
  }
)

(define-map bond-investors
  { bond-id: uint, investor: principal }
  { investment: uint, returns-claimed: uint }
)

(define-map environmental-metrics
  { metric-id: uint }
  {
    bond-id: uint,
    metric-type: (string-ascii 100),
    value: uint,
    verified: bool,
    recorded-at: uint,
    verified-by: (optional principal)
  }
)

;; Read-only functions
(define-read-only (get-bond (bond-id uint))
  (map-get? green-bonds { bond-id: bond-id })
)

(define-read-only (get-metric (metric-id uint))
  (map-get? environmental-metrics { metric-id: metric-id })
)

(define-read-only (get-investor-position (bond-id uint) (investor principal))
  (map-get? bond-investors { bond-id: bond-id, investor: investor })
)

;; Public functions

;; Issue green bond
(define-public (issue-bond
    (bond-name (string-ascii 100))
    (total-amount uint)
    (interest-rate uint)
    (maturity-period uint)
    (environmental-target (string-ascii 200))
    (target-value uint)
  )
  (let
    ((new-bond-id (+ (var-get bond-nonce) u1)))
    (map-set green-bonds
      { bond-id: new-bond-id }
      {
        issuer: tx-sender,
        bond-name: bond-name,
        total-amount: total-amount,
        interest-rate: interest-rate,
        maturity-date: (+ block-height maturity-period),
        environmental-target: environmental-target,
        target-value: target-value,
        current-value: u0,
        status: status-active,
        issued-at: block-height
      }
    )
    (var-set bond-nonce new-bond-id)
    (ok new-bond-id)
  )
)

;; Invest in green bond
(define-public (invest (bond-id uint) (amount uint))
  (let
    (
      (bond (unwrap! (map-get? green-bonds { bond-id: bond-id }) err-not-found))
      (existing (default-to { investment: u0, returns-claimed: u0 }
        (map-get? bond-investors { bond-id: bond-id, investor: tx-sender })))
    )
    (asserts! (is-eq (get status bond) status-active) err-unauthorized)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set bond-investors
      { bond-id: bond-id, investor: tx-sender }
      {
        investment: (+ (get investment existing) amount),
        returns-claimed: (get returns-claimed existing)
      }
    )
    (ok true)
  )
)

;; Record environmental metric
(define-public (record-metric
    (bond-id uint)
    (metric-type (string-ascii 100))
    (value uint)
  )
  (let
    (
      (bond (unwrap! (map-get? green-bonds { bond-id: bond-id }) err-not-found))
      (new-metric-id (+ (var-get metric-nonce) u1))
    )
    (asserts! (is-eq tx-sender (get issuer bond)) err-unauthorized)
    (map-set environmental-metrics
      { metric-id: new-metric-id }
      {
        bond-id: bond-id,
        metric-type: metric-type,
        value: value,
        verified: false,
        recorded-at: block-height,
        verified-by: none
      }
    )
    (var-set metric-nonce new-metric-id)
    (ok new-metric-id)
  )
)

;; Verify impact
(define-public (verify-impact (metric-id uint))
  (let
    (
      (metric (unwrap! (map-get? environmental-metrics { metric-id: metric-id }) err-not-found))
      (bond (unwrap! (map-get? green-bonds { bond-id: (get bond-id metric) }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set environmental-metrics
      { metric-id: metric-id }
      (merge metric {
        verified: true,
        verified-by: (some tx-sender)
      })
    )
    (map-set green-bonds
      { bond-id: (get bond-id metric) }
      (merge bond {
        current-value: (+ (get current-value bond) (get value metric))
      })
    )
    (ok true)
  )
)

;; Claim returns
(define-public (claim-returns (bond-id uint))
  (let
    (
      (bond (unwrap! (map-get? green-bonds { bond-id: bond-id }) err-not-found))
      (position (unwrap! (map-get? bond-investors { bond-id: bond-id, investor: tx-sender }) err-not-found))
      (returns (/ (* (get investment position) (get interest-rate bond)) u10000))
    )
    (asserts! (>= block-height (get maturity-date bond)) err-unauthorized)
    (try! (as-contract (stx-transfer? returns tx-sender tx-sender)))
    (map-set bond-investors
      { bond-id: bond-id, investor: tx-sender }
      (merge position {
        returns-claimed: (+ (get returns-claimed position) returns)
      })
    )
    (ok returns)
  )
)
