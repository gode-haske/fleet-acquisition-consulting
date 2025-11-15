
(define-data-var platform-operator principal tx-sender)
(define-data-var platform-enabled bool true)

(define-map clients
  { client-id: uint }
  {
    principal: principal,
    company-name: (string-ascii 50),
    fleet-size-requirement: uint,
    budget-range: uint,
    analysis-completed: bool
  }
)

(define-map needs-analysis
  { analysis-id: uint }
  {
    client-id: uint,
    vehicle-types: (string-ascii 60),
    operational-requirements: (string-ascii 80),
    analysis-date: uint,
    approved: bool
  }
)

(define-map specifications
  { spec-id: uint }
  {
    client-id: uint,
    engine-type: (string-ascii 30),
    fuel-efficiency-target: uint,
    safety-rating: uint,
    feature-list: (string-ascii 80),
    finalized: bool
  }
)

(define-map vendor-bids
  { bid-id: uint }
  {
    client-id: uint,
    vendor-name: (string-ascii 40),
    bid-amount: uint,
    delivery-timeline: uint,
    warranty-months: uint,
    bid-status: (string-ascii 15)
  }
)

(define-map negotiations
  { negotiation-id: uint }
  {
    client-id: uint,
    vendor-name: (string-ascii 40),
    final-price: uint,
    terms-summary: (string-ascii 100),
    negotiation-status: (string-ascii 15),
    agreement-date: uint
  }
)

(define-data-var next-client-id uint u1)
(define-data-var next-analysis-id uint u1)
(define-data-var next-spec-id uint u1)
(define-data-var next-bid-id uint u1)
(define-data-var next-negotiation-id uint u1)

(define-constant ERR-NOT-OPERATOR (err u100))
(define-constant ERR-PLATFORM-DISABLED (err u101))
(define-constant ERR-CLIENT-NOT-FOUND (err u102))
(define-constant ERR-INVALID-BUDGET (err u103))

(define-public (register-client (company-name (string-ascii 50)) (fleet-size uint) (budget uint))
  (begin
    (asserts! (is-eq (var-get platform-enabled) true) ERR-PLATFORM-DISABLED)
    (asserts! (> budget u0) ERR-INVALID-BUDGET)
    (map-set clients
      { client-id: (var-get next-client-id) }
      {
        principal: tx-sender,
        company-name: company-name,
        fleet-size-requirement: fleet-size,
        budget-range: budget,
        analysis-completed: false
      }
    )
    (var-set next-client-id (+ (var-get next-client-id) u1))
    (ok (var-get next-client-id))
  )
)

(define-public (conduct-needs-analysis (client-id uint) (vehicle-types (string-ascii 60)) (requirements (string-ascii 80)))
  (begin
    (asserts! (is-eq (var-get platform-enabled) true) ERR-PLATFORM-DISABLED)
    (asserts! (is-some (map-get? clients { client-id: client-id })) ERR-CLIENT-NOT-FOUND)
    (map-set needs-analysis
      { analysis-id: (var-get next-analysis-id) }
      {
        client-id: client-id,
        vehicle-types: vehicle-types,
        operational-requirements: requirements,
        analysis-date: burn-block-height,
        approved: false
      }
    )
    (var-set next-analysis-id (+ (var-get next-analysis-id) u1))
    (ok (var-get next-analysis-id))
  )
)

(define-public (approve-analysis (analysis-id uint))
  (begin
    (asserts! (is-eq tx-sender (var-get platform-operator)) ERR-NOT-OPERATOR)
    (asserts! (is-eq (var-get platform-enabled) true) ERR-PLATFORM-DISABLED)
    (let ((analysis (unwrap! (map-get? needs-analysis { analysis-id: analysis-id }) (err u104))))
      (map-set needs-analysis
        { analysis-id: analysis-id }
        {
          client-id: (get client-id analysis),
          vehicle-types: (get vehicle-types analysis),
          operational-requirements: (get operational-requirements analysis),
          analysis-date: (get analysis-date analysis),
          approved: true
        }
      )
      (ok true)
    )
  )
)

(define-public (develop-specifications (client-id uint) (engine (string-ascii 30)) (efficiency uint) (safety uint) (features (string-ascii 80)))
  (begin
    (asserts! (is-eq (var-get platform-enabled) true) ERR-PLATFORM-DISABLED)
    (asserts! (is-some (map-get? clients { client-id: client-id })) ERR-CLIENT-NOT-FOUND)
    (map-set specifications
      { spec-id: (var-get next-spec-id) }
      {
        client-id: client-id,
        engine-type: engine,
        fuel-efficiency-target: efficiency,
        safety-rating: safety,
        feature-list: features,
        finalized: false
      }
    )
    (var-set next-spec-id (+ (var-get next-spec-id) u1))
    (ok (var-get next-spec-id))
  )
)

(define-public (solicit-vendor-bids (client-id uint) (vendor-name (string-ascii 40)) (bid-amount uint) (timeline uint) (warranty uint))
  (begin
    (asserts! (is-eq (var-get platform-enabled) true) ERR-PLATFORM-DISABLED)
    (asserts! (is-some (map-get? clients { client-id: client-id })) ERR-CLIENT-NOT-FOUND)
    (map-set vendor-bids
      { bid-id: (var-get next-bid-id) }
      {
        client-id: client-id,
        vendor-name: vendor-name,
        bid-amount: bid-amount,
        delivery-timeline: timeline,
        warranty-months: warranty,
        bid-status: "received"
      }
    )
    (var-set next-bid-id (+ (var-get next-bid-id) u1))
    (ok (var-get next-bid-id))
  )
)

(define-public (evaluate-vendor (bid-id uint) (status (string-ascii 15)))
  (begin
    (asserts! (is-eq (var-get platform-enabled) true) ERR-PLATFORM-DISABLED)
    (let ((bid (unwrap! (map-get? vendor-bids { bid-id: bid-id }) (err u105))))
      (map-set vendor-bids
        { bid-id: bid-id }
        {
          client-id: (get client-id bid),
          vendor-name: (get vendor-name bid),
          bid-amount: (get bid-amount bid),
          delivery-timeline: (get delivery-timeline bid),
          warranty-months: (get warranty-months bid),
          bid-status: status
        }
      )
      (ok true)
    )
  )
)

(define-public (initiate-negotiation (client-id uint) (vendor-name (string-ascii 40)) (terms (string-ascii 100)))
  (begin
    (asserts! (is-eq (var-get platform-enabled) true) ERR-PLATFORM-DISABLED)
    (asserts! (is-some (map-get? clients { client-id: client-id })) ERR-CLIENT-NOT-FOUND)
    (map-set negotiations
      { negotiation-id: (var-get next-negotiation-id) }
      {
        client-id: client-id,
        vendor-name: vendor-name,
        final-price: u0,
        terms-summary: terms,
        negotiation-status: "active",
        agreement-date: u0
      }
    )
    (var-set next-negotiation-id (+ (var-get next-negotiation-id) u1))
    (ok (var-get next-negotiation-id))
  )
)

(define-public (finalize-agreement (negotiation-id uint) (final-price uint))
  (begin
    (asserts! (is-eq (var-get platform-enabled) true) ERR-PLATFORM-DISABLED)
    (let ((neg (unwrap! (map-get? negotiations { negotiation-id: negotiation-id }) (err u106))))
      (map-set negotiations
        { negotiation-id: negotiation-id }
        {
          client-id: (get client-id neg),
          vendor-name: (get vendor-name neg),
          final-price: final-price,
          terms-summary: (get terms-summary neg),
          negotiation-status: "finalized",
          agreement-date: burn-block-height
        }
      )
      (ok true)
    )
  )
)

(define-read-only (get-client-info (client-id uint))
  (map-get? clients { client-id: client-id })
)

(define-read-only (get-needs-analysis (analysis-id uint))
  (map-get? needs-analysis { analysis-id: analysis-id })
)

(define-read-only (get-specification (spec-id uint))
  (map-get? specifications { spec-id: spec-id })
)

(define-read-only (get-vendor-bid (bid-id uint))
  (map-get? vendor-bids { bid-id: bid-id })
)

(define-read-only (get-negotiation (negotiation-id uint))
  (map-get? negotiations { negotiation-id: negotiation-id })
)

