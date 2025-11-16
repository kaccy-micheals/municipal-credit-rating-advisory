
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-OWNER (err u1001))
(define-constant ERR-INVALID-ENTITY (err u1002))
(define-constant ERR-NOT-FOUND (err u1003))
(define-constant ERR-INVALID-RATING (err u1004))

(define-map municipalities
  { municipality-id: uint }
  {
    name: (string-ascii 64),
    state: (string-ascii 32),
    current-rating: (string-ascii 8),
    rating-date: uint,
    outlook: (string-ascii 16),
    credit-score: uint,
    population: uint,
    active: bool
  }
)

(define-map rating-history
  { history-id: uint }
  {
    municipality-id: uint,
    previous-rating: (string-ascii 8),
    new-rating: (string-ascii 8),
    rating-date: uint,
    rationale: (string-ascii 256),
    rating-agency: (string-ascii 32)
  }
)

(define-map financial-metrics
  { metric-id: uint }
  {
    municipality-id: uint,
    debt-to-revenue-ratio: uint,
    reserve-ratio: uint,
    revenue-growth: uint,
    expense-growth: uint,
    measurement-date: uint
  }
)

(define-map investor-presentations
  { presentation-id: uint }
  {
    municipality-id: uint,
    presentation-date: uint,
    attendee-count: uint,
    bond-sale-amount: uint,
    presentation-topic: (string-ascii 64),
    follow-up-date: uint
  }
)

(define-data-var next-municipality-id uint u0)
(define-data-var next-history-id uint u0)
(define-data-var next-metric-id uint u0)
(define-data-var next-presentation-id uint u0)

(define-public (register-municipality (name (string-ascii 64)) (state (string-ascii 32)) (population uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    
    (let ((municipality-id (var-get next-municipality-id)))
      (map-set municipalities
        { municipality-id: municipality-id }
        {
          name: name,
          state: state,
          current-rating: "Unrated ",
          rating-date: u0,
          outlook: "stable   ",
          credit-score: u500,
          population: population,
          active: true
        }
      )
      (var-set next-municipality-id (+ municipality-id u1))
      (ok municipality-id)
    )
  )
)

(define-public (assign-credit-rating (municipality-id uint) (rating (string-ascii 8)) (outlook (string-ascii 16)) (score uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    (asserts! (is-some (map-get? municipalities { municipality-id: municipality-id })) ERR-NOT-FOUND)
    (asserts! (<= score u1000) ERR-INVALID-RATING)
    
    (let ((municipality (unwrap! (map-get? municipalities { municipality-id: municipality-id }) ERR-NOT-FOUND)))
      (map-set municipalities
        { municipality-id: municipality-id }
        (merge municipality
          {
            current-rating: rating,
            rating-date: burn-block-height,
            outlook: outlook,
            credit-score: score
          }
        )
      )
      (ok true)
    )
  )
)

(define-public (record-rating-change (municipality-id uint) (prev-rating (string-ascii 8)) (new-rating (string-ascii 8)) (rationale (string-ascii 256)) (agency (string-ascii 32)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    (asserts! (is-some (map-get? municipalities { municipality-id: municipality-id })) ERR-NOT-FOUND)
    
    (let ((history-id (var-get next-history-id)))
      (map-set rating-history
        { history-id: history-id }
        {
          municipality-id: municipality-id,
          previous-rating: prev-rating,
          new-rating: new-rating,
          rating-date: burn-block-height,
          rationale: rationale,
          rating-agency: agency
        }
      )
      (var-set next-history-id (+ history-id u1))
      (ok history-id)
    )
  )
)

(define-public (submit-financial-metrics (municipality-id uint) (debt-ratio uint) (reserve-ratio uint) (rev-growth uint) (exp-growth uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    (asserts! (is-some (map-get? municipalities { municipality-id: municipality-id })) ERR-NOT-FOUND)
    
    (let ((metric-id (var-get next-metric-id)))
      (map-set financial-metrics
        { metric-id: metric-id }
        {
          municipality-id: municipality-id,
          debt-to-revenue-ratio: debt-ratio,
          reserve-ratio: reserve-ratio,
          revenue-growth: rev-growth,
          expense-growth: exp-growth,
          measurement-date: burn-block-height
        }
      )
      (var-set next-metric-id (+ metric-id u1))
      (ok metric-id)
    )
  )
)

(define-public (schedule-investor-presentation (municipality-id uint) (presentation-date uint) (attendee-count uint) (bond-amount uint) (topic (string-ascii 64)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    (asserts! (is-some (map-get? municipalities { municipality-id: municipality-id })) ERR-NOT-FOUND)
    
    (let ((presentation-id (var-get next-presentation-id)))
      (map-set investor-presentations
        { presentation-id: presentation-id }
        {
          municipality-id: municipality-id,
          presentation-date: presentation-date,
          attendee-count: attendee-count,
          bond-sale-amount: bond-amount,
          presentation-topic: topic,
          follow-up-date: u0
        }
      )
      (var-set next-presentation-id (+ presentation-id u1))
      (ok presentation-id)
    )
  )
)

(define-read-only (get-municipality (municipality-id uint))
  (map-get? municipalities { municipality-id: municipality-id })
)

(define-read-only (get-rating-history (history-id uint))
  (map-get? rating-history { history-id: history-id })
)

(define-read-only (get-financial-metrics (metric-id uint))
  (map-get? financial-metrics { metric-id: metric-id })
)

(define-read-only (get-presentation (presentation-id uint))
  (map-get? investor-presentations { presentation-id: presentation-id })
)

(define-read-only (get-municipality-count)
  (var-get next-municipality-id)
)

