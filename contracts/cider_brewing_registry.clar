;; title: cider_brewing_registry
;; version: 1.0.0
;; summary: Smart contract for Cider Brewing Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-breweries uint u0)

(define-map breweries
  { id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 100),
    established-block: uint,
    active: bool,
    batch-count: uint
  }
)

(define-map brewery-batches
  { brewery-id: uint, batch-id: uint }
  {
    apple-variety: (string-ascii 50),
    batch-size: uint,
    fermentation-days: uint,
    created-block: uint,
    bottled: bool
  }
)

(define-map brewery-names
  { name: (string-ascii 100) }
  { id: uint }
)

(define-read-only (get-brewery (brewery-id uint))
  (map-get? breweries { id: brewery-id })
)

(define-read-only (get-batch (brewery-id uint) (batch-id uint))
  (map-get? brewery-batches { brewery-id: brewery-id, batch-id: batch-id })
)

(define-read-only (get-total-breweries)
  (ok (var-get total-breweries))
)

(define-public (register-brewery (name (string-ascii 100)) (location (string-ascii 100)))
  (let ((brewery-id (+ (var-get total-breweries) u1)))
    (if (is-some (map-get? brewery-names { name: name }))
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set breweries
          { id: brewery-id }
          {
            owner: tx-sender,
            name: name,
            location: location,
            established-block: burn-block-height,
            active: true,
            batch-count: u0
          }
        )
        (map-set brewery-names
          { name: name }
          { id: brewery-id }
        )
        (var-set total-breweries brewery-id)
        (ok brewery-id)
      )
    )
  )
)

(define-public (start-batch (brewery-id uint) (apple-variety (string-ascii 50)) (batch-size uint) (fermentation-days uint))
  (let ((brewery (map-get? breweries { id: brewery-id })))
    (match brewery
      brewery-data
      (if (is-eq (get owner brewery-data) tx-sender)
        (let ((new-batch-id (+ (get batch-count brewery-data) u1)))
          (map-set brewery-batches
            { brewery-id: brewery-id, batch-id: new-batch-id }
            {
              apple-variety: apple-variety,
              batch-size: batch-size,
              fermentation-days: fermentation-days,
              created-block: burn-block-height,
              bottled: false
            }
          )
          (map-set breweries
            { id: brewery-id }
            (merge brewery-data { batch-count: new-batch-id })
          )
          (ok new-batch-id)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (bottle-batch (brewery-id uint) (batch-id uint))
  (let ((batch (map-get? brewery-batches { brewery-id: brewery-id, batch-id: batch-id })))
    (match batch
      batch-data
      (begin
        (map-set brewery-batches
          { brewery-id: brewery-id, batch-id: batch-id }
          (merge batch-data { bottled: true })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-brewery (brewery-id uint))
  (let ((brewery (map-get? breweries { id: brewery-id })))
    (match brewery
      brewery-data
      (if (is-eq (get owner brewery-data) tx-sender)
        (begin
          (map-set breweries
            { id: brewery-id }
            (merge brewery-data { active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
