;; title: creative_agency_retainer_contracts
;; version: 1.0.0
;; summary: Smart contract for Creative Agency Retainer Contracts

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-AMOUNT u402)
(define-constant ERR-CONTRACT-EXPIRED u403)
(define-constant ERR-INSUFFICIENT-BALANCE u405)

(define-data-var contract-counter uint u0)
(define-data-var total-value-locked uint u0)

(define-map retainer-contracts
  { contract-id: uint }
  {
    agency: principal,
    client: principal,
    monthly-fee: uint,
    service-description: (string-ascii 256),
    start-block: uint,
    end-block: uint,
    is-active: bool,
    balance: uint
  }
)

(define-map client-retainers
  { client: principal }
  { contract-ids: (list 20 uint) }
)

(define-map agency-retainers
  { agency: principal }
  { contract-ids: (list 20 uint) }
)

(define-map deliverables-tracking
  { contract-id: uint }
  {
    completed-count: uint,
    total-required: uint,
    last-delivery-block: uint
  }
)

(define-public (create-retainer-contract
  (client principal)
  (monthly-fee uint)
  (service-desc (string-ascii 256))
  (duration-blocks uint)
)
  (let ((contract-id (var-get contract-counter)))
    (if (> monthly-fee u0)
      (begin
        (map-set retainer-contracts
          { contract-id: contract-id }
          {
            agency: tx-sender,
            client: client,
            monthly-fee: monthly-fee,
            service-description: service-desc,
            start-block: burn-block-height,
            end-block: (+ burn-block-height duration-blocks),
            is-active: true,
            balance: u0
          }
        )
        (var-set contract-counter (+ contract-id u1))
        (var-set total-value-locked (+ (var-get total-value-locked) monthly-fee))
        (ok contract-id)
      )
      (err ERR-INVALID-AMOUNT)
    )
  )
)

(define-public (deposit-retainer-funds (contract-id uint) (amount uint))
  (let ((contract (map-get? retainer-contracts { contract-id: contract-id })))
    (match contract
      contract-data
        (if (and (is-eq (get client contract-data) tx-sender) (> amount u0))
          (let ((new-balance (+ (get balance contract-data) amount)))
            (map-set retainer-contracts
              { contract-id: contract-id }
              (merge contract-data { balance: new-balance })
            )
            (ok new-balance)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (withdraw-monthly-payment (contract-id uint))
  (let ((contract (map-get? retainer-contracts { contract-id: contract-id })))
    (match contract
      contract-data
        (if (and
          (is-eq (get agency contract-data) tx-sender)
          (get is-active contract-data)
          (< burn-block-height (get end-block contract-data))
          (>= (get balance contract-data) (get monthly-fee contract-data))
        )
          (let ((new-balance (- (get balance contract-data) (get monthly-fee contract-data))))
            (map-set retainer-contracts
              { contract-id: contract-id }
              (merge contract-data { balance: new-balance })
            )
            (ok (get monthly-fee contract-data))
          )
          (err ERR-INSUFFICIENT-BALANCE)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (complete-deliverable (contract-id uint))
  (let ((deliverables (map-get? deliverables-tracking { contract-id: contract-id })))
    (match deliverables
      del-data
        (let ((new-count (+ (get completed-count del-data) u1)))
          (map-set deliverables-tracking
            { contract-id: contract-id }
            (merge del-data {
              completed-count: new-count,
              last-delivery-block: burn-block-height
            })
          )
          (ok new-count)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (terminate-contract (contract-id uint))
  (let ((contract (map-get? retainer-contracts { contract-id: contract-id })))
    (match contract
      contract-data
        (if (or (is-eq (get agency contract-data) tx-sender) (is-eq (get client contract-data) tx-sender))
          (begin
            (map-set retainer-contracts
              { contract-id: contract-id }
              (merge contract-data { is-active: false })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-retainer-contract (contract-id uint))
  (map-get? retainer-contracts { contract-id: contract-id })
)

(define-read-only (get-contract-balance (contract-id uint))
  (let ((contract (map-get? retainer-contracts { contract-id: contract-id })))
    (match contract
      contract-data (ok (get balance contract-data))
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-deliverables-status (contract-id uint))
  (map-get? deliverables-tracking { contract-id: contract-id })
)
