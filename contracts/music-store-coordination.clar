;; Music Store Coordination Contract
;; Facilitates partnerships between repair services and music retailers

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u300))
(define-constant ERR-ALREADY-REGISTERED (err u301))
(define-constant ERR-NOT-FOUND (err u302))
(define-constant ERR-INVALID-INPUT (err u303))
(define-constant ERR-PARTNERSHIP-EXISTS (err u304))
(define-constant ERR-INVALID-STATUS (err u305))

;; Data Variables
(define-data-var next-store-id uint u1)
(define-data-var next-partnership-id uint u1)

;; Data Maps
(define-map music-stores
  { store-id: uint }
  {
    owner: principal,
    store-name: (string-ascii 50),
    location: (string-ascii 100),
    store-type: (string-ascii 30),
    is-active: bool,
    registration-date: uint,
    partnership-count: uint
  }
)

(define-map store-owners
  { owner: principal }
  { store-id: uint }
)

(define-map partnerships
  { partnership-id: uint }
  {
    store-id: uint,
    repair-service: principal,
    partnership-type: (string-ascii 30),
    start-date: uint,
    commission-rate: uint,
    is-active: bool,
    total-referrals: uint,
    total-revenue: uint
  }
)

(define-map store-partnerships
  { store-id: uint, repair-service: principal }
  { partnership-id: uint }
)

(define-map referral-records
  { partnership-id: uint, referral-id: uint }
  {
    customer: principal,
    referral-date: uint,
    service-type: (string-ascii 50),
    revenue-amount: uint,
    commission-paid: uint
  }
)

;; Public Functions

;; Register music store
(define-public (register-store (store-name (string-ascii 50)) (location (string-ascii 100)) (store-type (string-ascii 30)))
  (let (
    (store-id (var-get next-store-id))
    (current-block block-height)
  )
    (asserts! (is-none (map-get? store-owners { owner: tx-sender })) ERR-ALREADY-REGISTERED)
    (asserts! (> (len store-name) u0) ERR-INVALID-INPUT)
    (asserts! (> (len location) u0) ERR-INVALID-INPUT)

    (map-set music-stores
      { store-id: store-id }
      {
        owner: tx-sender,
        store-name: store-name,
        location: location,
        store-type: store-type,
        is-active: true,
        registration-date: current-block,
        partnership-count: u0
      }
    )

    (map-set store-owners
      { owner: tx-sender }
      { store-id: store-id }
    )

    (var-set next-store-id (+ store-id u1))
    (ok store-id)
  )
)

;; Create partnership between store and repair service
(define-public (create-partnership (store-id uint) (repair-service principal) (partnership-type (string-ascii 30)) (commission-rate uint))
  (let (
    (partnership-id (var-get next-partnership-id))
    (store-data (unwrap! (map-get? music-stores { store-id: store-id }) ERR-NOT-FOUND))
    (current-block block-height)
  )
    (asserts! (is-eq tx-sender (get owner store-data)) ERR-NOT-AUTHORIZED)
    (asserts! (is-none (map-get? store-partnerships { store-id: store-id, repair-service: repair-service })) ERR-PARTNERSHIP-EXISTS)
    (asserts! (<= commission-rate u50) ERR-INVALID-INPUT) ;; Max 50% commission

    (map-set partnerships
      { partnership-id: partnership-id }
      {
        store-id: store-id,
        repair-service: repair-service,
        partnership-type: partnership-type,
        start-date: current-block,
        commission-rate: commission-rate,
        is-active: true,
        total-referrals: u0,
        total-revenue: u0
      }
    )

    (map-set store-partnerships
      { store-id: store-id, repair-service: repair-service }
      { partnership-id: partnership-id }
    )

    (map-set music-stores
      { store-id: store-id }
      (merge store-data {
        partnership-count: (+ (get partnership-count store-data) u1)
      })
    )

    (var-set next-partnership-id (+ partnership-id u1))
    (ok partnership-id)
  )
)

;; Record referral and revenue
(define-public (record-referral (partnership-id uint) (referral-id uint) (customer principal) (service-type (string-ascii 50)) (revenue-amount uint))
  (let (
    (partnership-data (unwrap! (map-get? partnerships { partnership-id: partnership-id }) ERR-NOT-FOUND))
    (commission-amount (/ (* revenue-amount (get commission-rate partnership-data)) u100))
  )
    (asserts! (is-eq tx-sender (get repair-service partnership-data)) ERR-NOT-AUTHORIZED)
    (asserts! (get is-active partnership-data) ERR-INVALID-STATUS)

    (map-set referral-records
      { partnership-id: partnership-id, referral-id: referral-id }
      {
        customer: customer,
        referral-date: block-height,
        service-type: service-type,
        revenue-amount: revenue-amount,
        commission-paid: commission-amount
      }
    )

    (map-set partnerships
      { partnership-id: partnership-id }
      (merge partnership-data {
        total-referrals: (+ (get total-referrals partnership-data) u1),
        total-revenue: (+ (get total-revenue partnership-data) revenue-amount)
      })
    )

    (ok commission-amount)
  )
)

;; Update partnership status
(define-public (update-partnership-status (partnership-id uint) (is-active bool))
  (let (
    (partnership-data (unwrap! (map-get? partnerships { partnership-id: partnership-id }) ERR-NOT-FOUND))
    (store-data (unwrap! (map-get? music-stores { store-id: (get store-id partnership-data) }) ERR-NOT-FOUND))
  )
    (asserts! (or
      (is-eq tx-sender (get owner store-data))
      (is-eq tx-sender (get repair-service partnership-data))
    ) ERR-NOT-AUTHORIZED)

    (map-set partnerships
      { partnership-id: partnership-id }
      (merge partnership-data {
        is-active: is-active
      })
    )

    (ok true)
  )
)

;; Read-only Functions

;; Get store details
(define-read-only (get-store (store-id uint))
  (map-get? music-stores { store-id: store-id })
)

;; Get store owner's store ID
(define-read-only (get-owner-store-id (owner principal))
  (map-get? store-owners { owner: owner })
)

;; Get partnership details
(define-read-only (get-partnership (partnership-id uint))
  (map-get? partnerships { partnership-id: partnership-id })
)

;; Get partnership ID for store and repair service
(define-read-only (get-store-partnership-id (store-id uint) (repair-service principal))
  (map-get? store-partnerships { store-id: store-id, repair-service: repair-service })
)

;; Get referral record
(define-read-only (get-referral-record (partnership-id uint) (referral-id uint))
  (map-get? referral-records { partnership-id: partnership-id, referral-id: referral-id })
)

;; Check if partnership is active
(define-read-only (is-partnership-active (partnership-id uint))
  (match (map-get? partnerships { partnership-id: partnership-id })
    partnership-data (get is-active partnership-data)
    false
  )
)
