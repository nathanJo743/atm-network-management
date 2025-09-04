
;; title: ATM Network Management
;; version: 1.0.0
;; summary: Shared ATM system with fee transparency, cash level monitoring, and maintenance coordination
;; description: Manages a network of ATMs operated by multiple financial institutions with transparent fee structures and maintenance tracking

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ATM-NOT-FOUND (err u101))
(define-constant ERR-INVALID-AMOUNT (err u102))
(define-constant ERR-INSUFFICIENT-CASH (err u103))
(define-constant ERR-MAINTENANCE-MODE (err u104))
(define-constant ERR-INVALID-FEE (err u105))
(define-constant MIN-CASH-LEVEL u10000)
(define-constant MAX-FEE u500)

;; Data Variables
(define-data-var atm-counter uint u0)
(define-data-var network-operator principal CONTRACT-OWNER)

;; Data Maps
(define-map atms
  { atm-id: uint }
  {
    operator: principal,
    location: (string-ascii 100),
    cash-level: uint,
    withdrawal-fee: uint,
    balance-inquiry-fee: uint,
    is-active: bool,
    is-maintenance: bool,
    last-refill: uint,
    total-transactions: uint
  }
)

(define-map atm-operators
  { operator: principal }
  {
    name: (string-ascii 50),
    total-atms: uint,
    is-authorized: bool
  }
)

(define-map transactions
  { tx-id: uint }
  {
    atm-id: uint,
    user: principal,
    transaction-type: (string-ascii 20),
    amount: uint,
    fee: uint,
    timestamp: uint
  }
)

(define-map maintenance-records
  { record-id: uint }
  {
    atm-id: uint,
    operator: principal,
    maintenance-type: (string-ascii 30),
    cost: uint,
    timestamp: uint,
    description: (string-ascii 200)
  }
)

(define-data-var transaction-counter uint u0)
(define-data-var maintenance-counter uint u0)

;; Public Functions

;; Register a new ATM operator
(define-public (register-operator (name (string-ascii 50)))
  (let ((caller tx-sender))
    (if (is-eq caller (var-get network-operator))
      (ok (map-set atm-operators
        { operator: caller }
        {
          name: name,
          total-atms: u0,
          is-authorized: true
        }))
      ERR-NOT-AUTHORIZED)))

;; Add a new ATM to the network
(define-public (add-atm 
    (location (string-ascii 100))
    (initial-cash uint)
    (withdrawal-fee uint)
    (balance-fee uint))
  (let 
    (
      (atm-id (+ (var-get atm-counter) u1))
      (caller tx-sender)
    )
    (asserts! (<= withdrawal-fee MAX-FEE) ERR-INVALID-FEE)
    (asserts! (<= balance-fee MAX-FEE) ERR-INVALID-FEE)
    (asserts! (>= initial-cash MIN-CASH-LEVEL) ERR-INVALID-AMOUNT)
    (asserts! (is-authorized-operator caller) ERR-NOT-AUTHORIZED)
    
    (map-set atms
      { atm-id: atm-id }
      {
        operator: caller,
        location: location,
        cash-level: initial-cash,
        withdrawal-fee: withdrawal-fee,
        balance-inquiry-fee: balance-fee,
        is-active: true,
        is-maintenance: false,
        last-refill: stacks-block-height,
        total-transactions: u0
      })
    
    (var-set atm-counter atm-id)
    (update-operator-atm-count caller u1)
    (ok atm-id)))

;; Process a withdrawal transaction
(define-public (process-withdrawal (atm-id uint) (amount uint))
  (let 
    (
      (atm-data (unwrap! (map-get? atms { atm-id: atm-id }) ERR-ATM-NOT-FOUND))
      (tx-id (+ (var-get transaction-counter) u1))
    )
    (asserts! (get is-active atm-data) ERR-ATM-NOT-FOUND)
    (asserts! (not (get is-maintenance atm-data)) ERR-MAINTENANCE-MODE)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (>= (get cash-level atm-data) amount) ERR-INSUFFICIENT-CASH)
    
    ;; Update ATM cash level and transaction count
    (map-set atms
      { atm-id: atm-id }
      (merge atm-data {
        cash-level: (- (get cash-level atm-data) amount),
        total-transactions: (+ (get total-transactions atm-data) u1)
      }))
    
    ;; Record transaction
    (map-set transactions
      { tx-id: tx-id }
      {
        atm-id: atm-id,
        user: tx-sender,
        transaction-type: "withdrawal",
        amount: amount,
        fee: (get withdrawal-fee atm-data),
        timestamp: stacks-block-height
      })
    
    (var-set transaction-counter tx-id)
    (ok { amount: amount, fee: (get withdrawal-fee atm-data) })))

;; Process balance inquiry
(define-public (balance-inquiry (atm-id uint))
  (let 
    (
      (atm-data (unwrap! (map-get? atms { atm-id: atm-id }) ERR-ATM-NOT-FOUND))
      (tx-id (+ (var-get transaction-counter) u1))
    )
    (asserts! (get is-active atm-data) ERR-ATM-NOT-FOUND)
    (asserts! (not (get is-maintenance atm-data)) ERR-MAINTENANCE-MODE)
    
    ;; Update transaction count
    (map-set atms
      { atm-id: atm-id }
      (merge atm-data {
        total-transactions: (+ (get total-transactions atm-data) u1)
      }))
    
    ;; Record transaction
    (map-set transactions
      { tx-id: tx-id }
      {
        atm-id: atm-id,
        user: tx-sender,
        transaction-type: "balance-inquiry",
        amount: u0,
        fee: (get balance-inquiry-fee atm-data),
        timestamp: stacks-block-height
      })
    
    (var-set transaction-counter tx-id)
    (ok (get balance-inquiry-fee atm-data))))

;; Refill ATM cash (operator only)
(define-public (refill-atm (atm-id uint) (amount uint))
  (let 
    (
      (atm-data (unwrap! (map-get? atms { atm-id: atm-id }) ERR-ATM-NOT-FOUND))
      (caller tx-sender)
    )
    (asserts! (is-eq caller (get operator atm-data)) ERR-NOT-AUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    
    (map-set atms
      { atm-id: atm-id }
      (merge atm-data {
        cash-level: (+ (get cash-level atm-data) amount),
        last-refill: stacks-block-height
      }))
    
    (ok true)))

;; Toggle maintenance mode (operator only)
(define-public (toggle-maintenance (atm-id uint))
  (let 
    (
      (atm-data (unwrap! (map-get? atms { atm-id: atm-id }) ERR-ATM-NOT-FOUND))
      (caller tx-sender)
    )
    (asserts! (is-eq caller (get operator atm-data)) ERR-NOT-AUTHORIZED)
    
    (map-set atms
      { atm-id: atm-id }
      (merge atm-data {
        is-maintenance: (not (get is-maintenance atm-data))
      }))
    
    (ok (not (get is-maintenance atm-data)))))

;; Update ATM fees (operator only)
(define-public (update-fees (atm-id uint) (withdrawal-fee uint) (balance-fee uint))
  (let 
    (
      (atm-data (unwrap! (map-get? atms { atm-id: atm-id }) ERR-ATM-NOT-FOUND))
      (caller tx-sender)
    )
    (asserts! (is-eq caller (get operator atm-data)) ERR-NOT-AUTHORIZED)
    (asserts! (<= withdrawal-fee MAX-FEE) ERR-INVALID-FEE)
    (asserts! (<= balance-fee MAX-FEE) ERR-INVALID-FEE)
    
    (map-set atms
      { atm-id: atm-id }
      (merge atm-data {
        withdrawal-fee: withdrawal-fee,
        balance-inquiry-fee: balance-fee
      }))
    
    (ok true)))

;; Record maintenance activity
(define-public (record-maintenance 
    (atm-id uint) 
    (maintenance-type (string-ascii 30)) 
    (cost uint) 
    (description (string-ascii 200)))
  (let 
    (
      (atm-data (unwrap! (map-get? atms { atm-id: atm-id }) ERR-ATM-NOT-FOUND))
      (record-id (+ (var-get maintenance-counter) u1))
      (caller tx-sender)
    )
    (asserts! (is-eq caller (get operator atm-data)) ERR-NOT-AUTHORIZED)
    
    (map-set maintenance-records
      { record-id: record-id }
      {
        atm-id: atm-id,
        operator: caller,
        maintenance-type: maintenance-type,
        cost: cost,
        timestamp: stacks-block-height,
        description: description
      })
    
    (var-set maintenance-counter record-id)
    (ok record-id)))

;; Read-only Functions

;; Get ATM details
(define-read-only (get-atm-info (atm-id uint))
  (map-get? atms { atm-id: atm-id }))

;; Get operator details
(define-read-only (get-operator-info (operator principal))
  (map-get? atm-operators { operator: operator }))

;; Get transaction details
(define-read-only (get-transaction (tx-id uint))
  (map-get? transactions { tx-id: tx-id }))

;; Get maintenance record
(define-read-only (get-maintenance-record (record-id uint))
  (map-get? maintenance-records { record-id: record-id }))

;; Check if operator is authorized
(define-read-only (is-authorized-operator (operator principal))
  (match (map-get? atm-operators { operator: operator })
    operator-data (get is-authorized operator-data)
    false))

;; Get network statistics
(define-read-only (get-network-stats)
  {
    total-atms: (var-get atm-counter),
    total-transactions: (var-get transaction-counter),
    total-maintenance-records: (var-get maintenance-counter)
  })

;; Check if ATM needs refill
(define-read-only (needs-refill (atm-id uint))
  (match (map-get? atms { atm-id: atm-id })
    atm-data (< (get cash-level atm-data) MIN-CASH-LEVEL)
    false))

;; Private Functions

;; Update operator ATM count
(define-private (update-operator-atm-count (operator principal) (increment uint))
  (match (map-get? atm-operators { operator: operator })
    operator-data 
    (map-set atm-operators
      { operator: operator }
      (merge operator-data {
        total-atms: (+ (get total-atms operator-data) increment)
      }))
    false))
