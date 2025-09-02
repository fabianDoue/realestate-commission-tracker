
;; title: commission-tracker
;; version: 1.0.0
;; summary: Real Estate Agent Commission Tracking System
;; description: Smart contract for managing real estate transactions with commission splits, referral tracking, and automated payment processing

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-TRANSACTION-NOT-FOUND (err u101))
(define-constant ERR-INVALID-AMOUNT (err u102))
(define-constant ERR-AGENT-NOT-FOUND (err u103))
(define-constant ERR-ALREADY-PAID (err u104))
(define-constant ERR-INSUFFICIENT-BALANCE (err u105))
(define-constant MAX-COMMISSION-RATE u10000) ;; 100% in basis points

;; data vars
(define-data-var transaction-counter uint u0)
(define-data-var agent-counter uint u0)
(define-data-var contract-balance uint u0)

;; data maps
(define-map agents 
  { agent-id: uint } 
  { 
    address: principal,
    name: (string-ascii 50),
    commission-rate: uint, ;; basis points (e.g., 500 = 5%)
    total-earned: uint,
    active: bool
  })

(define-map transactions 
  { transaction-id: uint } 
  { 
    property-address: (string-ascii 100),
    sale-price: uint,
    listing-agent: uint,
    selling-agent: uint,
    referral-agent: (optional uint),
    commission-amount: uint,
    listing-commission: uint,
    selling-commission: uint,
    referral-commission: uint,
    paid: bool,
    created-at: uint
  })

(define-map commission-splits
  { transaction-id: uint }
  {
    listing-rate: uint, ;; basis points
    selling-rate: uint, ;; basis points
    referral-rate: uint ;; basis points
  })

(define-map agent-referrals
  { referring-agent: uint, referred-agent: uint }
  { referral-count: uint, total-referral-commission: uint })

;; public functions

;; Register a new real estate agent
(define-public (register-agent (address principal) (name (string-ascii 50)) (commission-rate uint))
  (let ((agent-id (+ (var-get agent-counter) u1)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= commission-rate MAX-COMMISSION-RATE) ERR-INVALID-AMOUNT)
    (map-set agents 
      { agent-id: agent-id }
      { 
        address: address,
        name: name,
        commission-rate: commission-rate,
        total-earned: u0,
        active: true
      })
    (var-set agent-counter agent-id)
    (ok agent-id)))

;; Create a new transaction with commission splits
(define-public (create-transaction 
  (property-address (string-ascii 100))
  (sale-price uint)
  (listing-agent uint)
  (selling-agent uint)
  (referral-agent (optional uint))
  (listing-rate uint)
  (selling-rate uint)
  (referral-rate uint))
  (let 
    ((transaction-id (+ (var-get transaction-counter) u1))
     (total-commission-rate (+ listing-rate selling-rate))
     (final-commission-rate (if (is-some referral-agent) (+ total-commission-rate referral-rate) total-commission-rate))
     (commission-amount (/ (* sale-price final-commission-rate) u10000))
     (listing-commission (/ (* sale-price listing-rate) u10000))
     (selling-commission (/ (* sale-price selling-rate) u10000))
     (referral-commission (if (is-some referral-agent) (/ (* sale-price referral-rate) u10000) u0)))
    
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> sale-price u0) ERR-INVALID-AMOUNT)
    (asserts! (is-some (map-get? agents { agent-id: listing-agent })) ERR-AGENT-NOT-FOUND)
    (asserts! (is-some (map-get? agents { agent-id: selling-agent })) ERR-AGENT-NOT-FOUND)
    (asserts! (<= final-commission-rate MAX-COMMISSION-RATE) ERR-INVALID-AMOUNT)
    
    ;; Verify referral agent exists if provided
    (if (is-some referral-agent)
      (asserts! (is-some (map-get? agents { agent-id: (unwrap-panic referral-agent) })) ERR-AGENT-NOT-FOUND)
      true)
    
    ;; Create transaction record
    (map-set transactions
      { transaction-id: transaction-id }
      {
        property-address: property-address,
        sale-price: sale-price,
        listing-agent: listing-agent,
        selling-agent: selling-agent,
        referral-agent: referral-agent,
        commission-amount: commission-amount,
        listing-commission: listing-commission,
        selling-commission: selling-commission,
        referral-commission: referral-commission,
        paid: false,
        created-at: stacks-block-height
      })
    
    ;; Store commission split details
    (map-set commission-splits
      { transaction-id: transaction-id }
      {
        listing-rate: listing-rate,
        selling-rate: selling-rate,
        referral-rate: referral-rate
      })
    
    (var-set transaction-counter transaction-id)
    (ok transaction-id)))

;; Process commission payment for a transaction
(define-public (process-commission-payment (transaction-id uint))
  (let 
    ((transaction-data (unwrap! (map-get? transactions { transaction-id: transaction-id }) ERR-TRANSACTION-NOT-FOUND))
     (listing-agent-id (get listing-agent transaction-data))
     (selling-agent-id (get selling-agent transaction-data))
     (referral-agent-id (get referral-agent transaction-data))
     (listing-commission (get listing-commission transaction-data))
     (selling-commission (get selling-commission transaction-data))
     (referral-commission (get referral-commission transaction-data))
     (total-commission (get commission-amount transaction-data)))
    
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (not (get paid transaction-data)) ERR-ALREADY-PAID)
    (asserts! (>= (var-get contract-balance) total-commission) ERR-INSUFFICIENT-BALANCE)
    
    ;; Update agent earnings
    (unwrap! (update-agent-earnings listing-agent-id listing-commission) ERR-AGENT-NOT-FOUND)
    (unwrap! (update-agent-earnings selling-agent-id selling-commission) ERR-AGENT-NOT-FOUND)
    
    ;; Handle referral commission if applicable
    (if (is-some referral-agent-id)
      (let ((ref-agent (unwrap-panic referral-agent-id)))
        (unwrap! (update-agent-earnings ref-agent referral-commission) ERR-AGENT-NOT-FOUND)
        ;; Update referral tracking
        (unwrap! (update-referral-stats ref-agent listing-agent-id referral-commission) ERR-AGENT-NOT-FOUND)
        true)
      true)
    
    ;; Mark transaction as paid
    (map-set transactions
      { transaction-id: transaction-id }
      (merge transaction-data { paid: true }))
    
    ;; Deduct from contract balance
    (var-set contract-balance (- (var-get contract-balance) total-commission))
    
    (ok total-commission)))

;; Deposit funds to contract for commission payments
(define-public (deposit-funds (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    ;; In a real implementation, this would involve STX transfers
    (var-set contract-balance (+ (var-get contract-balance) amount))
    (ok (var-get contract-balance))))

;; Update agent status (activate/deactivate)
(define-public (update-agent-status (agent-id uint) (active bool))
  (let ((agent-data (unwrap! (map-get? agents { agent-id: agent-id }) ERR-AGENT-NOT-FOUND)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (map-set agents
      { agent-id: agent-id }
      (merge agent-data { active: active }))
    (ok true)))

;; read only functions

;; Get agent details
(define-read-only (get-agent (agent-id uint))
  (map-get? agents { agent-id: agent-id }))

;; Get transaction details
(define-read-only (get-transaction (transaction-id uint))
  (map-get? transactions { transaction-id: transaction-id }))

;; Get commission split details
(define-read-only (get-commission-splits (transaction-id uint))
  (map-get? commission-splits { transaction-id: transaction-id }))

;; Get referral statistics
(define-read-only (get-referral-stats (referring-agent uint) (referred-agent uint))
  (map-get? agent-referrals { referring-agent: referring-agent, referred-agent: referred-agent }))

;; Get contract balance
(define-read-only (get-contract-balance)
  (var-get contract-balance))

;; Get total transactions count
(define-read-only (get-transaction-count)
  (var-get transaction-counter))

;; Get total agents count
(define-read-only (get-agent-count)
  (var-get agent-counter))

;; Calculate commission for a given sale price and rates
(define-read-only (calculate-commission (sale-price uint) (listing-rate uint) (selling-rate uint) (referral-rate uint))
  (let 
    ((total-rate (+ listing-rate selling-rate referral-rate))
     (total-commission (/ (* sale-price total-rate) u10000))
     (listing-commission (/ (* sale-price listing-rate) u10000))
     (selling-commission (/ (* sale-price selling-rate) u10000))
     (referral-commission (/ (* sale-price referral-rate) u10000)))
    {
      total-commission: total-commission,
      listing-commission: listing-commission,
      selling-commission: selling-commission,
      referral-commission: referral-commission
    }))

;; private functions

;; Update agent earnings
(define-private (update-agent-earnings (agent-id uint) (amount uint))
  (let ((agent-data (unwrap! (map-get? agents { agent-id: agent-id }) ERR-AGENT-NOT-FOUND)))
    (map-set agents
      { agent-id: agent-id }
      (merge agent-data { total-earned: (+ (get total-earned agent-data) amount) }))
    (ok true)))

;; Update referral statistics
(define-private (update-referral-stats (referring-agent uint) (referred-agent uint) (commission uint))
  (let 
    ((current-stats (default-to 
      { referral-count: u0, total-referral-commission: u0 }
      (map-get? agent-referrals { referring-agent: referring-agent, referred-agent: referred-agent }))))
    (map-set agent-referrals
      { referring-agent: referring-agent, referred-agent: referred-agent }
      { 
        referral-count: (+ (get referral-count current-stats) u1),
        total-referral-commission: (+ (get total-referral-commission current-stats) commission)
      })
    (ok true)))

