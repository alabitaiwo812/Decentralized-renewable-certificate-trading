;; REC Certificate Manager Smart Contract
;; Issues renewable certificates, tracks trading, prevents double-counting, manages retirement, provides compliance documentation

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u400))
(define-constant err-not-found (err u401))
(define-constant err-unauthorized (err u402))
(define-constant err-already-retired (err u403))
(define-constant err-insufficient-balance (err u404))
(define-constant err-invalid-transfer (err u405))

(define-data-var cert-nonce uint u0)
(define-data-var trade-nonce uint u0)
(define-data-var total-issued uint u0)
(define-data-var total-retired uint u0)

;; Certificate records
(define-map certificates
  { cert-id: uint }
  {
    generator: principal,
    mwh-amount: uint,
    generation-date: uint,
    energy-source: (string-ascii 50),
    location: (string-ascii 100),
    issue-date: uint,
    current-owner: principal,
    retired: bool,
    retirement-date: uint,
    retired-by: (optional principal)
  }
)

;; Owner balances
(define-map balances
  { owner: principal }
  { balance: uint }
)

;; Trading history
(define-map trades
  { trade-id: uint }
  {
    cert-id: uint,
    from: principal,
    to: principal,
    price: uint,
    timestamp: uint
  }
)

;; Generator registry
(define-map generators
  { generator: principal }
  {
    name: (string-ascii 100),
    authorized: bool,
    total-issued: uint,
    registration-date: uint
  }
)

;; Read-only functions
(define-read-only (get-certificate (cert-id uint))
  (map-get? certificates { cert-id: cert-id })
)

(define-read-only (get-balance (owner principal))
  (default-to { balance: u0 } (map-get? balances { owner: owner }))
)

(define-read-only (get-trade (trade-id uint))
  (map-get? trades { trade-id: trade-id })
)

(define-read-only (get-generator (generator principal))
  (map-get? generators { generator: generator })
)

(define-read-only (get-total-issued)
  (var-get total-issued)
)

(define-read-only (get-total-retired)
  (var-get total-retired)
)

;; Public functions

;; Register generator
(define-public (register-generator (generator principal) (name (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set generators
      { generator: generator }
      {
        name: name,
        authorized: true,
        total-issued: u0,
        registration-date: block-height
      }
    )
    (ok true)
  )
)

;; Issue certificate
(define-public (issue-certificate
  (mwh-amount uint)
  (generation-date uint)
  (energy-source (string-ascii 50))
  (location (string-ascii 100)))
  (let
    (
      (cert-id (var-get cert-nonce))
      (generator-info (unwrap! (map-get? generators { generator: tx-sender }) err-unauthorized))
    )
    (asserts! (get authorized generator-info) err-unauthorized)
    
    (map-set certificates
      { cert-id: cert-id }
      {
        generator: tx-sender,
        mwh-amount: mwh-amount,
        generation-date: generation-date,
        energy-source: energy-source,
        location: location,
        issue-date: block-height,
        current-owner: tx-sender,
        retired: false,
        retirement-date: u0,
        retired-by: none
      }
    )
    
    ;; Update balances
    (let ((current-balance (get balance (get-balance tx-sender))))
      (map-set balances { owner: tx-sender } { balance: (+ current-balance mwh-amount) })
    )
    
    ;; Update generator stats
    (map-set generators
      { generator: tx-sender }
      (merge generator-info { total-issued: (+ (get total-issued generator-info) mwh-amount) })
    )
    
    (var-set cert-nonce (+ cert-id u1))
    (var-set total-issued (+ (var-get total-issued) mwh-amount))
    
    (ok cert-id)
  )
)

;; Transfer certificate
(define-public (transfer-certificate (cert-id uint) (to principal) (price uint))
  (let
    (
      (cert (unwrap! (map-get? certificates { cert-id: cert-id }) err-not-found))
      (trade-id (var-get trade-nonce))
    )
    (asserts! (is-eq (get current-owner cert) tx-sender) err-unauthorized)
    (asserts! (not (get retired cert)) err-already-retired)
    
    ;; Update certificate owner
    (map-set certificates
      { cert-id: cert-id }
      (merge cert { current-owner: to })
    )
    
    ;; Update balances
    (let
      (
        (from-balance (get balance (get-balance tx-sender)))
        (to-balance (get balance (get-balance to)))
      )
      (asserts! (>= from-balance (get mwh-amount cert)) err-insufficient-balance)
      (map-set balances { owner: tx-sender } { balance: (- from-balance (get mwh-amount cert)) })
      (map-set balances { owner: to } { balance: (+ to-balance (get mwh-amount cert)) })
    )
    
    ;; Record trade
    (map-set trades
      { trade-id: trade-id }
      {
        cert-id: cert-id,
        from: tx-sender,
        to: to,
        price: price,
        timestamp: block-height
      }
    )
    
    (var-set trade-nonce (+ trade-id u1))
    
    (ok trade-id)
  )
)

;; Retire certificate
(define-public (retire-certificate (cert-id uint))
  (let
    (
      (cert (unwrap! (map-get? certificates { cert-id: cert-id }) err-not-found))
    )
    (asserts! (is-eq (get current-owner cert) tx-sender) err-unauthorized)
    (asserts! (not (get retired cert)) err-already-retired)
    
    (map-set certificates
      { cert-id: cert-id }
      (merge cert {
        retired: true,
        retirement-date: block-height,
        retired-by: (some tx-sender)
      })
    )
    
    ;; Update balance
    (let ((current-balance (get balance (get-balance tx-sender))))
      (asserts! (>= current-balance (get mwh-amount cert)) err-insufficient-balance)
      (map-set balances { owner: tx-sender } { balance: (- current-balance (get mwh-amount cert)) })
    )
    
    (var-set total-retired (+ (var-get total-retired) (get mwh-amount cert)))
    
    (ok true)
  )
)


;; title: rec-certificate-manager
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

