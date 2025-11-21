;; Decentralized Clinical Trial Data Exchange Contract
;; Manages data encryption, access permissions, anonymization compliance,
;; usage tracking, and royalty distribution for clinical trial data

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-data (err u104))
(define-constant err-insufficient-payment (err u105))
(define-constant err-not-compliant (err u106))

;; Data Variables
(define-data-var platform-fee-percentage uint u5) ;; 5% platform fee
(define-data-var total-datasets uint u0)
(define-data-var total-access-grants uint u0)

;; Data Maps
(define-map datasets
  { dataset-id: uint }
  {
    owner: principal,
    data-hash: (buff 32),
    encryption-key-hash: (buff 32),
    metadata-uri: (string-ascii 256),
    access-price: uint,
    is-compliant: bool,
    anonymization-standard: (string-ascii 50),
    created-at: uint,
    total-revenue: uint,
    access-count: uint,
    is-active: bool
  }
)

(define-map access-permissions
  { dataset-id: uint, accessor: principal }
  {
    granted-at: uint,
    expires-at: uint,
    access-level: (string-ascii 20),
    payment-amount: uint,
    is-active: bool
  }
)

(define-map usage-logs
  { log-id: uint }
  {
    dataset-id: uint,
    accessor: principal,
    timestamp: uint,
    action: (string-ascii 50)
  }
)

(define-map royalty-balances
  { owner: principal }
  { balance: uint }
)

(define-map compliance-validators
  { validator: principal }
  { is-authorized: bool, validation-count: uint }
)

;; Private Functions
(define-private (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-percentage)) u100)
)

(define-private (calculate-owner-revenue (amount uint))
  (- amount (calculate-platform-fee amount))
)

;; Read-only Functions
(define-read-only (get-dataset (dataset-id uint))
  (map-get? datasets { dataset-id: dataset-id })
)

(define-read-only (get-access-permission (dataset-id uint) (accessor principal))
  (map-get? access-permissions { dataset-id: dataset-id, accessor: accessor })
)

(define-read-only (get-royalty-balance (owner principal))
  (default-to { balance: u0 } (map-get? royalty-balances { owner: owner }))
)

(define-read-only (get-total-datasets)
  (ok (var-get total-datasets))
)

(define-read-only (get-platform-fee-percentage)
  (ok (var-get platform-fee-percentage))
)

(define-read-only (is-access-valid (dataset-id uint) (accessor principal))
  (let
    (
      (permission (map-get? access-permissions { dataset-id: dataset-id, accessor: accessor }))
    )
    (match permission
      perm (and 
             (get is-active perm)
             (>= (get expires-at perm) stacks-block-height)
           )
      false
    )
  )
)

(define-read-only (is-compliance-validator (validator principal))
  (default-to false 
    (get is-authorized (map-get? compliance-validators { validator: validator }))
  )
)

;; Public Functions - Dataset Management
(define-public (register-dataset 
  (data-hash (buff 32))
  (encryption-key-hash (buff 32))
  (metadata-uri (string-ascii 256))
  (access-price uint)
  (anonymization-standard (string-ascii 50))
)
  (let
    (
      (dataset-id (+ (var-get total-datasets) u1))
    )
    (asserts! (> access-price u0) err-invalid-data)
    (map-set datasets
      { dataset-id: dataset-id }
      {
        owner: tx-sender,
        data-hash: data-hash,
        encryption-key-hash: encryption-key-hash,
        metadata-uri: metadata-uri,
        access-price: access-price,
        is-compliant: false,
        anonymization-standard: anonymization-standard,
        created-at: stacks-block-height,
        total-revenue: u0,
        access-count: u0,
        is-active: true
      }
    )
    (var-set total-datasets dataset-id)
    (ok dataset-id)
  )
)

(define-public (validate-compliance (dataset-id uint) (is-compliant bool))
  (let
    (
      (dataset (unwrap! (map-get? datasets { dataset-id: dataset-id }) err-not-found))
    )
    (asserts! (is-compliance-validator tx-sender) err-unauthorized)
    (map-set datasets
      { dataset-id: dataset-id }
      (merge dataset { is-compliant: is-compliant })
    )
    (ok true)
  )
)

(define-public (request-access (dataset-id uint) (duration uint))
  (let
    (
      (dataset (unwrap! (map-get? datasets { dataset-id: dataset-id }) err-not-found))
      (access-price (get access-price dataset))
      (platform-fee (calculate-platform-fee access-price))
      (owner-revenue (calculate-owner-revenue access-price))
      (owner (get owner dataset))
    )
    (asserts! (get is-active dataset) err-invalid-data)
    (asserts! (get is-compliant dataset) err-not-compliant)
    (asserts! (> duration u0) err-invalid-data)
    
    ;; Transfer payment from accessor to contract
    (try! (stx-transfer? access-price tx-sender (as-contract tx-sender)))
    
    ;; Update royalty balance for dataset owner
    (let
      (
        (current-balance (get balance (get-royalty-balance owner)))
      )
      (map-set royalty-balances
        { owner: owner }
        { balance: (+ current-balance owner-revenue) }
      )
    )
    
    ;; Grant access permission
    (map-set access-permissions
      { dataset-id: dataset-id, accessor: tx-sender }
      {
        granted-at: stacks-block-height,
        expires-at: (+ stacks-block-height duration),
        access-level: "read",
        payment-amount: access-price,
        is-active: true
      }
    )
    
    ;; Update dataset statistics
    (map-set datasets
      { dataset-id: dataset-id }
      (merge dataset {
        total-revenue: (+ (get total-revenue dataset) access-price),
        access-count: (+ (get access-count dataset) u1)
      })
    )
    
    (var-set total-access-grants (+ (var-get total-access-grants) u1))
    (ok true)
  )
)

(define-public (log-usage (dataset-id uint) (action (string-ascii 50)))
  (let
    (
      (log-id (var-get total-access-grants))
    )
    (asserts! (is-access-valid dataset-id tx-sender) err-unauthorized)
    (map-set usage-logs
      { log-id: log-id }
      {
        dataset-id: dataset-id,
        accessor: tx-sender,
        timestamp: stacks-block-height,
        action: action
      }
    )
    (ok log-id)
  )
)

(define-public (withdraw-royalties)
  (let
    (
      (balance-info (get-royalty-balance tx-sender))
      (balance (get balance balance-info))
    )
    (asserts! (> balance u0) err-invalid-data)
    (try! (as-contract (stx-transfer? balance tx-sender tx-sender)))
    (map-set royalty-balances
      { owner: tx-sender }
      { balance: u0 }
    )
    (ok balance)
  )
)

(define-public (revoke-access (dataset-id uint) (accessor principal))
  (let
    (
      (dataset (unwrap! (map-get? datasets { dataset-id: dataset-id }) err-not-found))
      (permission (unwrap! (map-get? access-permissions { dataset-id: dataset-id, accessor: accessor }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner dataset)) err-unauthorized)
    (map-set access-permissions
      { dataset-id: dataset-id, accessor: accessor }
      (merge permission { is-active: false })
    )
    (ok true)
  )
)

(define-public (deactivate-dataset (dataset-id uint))
  (let
    (
      (dataset (unwrap! (map-get? datasets { dataset-id: dataset-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner dataset)) err-unauthorized)
    (map-set datasets
      { dataset-id: dataset-id }
      (merge dataset { is-active: false })
    )
    (ok true)
  )
)

;; Admin Functions
(define-public (authorize-validator (validator principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set compliance-validators
      { validator: validator }
      { is-authorized: true, validation-count: u0 }
    )
    (ok true)
  )
)

(define-public (update-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u20) err-invalid-data) ;; Max 20% fee
    (var-set platform-fee-percentage new-fee)
    (ok true)
  )
)

(define-public (withdraw-platform-fees (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (try! (as-contract (stx-transfer? amount tx-sender contract-owner)))
    (ok true)
  )
)

;; title: trial-data-exchange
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

