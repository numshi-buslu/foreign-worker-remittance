;; Foreign Worker Remittance System
;; Cross-border money transfer system for migrant workers

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-insufficient-amount (err u101))
(define-constant err-invalid-recipient (err u102))
(define-constant err-transfer-not-found (err u103))
(define-constant err-transfer-already-completed (err u104))
(define-constant err-invalid-pickup-location (err u105))
(define-constant err-unauthorized-pickup (err u106))
(define-constant min-transfer-amount u1000) ;; 0.001 STX minimum
(define-constant max-transfer-amount u10000000000) ;; 10,000 STX maximum
(define-constant base-fee u50) ;; Base fee in micro-STX

;; Data Variables
(define-data-var next-transfer-id uint u1)
(define-data-var total-volume uint u0)
(define-data-var total-fees-collected uint u0)

;; Data Maps
(define-map transfers
  { transfer-id: uint }
  {
    sender: principal,
    recipient: principal,
    amount: uint,
    fee: uint,
    pickup-location: (string-ascii 64),
    recipient-name: (string-ascii 64),
    recipient-phone: (string-ascii 20),
    family-notification-sent: bool,
    status: (string-ascii 20), ;; "pending", "completed", "cancelled"
    created-at: uint,
    completed-at: (optional uint)
  }
)

(define-map pickup-locations
  { location-id: (string-ascii 64) }
  {
    name: (string-ascii 64),
    address: (string-ascii 128),
    active: bool,
    agent: principal
  }
)

(define-map user-stats
  { user: principal }
  {
    total-sent: uint,
    total-received: uint,
    transfer-count: uint
  }
)

;; Private Functions
(define-private (calculate-fee (amount uint))
  (+ base-fee (/ (* amount u25) u10000)) ;; 0.25% + base fee
)

(define-private (update-user-stats-sender (user principal) (amount uint))
  (let (
    (current-stats (default-to {total-sent: u0, total-received: u0, transfer-count: u0}
                    (map-get? user-stats {user: user})))
  )
    (map-set user-stats 
      {user: user}
      {
        total-sent: (+ (get total-sent current-stats) amount),
        total-received: (get total-received current-stats),
        transfer-count: (+ (get transfer-count current-stats) u1)
      }
    )
    (ok true)
  )
)

(define-private (update-user-stats-receiver (user principal) (amount uint))
  (let (
    (current-stats (default-to {total-sent: u0, total-received: u0, transfer-count: u0}
                    (map-get? user-stats {user: user})))
  )
    (map-set user-stats 
      {user: user}
      {
        total-sent: (get total-sent current-stats),
        total-received: (+ (get total-received current-stats) amount),
        transfer-count: (get transfer-count current-stats)
      }
    )
    (ok true)
  )
)

;; Public Functions

;; Setup pickup location (owner only)
(define-public (add-pickup-location (location-id (string-ascii 64))
                                   (name (string-ascii 64))
                                   (address (string-ascii 128))
                                   (agent principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set pickup-locations
      {location-id: location-id}
      {
        name: name,
        address: address,
        active: true,
        agent: agent
      }
    ))
  )
)

;; Initiate remittance transfer
(define-public (send-remittance (recipient principal)
                               (pickup-location (string-ascii 64))
                               (recipient-name (string-ascii 64))
                               (recipient-phone (string-ascii 20))
                               (amount uint))
  (let (
    (transfer-id (var-get next-transfer-id))
    (fee (calculate-fee amount))
    (total-cost (+ amount fee))
    (location-info (map-get? pickup-locations {location-id: pickup-location}))
  )
    ;; Validations
    (asserts! (>= amount min-transfer-amount) err-insufficient-amount)
    (asserts! (<= amount max-transfer-amount) err-insufficient-amount)
    (asserts! (is-some location-info) err-invalid-pickup-location)
    (asserts! (not (is-eq tx-sender recipient)) err-invalid-recipient)
    
    ;; Transfer STX from sender
    (try! (stx-transfer? total-cost tx-sender (as-contract tx-sender)))
    
    ;; Record transfer
    (map-set transfers
      {transfer-id: transfer-id}
      {
        sender: tx-sender,
        recipient: recipient,
        amount: amount,
        fee: fee,
        pickup-location: pickup-location,
        recipient-name: recipient-name,
        recipient-phone: recipient-phone,
        family-notification-sent: false,
        status: "pending",
        created-at: stacks-block-height,
        completed-at: none
      }
    )
    
    ;; Update stats and counters
    (unwrap-panic (update-user-stats-sender tx-sender amount))
    (var-set next-transfer-id (+ transfer-id u1))
    (var-set total-volume (+ (var-get total-volume) amount))
    (var-set total-fees-collected (+ (var-get total-fees-collected) fee))
    
    (ok transfer-id)
  )
)

;; Complete pickup at authorized location
(define-public (complete-pickup (transfer-id uint))
  (let (
    (transfer-info (unwrap! (map-get? transfers {transfer-id: transfer-id}) err-transfer-not-found))
    (pickup-location-id (get pickup-location transfer-info))
    (location-info (unwrap! (map-get? pickup-locations {location-id: pickup-location-id}) err-invalid-pickup-location))
  )
    ;; Validations
    (asserts! (is-eq (get status transfer-info) "pending") err-transfer-already-completed)
    (asserts! (is-eq tx-sender (get agent location-info)) err-unauthorized-pickup)
    
    ;; Transfer STX to recipient
    (try! (as-contract (stx-transfer? (get amount transfer-info) tx-sender (get recipient transfer-info))))
    
    ;; Update transfer status
    (map-set transfers
      {transfer-id: transfer-id}
      {
        sender: (get sender transfer-info),
        recipient: (get recipient transfer-info),
        amount: (get amount transfer-info),
        fee: (get fee transfer-info),
        pickup-location: (get pickup-location transfer-info),
        recipient-name: (get recipient-name transfer-info),
        recipient-phone: (get recipient-phone transfer-info),
        family-notification-sent: true,
        status: "completed",
        created-at: (get created-at transfer-info),
        completed-at: (some stacks-block-height)
      }
    )
    
    ;; Update recipient stats
    (unwrap-panic (update-user-stats-receiver (get recipient transfer-info) (get amount transfer-info)))
    
    (ok true)
  )
)

;; Cancel transfer (sender only, before pickup)
(define-public (cancel-transfer (transfer-id uint))
  (let (
    (transfer-info (unwrap! (map-get? transfers {transfer-id: transfer-id}) err-transfer-not-found))
  )
    ;; Validations
    (asserts! (is-eq tx-sender (get sender transfer-info)) err-unauthorized-pickup)
    (asserts! (is-eq (get status transfer-info) "pending") err-transfer-already-completed)
    
    ;; Refund to sender (minus a small cancellation fee)
    (let (
      (refund-amount (- (+ (get amount transfer-info) (get fee transfer-info)) base-fee))
    )
      (try! (as-contract (stx-transfer? refund-amount tx-sender (get sender transfer-info))))
    )
    
    ;; Update transfer status
    (map-set transfers
      {transfer-id: transfer-id}
      (merge (unwrap-panic (map-get? transfers {transfer-id: transfer-id}))
             {status: "cancelled", completed-at: (some stacks-block-height)})
    )
    
    (ok true)
  )
)

;; Read-only Functions

(define-read-only (get-transfer-info (transfer-id uint))
  (map-get? transfers {transfer-id: transfer-id})
)

(define-read-only (get-pickup-location (location-id (string-ascii 64)))
  (map-get? pickup-locations {location-id: location-id})
)

(define-read-only (get-user-stats (user principal))
  (map-get? user-stats {user: user})
)

(define-read-only (get-fee-estimate (amount uint))
  (calculate-fee amount)
)

(define-read-only (get-contract-stats)
  {
    total-volume: (var-get total-volume),
    total-fees-collected: (var-get total-fees-collected),
    next-transfer-id: (var-get next-transfer-id),
    min-transfer: min-transfer-amount,
    max-transfer: max-transfer-amount
  }
)

(define-read-only (get-transfer-by-sender (sender principal) (transfer-id uint))
  (let (
    (transfer-info (map-get? transfers {transfer-id: transfer-id}))
  )
    (match transfer-info
      transfer (if (is-eq (get sender transfer) sender) (some transfer) none)
      none
    )
  )
)


;; title: remittance-system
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

