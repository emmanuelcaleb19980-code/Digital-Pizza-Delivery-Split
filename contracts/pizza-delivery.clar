;; pizza-delivery-split.clar
;; Digital Pizza Delivery Split - Group food ordering with payment splitting

;; Data structures
(define-map orders
  { order-id: uint }
  {
    organizer: principal,
    restaurant: (string-ascii 100),
    delivery-address: (string-ascii 200),
    min-amount: uint,
    current-amount: uint,
    deadline: uint,
    status: (string-ascii 20),
    created-at: uint
  })

(define-map participants
  { order-id: uint, participant: principal }
  {
    amount: uint,
    items: (string-ascii 500),
    paid: bool
  })

(define-map order-counter uint uint)

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-AMOUNT (err u400))
(define-constant ERR-ORDER-CLOSED (err u410))
(define-constant ERR-DEADLINE-PASSED (err u408))

;; Initialize counter
(map-set order-counter u0 u0)

;; Create new group order
(define-public (create-order (restaurant (string-ascii 100))
                            (delivery-address (string-ascii 200))
                            (min-amount uint)
                            (deadline-blocks uint))
  (let ((order-id (+ (default-to u0 (map-get? order-counter u0)) u1)))
    (map-set order-counter u0 order-id)
    (map-set orders { order-id: order-id }
      {
        organizer: tx-sender,
        restaurant: restaurant,
        delivery-address: delivery-address,
        min-amount: min-amount,
        current-amount: u0,
        deadline: (+ burn-block-height deadline-blocks),
        status: "active",
        created-at: burn-block-height
      })
    (ok order-id)))

;; Join order with payment
(define-public (join-order (order-id uint) (items (string-ascii 500)) (amount uint))
  (let ((order (unwrap! (map-get? orders { order-id: order-id }) ERR-NOT-FOUND)))
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (is-eq (get status order) "active") ERR-ORDER-CLOSED)
    (asserts! (<= burn-block-height (get deadline order)) ERR-DEADLINE-PASSED)

    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))

    (map-set participants { order-id: order-id, participant: tx-sender }
      { amount: amount, items: items, paid: true })

    (map-set orders { order-id: order-id }
      (merge order { current-amount: (+ (get current-amount order) amount) }))

    (ok true)))

;; Finalize order if minimum met
(define-public (finalize-order (order-id uint))
  (let ((order (unwrap! (map-get? orders { order-id: order-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get organizer order)) ERR-UNAUTHORIZED)
    (asserts! (>= (get current-amount order) (get min-amount order)) ERR-INVALID-AMOUNT)
    (asserts! (is-eq (get status order) "active") ERR-ORDER-CLOSED)

    (map-set orders { order-id: order-id }
      (merge order { status: "finalized" }))

    (ok true)))

;; Cancel order and refund participants
(define-public (cancel-order (order-id uint))
  (let ((order (unwrap! (map-get? orders { order-id: order-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get organizer order)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status order) "active") ERR-ORDER-CLOSED)

    (map-set orders { order-id: order-id }
      (merge order { status: "cancelled" }))

    (ok true)))

;; Refund participant (called after cancellation)
(define-public (claim-refund (order-id uint))
  (let ((order (unwrap! (map-get? orders { order-id: order-id }) ERR-NOT-FOUND))
        (participant-data (unwrap! (map-get? participants { order-id: order-id, participant: tx-sender }) ERR-NOT-FOUND)))

    (asserts! (is-eq (get status order) "cancelled") ERR-ORDER-CLOSED)
    (asserts! (get paid participant-data) ERR-INVALID-AMOUNT)

    (try! (as-contract (stx-transfer? (get amount participant-data) tx-sender tx-sender)))

    (map-set participants { order-id: order-id, participant: tx-sender }
      (merge participant-data { paid: false }))

    (ok true)))

;; Read-only functions
(define-read-only (get-order (order-id uint))
  (map-get? orders { order-id: order-id }))

(define-read-only (get-participant (order-id uint) (participant principal))
  (map-get? participants { order-id: order-id, participant: participant }))

(define-read-only (get-order-count)
  (default-to u0 (map-get? order-counter u0)))
