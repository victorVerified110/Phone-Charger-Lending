;; Basic Phone Charger Lending System
;; Emergency device charging for community spaces

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_CHARGER_NOT_FOUND (err u101))
(define-constant ERR_CHARGER_UNAVAILABLE (err u102))
(define-constant ERR_ALREADY_CHECKED_OUT (err u103))
(define-constant ERR_NOT_CHECKED_OUT (err u104))

(define-map chargers
  { charger-id: uint }
  {
    charger-type: (string-ascii 20),
    is-available: bool,
    checked-out-by: (optional principal),
    checked-out-at: (optional uint),
    due-back-at: (optional uint)
  }
)

(define-map user-checkouts
  { user: principal }
  { active-checkout: (optional uint) }
)

(define-data-var next-charger-id uint u1)
(define-data-var checkout-duration uint u144) ;; ~24 hours in blocks

(define-public (add-charger (charger-type (string-ascii 20)))
  (let ((charger-id (var-get next-charger-id)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (map-set chargers
      { charger-id: charger-id }
      {
        charger-type: charger-type,
        is-available: true,
        checked-out-by: none,
        checked-out-at: none,
        due-back-at: none
      }
    )
    (var-set next-charger-id (+ charger-id u1))
    (ok charger-id)
  )
)

(define-public (checkout-charger (charger-id uint))
  (let (
    (charger (unwrap! (map-get? chargers { charger-id: charger-id }) ERR_CHARGER_NOT_FOUND))
    (user-checkout (default-to { active-checkout: none } (map-get? user-checkouts { user: tx-sender })))
    (current-block burn-block-height)
    (due-block (+ current-block (var-get checkout-duration)))
  )
    (asserts! (get is-available charger) ERR_CHARGER_UNAVAILABLE)
    (asserts! (is-none (get active-checkout user-checkout)) ERR_ALREADY_CHECKED_OUT)

    (map-set chargers
      { charger-id: charger-id }
      (merge charger {
        is-available: false,
        checked-out-by: (some tx-sender),
        checked-out-at: (some current-block),
        due-back-at: (some due-block)
      })
    )

    (map-set user-checkouts
      { user: tx-sender }
      { active-checkout: (some charger-id) }
    )

    (ok { charger-id: charger-id, due-back-at: due-block })
  )
)

(define-public (return-charger (charger-id uint))
  (let (
    (charger (unwrap! (map-get? chargers { charger-id: charger-id }) ERR_CHARGER_NOT_FOUND))
    (user-checkout (unwrap! (map-get? user-checkouts { user: tx-sender }) ERR_NOT_CHECKED_OUT))
  )
    (asserts! (is-eq (some charger-id) (get active-checkout user-checkout)) ERR_NOT_CHECKED_OUT)

    (map-set chargers
      { charger-id: charger-id }
      (merge charger {
        is-available: true,
        checked-out-by: none,
        checked-out-at: none,
        due-back-at: none
      })
    )

    (map-set user-checkouts
      { user: tx-sender }
      { active-checkout: none }
    )

    (ok true)
  )
)

(define-read-only (get-charger (charger-id uint))
  (map-get? chargers { charger-id: charger-id })
)

(define-read-only (get-user-checkout (user principal))
  (map-get? user-checkouts { user: user })
)

(define-read-only (is-overdue (charger-id uint))
  (match (map-get? chargers { charger-id: charger-id })
    charger (match (get due-back-at charger)
      due-block (> burn-block-height due-block)
      false
    )
    false
  )
)
