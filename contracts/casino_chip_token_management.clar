;; title: casino_chip_token_management
;; version: 1.0.0
;; summary: Smart contract for Casino Chip Token Management

(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INSUFFICIENT-BALANCE u402)
(define-constant ERR-PLAYER-NOT-FOUND u403)
(define-constant ERR-INVALID-AMOUNT u404)
(define-constant ERR-TABLE-FULL u405)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-chips-issued uint u0)

(define-map player-balances
  { player: principal }
  { balance: uint, created-at: uint }
)

(define-map table-sessions
  { table-id: uint }
  { dealer: principal, active: bool, chip-pool: uint, session-start: uint }
)

(define-map chip-transactions
  { txid: uint }
  { from: principal, to: principal, amount: uint, timestamp: uint, transaction-type: (string-ascii 20) }
)

(define-data-var transaction-counter uint u0)

(define-read-only (get-player-balance (player principal))
  (let ((player-data (map-get? player-balances { player: player })))
    (if (is-some player-data)
      (ok (get balance (unwrap-panic player-data)))
      (err ERR-PLAYER-NOT-FOUND)
    )
  )
)

(define-read-only (get-table-status (table-id uint))
  (let ((table-data (map-get? table-sessions { table-id: table-id })))
    (if (is-some table-data)
      (ok (unwrap-panic table-data))
      (err ERR-TABLE-FULL)
    )
  )
)

(define-read-only (get-total-chips-issued)
  (ok (var-get total-chips-issued))
)

(define-public (issue-chips (player principal) (amount uint))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (if (is-eq amount u0)
      (err ERR-INVALID-AMOUNT)
      (let ((current-balance (default-to u0 (get balance (map-get? player-balances { player: player })))))
        (begin
          (map-set player-balances
            { player: player }
            { balance: (+ current-balance amount), created-at: burn-block-height }
          )
          (var-set total-chips-issued (+ (var-get total-chips-issued) amount))
          (ok true)
        )
      )
    )
  )
)

(define-public (transfer-chips (recipient principal) (amount uint))
  (let ((sender-balance (default-to u0 (get balance (map-get? player-balances { player: tx-sender })))))
    (if (< sender-balance amount)
      (err ERR-INSUFFICIENT-BALANCE)
      (let ((recipient-balance (default-to u0 (get balance (map-get? player-balances { player: recipient })))))
        (begin
          (map-set player-balances
            { player: tx-sender }
            { balance: (- sender-balance amount), created-at: burn-block-height }
          )
          (map-set player-balances
            { player: recipient }
            { balance: (+ recipient-balance amount), created-at: burn-block-height }
          )
          (map-set chip-transactions
            { txid: (var-get transaction-counter) }
            { from: tx-sender, to: recipient, amount: amount, timestamp: burn-block-height, transaction-type: "transfer" }
          )
          (var-set transaction-counter (+ (var-get transaction-counter) u1))
          (ok true)
        )
      )
    )
  )
)

(define-public (open-table (table-id uint) (initial-pool uint))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (begin
      (map-set table-sessions
        { table-id: table-id }
        { dealer: tx-sender, active: true, chip-pool: initial-pool, session-start: burn-block-height }
      )
      (ok true)
    )
  )
)

(define-public (close-table (table-id uint))
  (let ((table-data (map-get? table-sessions { table-id: table-id })))
    (if (is-none table-data)
      (err ERR-TABLE-FULL)
      (let ((table (unwrap-panic table-data)))
        (if (not (is-eq tx-sender (get dealer table)))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set table-sessions
              { table-id: table-id }
              { dealer: (get dealer table), active: false, chip-pool: (get chip-pool table), session-start: (get session-start table) }
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (burn-chips (amount uint))
  (let ((sender-balance (default-to u0 (get balance (map-get? player-balances { player: tx-sender })))))
    (if (< sender-balance amount)
      (err ERR-INSUFFICIENT-BALANCE)
      (begin
        (map-set player-balances
          { player: tx-sender }
          { balance: (- sender-balance amount), created-at: burn-block-height }
        )
        (var-set total-chips-issued (- (var-get total-chips-issued) amount))
        (map-set chip-transactions
          { txid: (var-get transaction-counter) }
          { from: tx-sender, to: tx-sender, amount: amount, timestamp: burn-block-height, transaction-type: "burn" }
        )
        (var-set transaction-counter (+ (var-get transaction-counter) u1))
        (ok true)
      )
    )
  )
)
