;; Time-based Lockbox Smart Contract
;; Version: 1.0.0

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INVALID_TIME (err u101))
(define-constant ERR_LOCKBOX_EXISTS (err u102))
(define-constant ERR_LOCKBOX_NOT_FOUND (err u103))
(define-constant ERR_LOCKBOX_LOCKED (err u104))
(define-constant ERR_INVALID_DURATION (err u105))
(define-constant ERR_INSUFFICIENT_FUNDS (err u106))
(define-constant MINIMUM_LOCK_DURATION u144) ;; Minimum 1 day (in blocks)
(define-constant MAXIMUM_LOCK_DURATION u52560) ;; Maximum 1 year (in blocks)

;; Data Variables
(define-data-var fee-percentage uint u1) ;; 1% fee
(define-data-var total-lockboxes uint u0)

;; Data Maps
(define-map lockboxes
    { id: uint }
    {
        owner: principal,
        name: (string-ascii 50),
        description: (string-ascii 256),
        unlock-height: uint,
        creation-height: uint,
        duration: uint,
        is-active: bool,
        access-code: (buff 32),
        deposit-amount: uint,
    }
)

(define-map authorized-users
    {
        lockbox-id: uint,
        user: principal,
    }
    { can-access: bool }
)

;; Private Functions
(define-private (validate-duration (duration uint))
    (and
        (>= duration MINIMUM_LOCK_DURATION)
        (<= duration MAXIMUM_LOCK_DURATION)
    )
)

(define-private (calculate-fee (amount uint))
    (/ (* amount (var-get fee-percentage)) u100)
)

;; Public Functions
(define-public (create-lockbox
        (name (string-ascii 50))
        (description (string-ascii 256))
        (duration uint)
        (access-code (buff 32))
    )
    (let (
            (current-height burn-block-height)
            (unlock-height (+ current-height duration))
            (new-id (+ (var-get total-lockboxes) u1))
        )
        (asserts! (validate-duration duration) ERR_INVALID_DURATION)
        (try! (stx-transfer? (calculate-fee u1000000) tx-sender CONTRACT_OWNER))
        (map-set lockboxes { id: new-id } {
            owner: tx-sender,
            name: name,
            description: description,
            unlock-height: unlock-height,
            creation-height: current-height,
            duration: duration,
            is-active: true,
            access-code: access-code,
            deposit-amount: u0,
        })
        (var-set total-lockboxes new-id)
        (ok new-id)
    )
)
(define-public (add-authorized-user
        (lockbox-id uint)
        (user principal)
    )
    (let ((lockbox (unwrap! (map-get? lockboxes { id: lockbox-id }) ERR_LOCKBOX_NOT_FOUND)))
        (asserts! (is-eq tx-sender (get owner lockbox)) ERR_NOT_AUTHORIZED)
        (ok (map-set authorized-users {
            lockbox-id: lockbox-id,
            user: user,
        } { can-access: true }
        ))
    )
)

(define-public (remove-authorized-user
        (lockbox-id uint)
        (user principal)
    )
    (let ((lockbox (unwrap! (map-get? lockboxes { id: lockbox-id }) ERR_LOCKBOX_NOT_FOUND)))
        (asserts! (is-eq tx-sender (get owner lockbox)) ERR_NOT_AUTHORIZED)
        (ok (map-delete authorized-users {
            lockbox-id: lockbox-id,
            user: user,
        }))
    )
)

(define-read-only (can-access-lockbox (lockbox-id uint))
    (let (
            (lockbox (unwrap! (map-get? lockboxes { id: lockbox-id })
                ERR_LOCKBOX_NOT_FOUND
            ))
            (current-height burn-block-height)
        )
        (ok (and
            (get is-active lockbox)
            (or
                (is-eq tx-sender (get owner lockbox))
                (is-some (map-get? authorized-users {
                    lockbox-id: lockbox-id,
                    user: tx-sender,
                }))
            )
            (>= current-height (get unlock-height lockbox))
        ))
    )
)

(define-public (deposit-to-lockbox
        (lockbox-id uint)
        (amount uint)
    )
    (let ((lockbox (unwrap! (map-get? lockboxes { id: lockbox-id }) ERR_LOCKBOX_NOT_FOUND)))
        (asserts! (get is-active lockbox) ERR_LOCKBOX_LOCKED)
        (asserts!
            (is-ok (stx-transfer? amount tx-sender (as-contract tx-sender)))
            ERR_INSUFFICIENT_FUNDS
        )
        (map-set lockboxes { id: lockbox-id }
            (merge lockbox { deposit-amount: (+ (get deposit-amount lockbox) amount) })
        )
        (ok true)
    )
)

(define-public (withdraw-from-lockbox
        (lockbox-id uint)
        (amount uint)
    )
    (let (
            (lockbox (unwrap! (map-get? lockboxes { id: lockbox-id })
                ERR_LOCKBOX_NOT_FOUND
            ))
            (current-height burn-block-height)
        )
        (asserts! (get is-active lockbox) ERR_LOCKBOX_LOCKED)
        (asserts! (is-eq tx-sender (get owner lockbox)) ERR_NOT_AUTHORIZED)
        (asserts! (>= current-height (get unlock-height lockbox))
            ERR_LOCKBOX_LOCKED
        )
        (asserts! (<= amount (get deposit-amount lockbox)) ERR_INSUFFICIENT_FUNDS)
        (map-set lockboxes { id: lockbox-id }
            (merge lockbox { deposit-amount: (- (get deposit-amount lockbox) amount) })
        )
        (as-contract (stx-transfer? amount tx-sender (get owner lockbox)))
    )
)

;; Admin Functions
(define-public (update-fee-percentage (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        (asserts! (<= new-fee u10) ERR_INVALID_TIME)
        (ok (var-set fee-percentage new-fee))
    )
)

;; Getter Functions
(define-read-only (get-lockbox-info (lockbox-id uint))
    (map-get? lockboxes { id: lockbox-id })
)

(define-read-only (get-total-lockboxes)
    (ok (var-get total-lockboxes))
)

(define-read-only (get-remaining-time (lockbox-id uint))
    (let (
            (lockbox (unwrap! (map-get? lockboxes { id: lockbox-id })
                ERR_LOCKBOX_NOT_FOUND
            ))
            (current-height burn-block-height)
        )
        (if (>= current-height (get unlock-height lockbox))
            (ok u0)
            (ok (- (get unlock-height lockbox) current-height))
        )
    )
)
