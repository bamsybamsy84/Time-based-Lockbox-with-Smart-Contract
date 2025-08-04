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

;; Trait definition for SIP-010 tokens
(define-trait sip-010-trait (
    (transfer
        (uint principal principal (optional (buff 34)))
        (response bool uint)
    )
    (get-name
        ()
        (response (string-ascii 32) uint)
    )
    (get-symbol
        ()
        (response (string-ascii 32) uint)
    )
    (get-decimals
        ()
        (response uint uint)
    )
    (get-balance
        (principal)
        (response uint uint)
    )
    (get-total-supply
        ()
        (response uint uint)
    )
    (get-token-uri
        ()
        (response (optional (string-utf8 256)) uint)
    )
))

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

(define-private (has-permission
        (lockbox-id uint)
        (user principal)
        (permission uint)
    )
    (let (
            (lockbox (map-get? lockboxes { id: lockbox-id }))
            (delegation (map-get? lockbox-delegations {
                lockbox-id: lockbox-id,
                delegate: user,
            }))
            (current-height burn-block-height)
        )
        (match lockbox
            some-lockbox (or
                (is-eq user (get owner some-lockbox))
                (match delegation
                    some-delegation (and
                        (get is-active some-delegation)
                        (> (bit-and (get permissions some-delegation) permission)
                            u0
                        )
                        (match (get expires-height some-delegation)
                            some-expiry (< current-height some-expiry)
                            true
                        )
                    )
                    false
                )
            )
            false
        )
    )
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
        (asserts! (has-permission lockbox-id tx-sender PERMISSION_DEPOSIT)
            ERR_NOT_AUTHORIZED
        )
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
        (asserts! (has-permission lockbox-id tx-sender PERMISSION_WITHDRAW)
            ERR_NOT_AUTHORIZED
        )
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
(define-constant ERR_INVALID_TOKEN (err u107))
(define-constant ERR_TOKEN_TRANSFER_FAILED (err u108))

(define-data-var supported-tokens (list 20 principal) (list))

(define-map token-lockboxes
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
        token-contract: principal,
        deposit-amount: uint,
    }
)

(define-private (is-supported-token (token principal))
    (is-some (index-of (var-get supported-tokens) token))
)

(define-public (add-supported-token (token principal))
    (let ((current-tokens (var-get supported-tokens)))
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        (asserts! (not (is-supported-token token)) ERR_LOCKBOX_EXISTS)
        (var-set supported-tokens
            (unwrap! (as-max-len? (append current-tokens token) u20)
                ERR_INVALID_TOKEN
            ))
        (ok true)
    )
)

(define-public (create-token-lockbox
        (name (string-ascii 50))
        (description (string-ascii 256))
        (duration uint)
        (access-code (buff 32))
        (token-contract <sip-010-trait>)
    )
    (let (
            (current-height burn-block-height)
            (unlock-height (+ current-height duration))
            (new-id (+ (var-get total-lockboxes) u1))
        )
        (asserts! (validate-duration duration) ERR_INVALID_DURATION)
        (asserts! (is-supported-token (contract-of token-contract))
            ERR_INVALID_TOKEN
        )
        (try! (stx-transfer? (calculate-fee u1000000) tx-sender CONTRACT_OWNER))
        (map-set token-lockboxes { id: new-id } {
            owner: tx-sender,
            name: name,
            description: description,
            unlock-height: unlock-height,
            creation-height: current-height,
            duration: duration,
            is-active: true,
            access-code: access-code,
            token-contract: (contract-of token-contract),
            deposit-amount: u0,
        })
        (var-set total-lockboxes new-id)
        (ok new-id)
    )
)

(define-public (deposit-tokens-to-lockbox
        (lockbox-id uint)
        (amount uint)
        (token-contract <sip-010-trait>)
    )
    (let ((lockbox (unwrap! (map-get? token-lockboxes { id: lockbox-id })
            ERR_LOCKBOX_NOT_FOUND
        )))
        (asserts! (get is-active lockbox) ERR_LOCKBOX_LOCKED)
        (asserts!
            (is-eq (contract-of token-contract) (get token-contract lockbox))
            ERR_INVALID_TOKEN
        )
        (let (
            )
            (match (contract-call? token-contract transfer amount tx-sender
                (as-contract tx-sender) none
            )
                success (begin
                    (map-set token-lockboxes { id: lockbox-id }
                        (merge lockbox { deposit-amount: (+ (get deposit-amount lockbox) amount) })
                    )
                    (ok true)
                )
                error
                ERR_TOKEN_TRANSFER_FAILED
            )
        )
    )
)

(define-public (withdraw-tokens-from-lockbox
        (lockbox-id uint)
        (amount uint)
        (token-contract <sip-010-trait>)
    )
    (let (
            (lockbox (unwrap! (map-get? token-lockboxes { id: lockbox-id })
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
        (asserts!
            (is-eq (contract-of token-contract) (get token-contract lockbox))
            ERR_INVALID_TOKEN
        )
        (let (
            )
            (match (as-contract (contract-call? token-contract transfer amount tx-sender
                (get owner lockbox) none
            ))
                success (begin
                    (map-set token-lockboxes { id: lockbox-id }
                        (merge lockbox { deposit-amount: (- (get deposit-amount lockbox) amount) })
                    )
                    (ok true)
                )
                error
                ERR_TOKEN_TRANSFER_FAILED
            )
        )
    )
)

(define-read-only (get-token-lockbox-info (lockbox-id uint))
    (map-get? token-lockboxes { id: lockbox-id })
)

(define-read-only (get-supported-tokens)
    (ok (var-get supported-tokens))
)

(define-constant ERR_RECOVERY_NOT_ENABLED (err u109))
(define-constant ERR_INSUFFICIENT_SIGNATURES (err u110))
(define-constant ERR_RECOVERY_ALREADY_INITIATED (err u111))
(define-constant ERR_RECOVERY_PERIOD_NOT_PASSED (err u112))
(define-constant ERR_INVALID_DELEGATION (err u113))
(define-constant ERR_DELEGATION_EXISTS (err u114))
(define-constant ERR_DELEGATION_NOT_FOUND (err u115))
(define-constant RECOVERY_DELAY u1008)

(define-constant PERMISSION_DEPOSIT u1)
(define-constant PERMISSION_WITHDRAW u2)
(define-constant PERMISSION_MANAGE u4)

(define-map recovery-configs
    { lockbox-id: uint }
    {
        is-enabled: bool,
        required-signatures: uint,
        recovery-guardians: (list 5 principal),
        emergency-delay: uint,
    }
)

(define-map recovery-requests
    { lockbox-id: uint }
    {
        requester: principal,
        initiated-height: uint,
        signatures: (list 5 principal),
        is-active: bool,
        target-amount: uint,
    }
)

(define-map lockbox-delegations
    {
        lockbox-id: uint,
        delegate: principal,
    }
    {
        permissions: uint,
        granted-height: uint,
        expires-height: (optional uint),
        is-active: bool,
    }
)

(define-public (setup-recovery-config
        (lockbox-id uint)
        (required-signatures uint)
        (guardians (list 5 principal))
        (emergency-delay uint)
    )
    (let ((lockbox (unwrap! (map-get? lockboxes { id: lockbox-id }) ERR_LOCKBOX_NOT_FOUND)))
        (asserts! (is-eq tx-sender (get owner lockbox)) ERR_NOT_AUTHORIZED)
        (asserts! (> required-signatures u0) ERR_INVALID_DURATION)
        (asserts! (<= required-signatures (len guardians)) ERR_INVALID_DURATION)
        (asserts! (>= emergency-delay RECOVERY_DELAY) ERR_INVALID_DURATION)
        (map-set recovery-configs { lockbox-id: lockbox-id } {
            is-enabled: true,
            required-signatures: required-signatures,
            recovery-guardians: guardians,
            emergency-delay: emergency-delay,
        })
        (ok true)
    )
)

(define-public (initiate-emergency-recovery
        (lockbox-id uint)
        (amount uint)
    )
    (let (
            (lockbox (unwrap! (map-get? lockboxes { id: lockbox-id })
                ERR_LOCKBOX_NOT_FOUND
            ))
            (recovery-config (unwrap! (map-get? recovery-configs { lockbox-id: lockbox-id })
                ERR_RECOVERY_NOT_ENABLED
            ))
            (current-height burn-block-height)
        )
        (asserts! (get is-enabled recovery-config) ERR_RECOVERY_NOT_ENABLED)
        (asserts!
            (is-none (map-get? recovery-requests { lockbox-id: lockbox-id }))
            ERR_RECOVERY_ALREADY_INITIATED
        )
        (asserts! (<= amount (get deposit-amount lockbox)) ERR_INSUFFICIENT_FUNDS)
        (map-set recovery-requests { lockbox-id: lockbox-id } {
            requester: tx-sender,
            initiated-height: current-height,
            signatures: (list),
            is-active: true,
            target-amount: amount,
        })
        (ok true)
    )
)

(define-public (sign-recovery-request (lockbox-id uint))
    (let (
            (recovery-config (unwrap! (map-get? recovery-configs { lockbox-id: lockbox-id })
                ERR_RECOVERY_NOT_ENABLED
            ))
            (recovery-request (unwrap! (map-get? recovery-requests { lockbox-id: lockbox-id })
                ERR_LOCKBOX_NOT_FOUND
            ))
        )
        (asserts! (get is-active recovery-request) ERR_LOCKBOX_LOCKED)
        (asserts!
            (is-some (index-of (get recovery-guardians recovery-config) tx-sender))
            ERR_NOT_AUTHORIZED
        )
        (asserts!
            (is-none (index-of (get signatures recovery-request) tx-sender))
            ERR_LOCKBOX_EXISTS
        )
        (let ((updated-signatures (unwrap!
                (as-max-len? (append (get signatures recovery-request) tx-sender)
                    u5
                )
                ERR_INVALID_DURATION
            )))
            (map-set recovery-requests { lockbox-id: lockbox-id }
                (merge recovery-request { signatures: updated-signatures })
            )
            (ok true)
        )
    )
)

(define-public (execute-emergency-recovery (lockbox-id uint))
    (let (
            (lockbox (unwrap! (map-get? lockboxes { id: lockbox-id })
                ERR_LOCKBOX_NOT_FOUND
            ))
            (recovery-config (unwrap! (map-get? recovery-configs { lockbox-id: lockbox-id })
                ERR_RECOVERY_NOT_ENABLED
            ))
            (recovery-request (unwrap! (map-get? recovery-requests { lockbox-id: lockbox-id })
                ERR_LOCKBOX_NOT_FOUND
            ))
            (current-height burn-block-height)
        )
        (asserts! (get is-active recovery-request) ERR_LOCKBOX_LOCKED)
        (asserts!
            (>= (len (get signatures recovery-request))
                (get required-signatures recovery-config)
            )
            ERR_INSUFFICIENT_SIGNATURES
        )
        (asserts!
            (>= current-height
                (+ (get initiated-height recovery-request)
                    (get emergency-delay recovery-config)
                ))
            ERR_RECOVERY_PERIOD_NOT_PASSED
        )
        (let ((recovery-amount (get target-amount recovery-request)))
            (map-set lockboxes { id: lockbox-id }
                (merge lockbox { deposit-amount: (- (get deposit-amount lockbox) recovery-amount) })
            )
            (map-delete recovery-requests { lockbox-id: lockbox-id })
            (as-contract (stx-transfer? recovery-amount tx-sender
                (get requester recovery-request)
            ))
        )
    )
)

(define-public (cancel-recovery-request (lockbox-id uint))
    (let (
            (lockbox (unwrap! (map-get? lockboxes { id: lockbox-id })
                ERR_LOCKBOX_NOT_FOUND
            ))
            (recovery-request (unwrap! (map-get? recovery-requests { lockbox-id: lockbox-id })
                ERR_LOCKBOX_NOT_FOUND
            ))
        )
        (asserts!
            (or
                (is-eq tx-sender (get owner lockbox))
                (is-eq tx-sender (get requester recovery-request))
            )
            ERR_NOT_AUTHORIZED
        )
        (map-delete recovery-requests { lockbox-id: lockbox-id })
        (ok true)
    )
)

(define-read-only (get-recovery-config (lockbox-id uint))
    (map-get? recovery-configs { lockbox-id: lockbox-id })
)

(define-read-only (get-recovery-request (lockbox-id uint))
    (map-get? recovery-requests { lockbox-id: lockbox-id })
)

(define-read-only (get-recovery-status (lockbox-id uint))
    (let (
            (recovery-config (map-get? recovery-configs { lockbox-id: lockbox-id }))
            (recovery-request (map-get? recovery-requests { lockbox-id: lockbox-id }))
        )
        (ok {
            has-recovery: (is-some recovery-config),
            active-request: (is-some recovery-request),
            signatures-count: (match recovery-request
                some-request (len (get signatures some-request))
                u0
            ),
        })
    )
)

(define-public (delegate-permissions
        (lockbox-id uint)
        (delegate principal)
        (permissions uint)
        (expires-height (optional uint))
    )
    (let ((lockbox (unwrap! (map-get? lockboxes { id: lockbox-id }) ERR_LOCKBOX_NOT_FOUND)))
        (asserts! (is-eq tx-sender (get owner lockbox)) ERR_NOT_AUTHORIZED)
        (asserts! (> permissions u0) ERR_INVALID_DELEGATION)
        (asserts! (<= permissions u7) ERR_INVALID_DELEGATION)
        (asserts!
            (is-none (map-get? lockbox-delegations {
                lockbox-id: lockbox-id,
                delegate: delegate,
            }))
            ERR_DELEGATION_EXISTS
        )
        (map-set lockbox-delegations {
            lockbox-id: lockbox-id,
            delegate: delegate,
        } {
            permissions: permissions,
            granted-height: burn-block-height,
            expires-height: expires-height,
            is-active: true,
        })
        (ok true)
    )
)

(define-public (revoke-delegation
        (lockbox-id uint)
        (delegate principal)
    )
    (let ((lockbox (unwrap! (map-get? lockboxes { id: lockbox-id }) ERR_LOCKBOX_NOT_FOUND)))
        (asserts! (is-eq tx-sender (get owner lockbox)) ERR_NOT_AUTHORIZED)
        (asserts!
            (is-some (map-get? lockbox-delegations {
                lockbox-id: lockbox-id,
                delegate: delegate,
            }))
            ERR_DELEGATION_NOT_FOUND
        )
        (map-delete lockbox-delegations {
            lockbox-id: lockbox-id,
            delegate: delegate,
        })
        (ok true)
    )
)

(define-public (update-delegation-permissions
        (lockbox-id uint)
        (delegate principal)
        (new-permissions uint)
    )
    (let (
            (lockbox (unwrap! (map-get? lockboxes { id: lockbox-id })
                ERR_LOCKBOX_NOT_FOUND
            ))
            (delegation (unwrap!
                (map-get? lockbox-delegations {
                    lockbox-id: lockbox-id,
                    delegate: delegate,
                })
                ERR_DELEGATION_NOT_FOUND
            ))
        )
        (asserts! (is-eq tx-sender (get owner lockbox)) ERR_NOT_AUTHORIZED)
        (asserts! (> new-permissions u0) ERR_INVALID_DELEGATION)
        (asserts! (<= new-permissions u7) ERR_INVALID_DELEGATION)
        (map-set lockbox-delegations {
            lockbox-id: lockbox-id,
            delegate: delegate,
        }
            (merge delegation { permissions: new-permissions })
        )
        (ok true)
    )
)

(define-read-only (get-delegation-info
        (lockbox-id uint)
        (delegate principal)
    )
    (map-get? lockbox-delegations {
        lockbox-id: lockbox-id,
        delegate: delegate,
    })
)

(define-read-only (has-delegation-permission
        (lockbox-id uint)
        (delegate principal)
        (permission uint)
    )
    (ok (has-permission lockbox-id delegate permission))
)
