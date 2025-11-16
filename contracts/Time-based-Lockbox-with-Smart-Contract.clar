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

(define-map owner-activity
    { owner: principal }
    { last-activity-height: uint }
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

(define-private (update-owner-activity (owner principal))
    (map-set owner-activity { owner: owner } { last-activity-height: burn-block-height })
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
        (update-owner-activity tx-sender)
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
        (update-owner-activity tx-sender)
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
(define-constant ERR_INHERITANCE_EXISTS (err u116))
(define-constant ERR_INHERITANCE_NOT_FOUND (err u117))
(define-constant ERR_OWNER_STILL_ACTIVE (err u118))
(define-constant ERR_INACTIVITY_PERIOD_NOT_MET (err u119))
(define-constant RECOVERY_DELAY u1008)
(define-constant MINIMUM_INACTIVITY_PERIOD u26280)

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

(define-map inheritance-configs
    { lockbox-id: uint }
    {
        beneficiary: principal,
        inactivity-period: uint,
        last-activity-height: uint,
        inheritance-percentage: uint,
        is-enabled: bool,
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

(define-public (setup-inheritance
        (lockbox-id uint)
        (beneficiary principal)
        (inactivity-period uint)
        (inheritance-percentage uint)
    )
    (let ((lockbox (unwrap! (map-get? lockboxes { id: lockbox-id }) ERR_LOCKBOX_NOT_FOUND)))
        (asserts! (is-eq tx-sender (get owner lockbox)) ERR_NOT_AUTHORIZED)
        (asserts! (>= inactivity-period MINIMUM_INACTIVITY_PERIOD)
            ERR_INVALID_DURATION
        )
        (asserts! (> inheritance-percentage u0) ERR_INVALID_DELEGATION)
        (asserts! (<= inheritance-percentage u100) ERR_INVALID_DELEGATION)
        (asserts!
            (is-none (map-get? inheritance-configs { lockbox-id: lockbox-id }))
            ERR_INHERITANCE_EXISTS
        )
        (update-owner-activity tx-sender)
        (map-set inheritance-configs { lockbox-id: lockbox-id } {
            beneficiary: beneficiary,
            inactivity-period: inactivity-period,
            last-activity-height: burn-block-height,
            inheritance-percentage: inheritance-percentage,
            is-enabled: true,
        })
        (ok true)
    )
)

(define-public (update-inheritance-beneficiary
        (lockbox-id uint)
        (new-beneficiary principal)
    )
    (let (
            (lockbox (unwrap! (map-get? lockboxes { id: lockbox-id })
                ERR_LOCKBOX_NOT_FOUND
            ))
            (inheritance-config (unwrap! (map-get? inheritance-configs { lockbox-id: lockbox-id })
                ERR_INHERITANCE_NOT_FOUND
            ))
        )
        (asserts! (is-eq tx-sender (get owner lockbox)) ERR_NOT_AUTHORIZED)
        (asserts! (get is-enabled inheritance-config) ERR_INHERITANCE_NOT_FOUND)
        (update-owner-activity tx-sender)
        (map-set inheritance-configs { lockbox-id: lockbox-id }
            (merge inheritance-config {
                beneficiary: new-beneficiary,
                last-activity-height: burn-block-height,
            })
        )
        (ok true)
    )
)

(define-public (claim-inheritance (lockbox-id uint))
    (let (
            (lockbox (unwrap! (map-get? lockboxes { id: lockbox-id })
                ERR_LOCKBOX_NOT_FOUND
            ))
            (inheritance-config (unwrap! (map-get? inheritance-configs { lockbox-id: lockbox-id })
                ERR_INHERITANCE_NOT_FOUND
            ))
            (activity-record (map-get? owner-activity { owner: (get owner lockbox) }))
            (current-height burn-block-height)
            (last-activity (match activity-record
                some-activity (get last-activity-height some-activity)
                (get last-activity-height inheritance-config)
            ))
        )
        (asserts! (get is-enabled inheritance-config) ERR_INHERITANCE_NOT_FOUND)
        (asserts! (is-eq tx-sender (get beneficiary inheritance-config))
            ERR_NOT_AUTHORIZED
        )
        (asserts!
            (>= current-height
                (+ last-activity (get inactivity-period inheritance-config))
            )
            ERR_INACTIVITY_PERIOD_NOT_MET
        )
        (let ((inheritance-amount (/
                (* (get deposit-amount lockbox)
                    (get inheritance-percentage inheritance-config)
                )
                u100
            )))
            (asserts! (> inheritance-amount u0) ERR_INSUFFICIENT_FUNDS)
            (map-set lockboxes { id: lockbox-id }
                (merge lockbox { deposit-amount: (- (get deposit-amount lockbox) inheritance-amount) })
            )
            (as-contract (stx-transfer? inheritance-amount tx-sender
                (get beneficiary inheritance-config)
            ))
        )
    )
)

(define-public (disable-inheritance (lockbox-id uint))
    (let (
            (lockbox (unwrap! (map-get? lockboxes { id: lockbox-id })
                ERR_LOCKBOX_NOT_FOUND
            ))
            (inheritance-config (unwrap! (map-get? inheritance-configs { lockbox-id: lockbox-id })
                ERR_INHERITANCE_NOT_FOUND
            ))
        )
        (asserts! (is-eq tx-sender (get owner lockbox)) ERR_NOT_AUTHORIZED)
        (update-owner-activity tx-sender)
        (map-delete inheritance-configs { lockbox-id: lockbox-id })
        (ok true)
    )
)

(define-read-only (get-inheritance-config (lockbox-id uint))
    (map-get? inheritance-configs { lockbox-id: lockbox-id })
)

(define-read-only (get-inheritance-status (lockbox-id uint))
    (let (
            (lockbox (map-get? lockboxes { id: lockbox-id }))
            (inheritance-config (map-get? inheritance-configs { lockbox-id: lockbox-id }))
        )
        (match inheritance-config
            some-config (match lockbox
                some-lockbox (let (
                        (activity-record (map-get? owner-activity { owner: (get owner some-lockbox) }))
                        (current-height burn-block-height)
                        (last-activity (match activity-record
                            some-activity (get last-activity-height some-activity)
                            (get last-activity-height some-config)
                        ))
                        (remaining-blocks (if (>= current-height
                                (+ last-activity
                                    (get inactivity-period some-config)
                                ))
                            u0
                            (-
                                (+ last-activity
                                    (get inactivity-period some-config)
                                )
                                current-height
                            )
                        ))
                    )
                    (ok {
                        has-inheritance: true,
                        beneficiary: (get beneficiary some-config),
                        remaining-blocks: remaining-blocks,
                        inheritance-percentage: (get inheritance-percentage some-config),
                        can-claim: (is-eq remaining-blocks u0),
                    })
                )
                (err ERR_LOCKBOX_NOT_FOUND)
            )
            (ok {
                has-inheritance: false,
                beneficiary: 'SP000000000000000000002Q6VF78,
                remaining-blocks: u0,
                inheritance-percentage: u0,
                can-claim: false,
            })
        )
    )
)

(define-constant ERR_NFT_ACCESS_NOT_FOUND (err u120))
(define-constant ERR_INVALID_NFT_ID (err u121))
(define-constant ERR_NFT_ACCESS_EXPIRED (err u122))
(define-constant ERR_NFT_MINT_LIMIT_REACHED (err u123))
(define-constant ERR_NOT_NFT_HOLDER (err u124))

(define-non-fungible-token lockbox-access-key uint)

(define-data-var next-nft-id uint u1)
(define-data-var total-minted uint u0)

(define-map nft-access-configs
    { nft-id: uint }
    {
        lockbox-id: uint,
        holder: principal,
        permissions: uint,
        expires-height: (optional uint),
        mint-height: uint,
        is-transferable: bool,
        access-count: uint,
        max-uses: (optional uint),
    }
)

(define-map lockbox-nft-configs
    { lockbox-id: uint }
    {
        max-nft-supply: uint,
        current-minted: uint,
        mint-price: uint,
        default-permissions: uint,
        default-duration: (optional uint),
        royalty-percentage: uint,
    }
)

(define-public (setup-nft-access
        (lockbox-id uint)
        (max-supply uint)
        (mint-price uint)
        (default-permissions uint)
        (default-duration (optional uint))
        (royalty-percentage uint)
    )
    (let ((lockbox (unwrap! (map-get? lockboxes { id: lockbox-id }) ERR_LOCKBOX_NOT_FOUND)))
        (asserts! (is-eq tx-sender (get owner lockbox)) ERR_NOT_AUTHORIZED)
        (asserts! (> max-supply u0) ERR_INVALID_DURATION)
        (asserts! (> default-permissions u0) ERR_INVALID_DELEGATION)
        (asserts! (<= default-permissions u7) ERR_INVALID_DELEGATION)
        (asserts! (<= royalty-percentage u25) ERR_INVALID_TIME)
        (map-set lockbox-nft-configs { lockbox-id: lockbox-id } {
            max-nft-supply: max-supply,
            current-minted: u0,
            mint-price: mint-price,
            default-permissions: default-permissions,
            default-duration: default-duration,
            royalty-percentage: royalty-percentage,
        })
        (ok true)
    )
)

(define-public (mint-access-nft
        (lockbox-id uint)
        (recipient principal)
        (custom-permissions (optional uint))
        (custom-duration (optional uint))
        (max-uses (optional uint))
        (is-transferable bool)
    )
    (let (
            (lockbox (unwrap! (map-get? lockboxes { id: lockbox-id })
                ERR_LOCKBOX_NOT_FOUND
            ))
            (nft-config (unwrap! (map-get? lockbox-nft-configs { lockbox-id: lockbox-id })
                ERR_NFT_ACCESS_NOT_FOUND
            ))
            (nft-id (var-get next-nft-id))
            (current-height burn-block-height)
        )
        (asserts! (is-eq tx-sender (get owner lockbox)) ERR_NOT_AUTHORIZED)
        (asserts!
            (< (get current-minted nft-config) (get max-nft-supply nft-config))
            ERR_NFT_MINT_LIMIT_REACHED
        )
        (asserts! (> (get mint-price nft-config) u0) ERR_INSUFFICIENT_FUNDS)
        (try! (stx-transfer? (get mint-price nft-config) tx-sender (get owner lockbox)))
        (try! (nft-mint? lockbox-access-key nft-id recipient))
        (let (
                (permissions (default-to (get default-permissions nft-config)
                    custom-permissions
                ))
                (expires-height (match custom-duration
                    some-duration (some (+ current-height some-duration))
                    (match (get default-duration nft-config)
                        some-default (some (+ current-height some-default))
                        none
                    )
                ))
            )
            (map-set nft-access-configs { nft-id: nft-id } {
                lockbox-id: lockbox-id,
                holder: recipient,
                permissions: permissions,
                expires-height: expires-height,
                mint-height: current-height,
                is-transferable: is-transferable,
                access-count: u0,
                max-uses: max-uses,
            })
            (map-set lockbox-nft-configs { lockbox-id: lockbox-id }
                (merge nft-config { current-minted: (+ (get current-minted nft-config) u1) })
            )
            (var-set next-nft-id (+ nft-id u1))
            (var-set total-minted (+ (var-get total-minted) u1))
            (ok nft-id)
        )
    )
)

(define-public (use-nft-access (nft-id uint))
    (let (
            (nft-config (unwrap! (map-get? nft-access-configs { nft-id: nft-id })
                ERR_NFT_ACCESS_NOT_FOUND
            ))
            (current-height burn-block-height)
        )
        (asserts!
            (is-eq (some tx-sender) (nft-get-owner? lockbox-access-key nft-id))
            ERR_NOT_NFT_HOLDER
        )
        (match (get expires-height nft-config)
            some-expiry (asserts! (< current-height some-expiry) ERR_NFT_ACCESS_EXPIRED)
            true
        )
        (match (get max-uses nft-config)
            some-max (asserts! (< (get access-count nft-config) some-max)
                ERR_NFT_ACCESS_EXPIRED
            )
            true
        )
        (map-set nft-access-configs { nft-id: nft-id }
            (merge nft-config { access-count: (+ (get access-count nft-config) u1) })
        )
        (ok (get lockbox-id nft-config))
    )
)

(define-public (transfer-access-nft
        (nft-id uint)
        (recipient principal)
    )
    (let ((nft-config (unwrap! (map-get? nft-access-configs { nft-id: nft-id })
            ERR_NFT_ACCESS_NOT_FOUND
        )))
        (asserts!
            (is-eq (some tx-sender) (nft-get-owner? lockbox-access-key nft-id))
            ERR_NOT_NFT_HOLDER
        )
        (asserts! (get is-transferable nft-config) ERR_NOT_AUTHORIZED)
        (try! (nft-transfer? lockbox-access-key nft-id tx-sender recipient))
        (map-set nft-access-configs { nft-id: nft-id }
            (merge nft-config { holder: recipient })
        )
        (ok true)
    )
)

(define-public (revoke-access-nft (nft-id uint))
    (let (
            (nft-config (unwrap! (map-get? nft-access-configs { nft-id: nft-id })
                ERR_NFT_ACCESS_NOT_FOUND
            ))
            (lockbox (unwrap! (map-get? lockboxes { id: (get lockbox-id nft-config) })
                ERR_LOCKBOX_NOT_FOUND
            ))
        )
        (asserts! (is-eq tx-sender (get owner lockbox)) ERR_NOT_AUTHORIZED)
        (try! (nft-burn? lockbox-access-key nft-id
            (unwrap! (nft-get-owner? lockbox-access-key nft-id)
                ERR_NOT_NFT_HOLDER
            )))
        (map-delete nft-access-configs { nft-id: nft-id })
        (ok true)
    )
)

(define-private (has-nft-permission
        (lockbox-id uint)
        (user principal)
        (permission uint)
    )
    (let ((user-nfts (get-user-nfts user)))
        (fold check-nft-permission user-nfts false)
    )
)

(define-private (check-nft-permission
        (nft-id uint)
        (already-has-perm bool)
    )
    (if already-has-perm
        true
        (match (map-get? nft-access-configs { nft-id: nft-id })
            some-config (let (
                    (current-height burn-block-height)
                    (is-valid-time (match (get expires-height some-config)
                        some-expiry (< current-height some-expiry)
                        true
                    ))
                    (is-valid-uses (match (get max-uses some-config)
                        some-max (< (get access-count some-config) some-max)
                        true
                    ))
                )
                (and is-valid-time is-valid-uses)
            )
            false
        )
    )
)

(define-private (get-user-nfts (user principal))
    (list u1 u2 u3 u4 u5)
)

(define-read-only (get-nft-access-config (nft-id uint))
    (map-get? nft-access-configs { nft-id: nft-id })
)

(define-read-only (get-lockbox-nft-config (lockbox-id uint))
    (map-get? lockbox-nft-configs { lockbox-id: lockbox-id })
)

(define-read-only (get-nft-stats)
    (ok {
        total-minted: (var-get total-minted),
        next-id: (var-get next-nft-id),
    })
)

(define-read-only (can-use-nft-access (nft-id uint))
    (match (map-get? nft-access-configs { nft-id: nft-id })
        some-config (let (
                (current-height burn-block-height)
                (is-valid-time (match (get expires-height some-config)
                    some-expiry (< current-height some-expiry)
                    true
                ))
                (is-valid-uses (match (get max-uses some-config)
                    some-max (< (get access-count some-config) some-max)
                    true
                ))
            )
            (ok (and is-valid-time is-valid-uses))
        )
        (ok false)
    )
)

(define-constant ERR_DISTRIBUTION_EXISTS (err u125))
(define-constant ERR_DISTRIBUTION_NOT_FOUND (err u126))
(define-constant ERR_INVALID_PERCENTAGE (err u127))
(define-constant ERR_PERCENTAGE_MISMATCH (err u128))
(define-constant ERR_TOO_MANY_BENEFICIARIES (err u129))
(define-constant ERR_DISTRIBUTION_ALREADY_EXECUTED (err u130))
(define-constant ERR_MINIMUM_AMOUNT_NOT_MET (err u131))

(define-map distribution-plans
    { lockbox-id: uint }
    {
        beneficiaries: (list 10 principal),
        percentages: (list 10 uint),
        minimum-amount: uint,
        auto-execute: bool,
        is-executed: bool,
        execution-height: (optional uint),
    }
)

(define-map beneficiary-claims
    {
        lockbox-id: uint,
        beneficiary: principal,
    }
    {
        claimed-amount: uint,
        claim-height: uint,
        is-claimed: bool,
    }
)

(define-public (setup-distribution-plan
        (lockbox-id uint)
        (beneficiaries (list 10 principal))
        (percentages (list 10 uint))
        (minimum-amount uint)
        (auto-execute bool)
    )
    (let (
            (lockbox (unwrap! (map-get? lockboxes { id: lockbox-id })
                ERR_LOCKBOX_NOT_FOUND
            ))
            (total-percentage (fold + percentages u0))
        )
        (asserts! (is-eq tx-sender (get owner lockbox)) ERR_NOT_AUTHORIZED)
        (asserts!
            (is-none (map-get? distribution-plans { lockbox-id: lockbox-id }))
            ERR_DISTRIBUTION_EXISTS
        )
        (asserts! (is-eq (len beneficiaries) (len percentages))
            ERR_PERCENTAGE_MISMATCH
        )
        (asserts! (> (len beneficiaries) u0) ERR_INVALID_PERCENTAGE)
        (asserts! (<= (len beneficiaries) u10) ERR_TOO_MANY_BENEFICIARIES)
        (asserts! (is-eq total-percentage u100) ERR_INVALID_PERCENTAGE)
        (map-set distribution-plans { lockbox-id: lockbox-id } {
            beneficiaries: beneficiaries,
            percentages: percentages,
            minimum-amount: minimum-amount,
            auto-execute: auto-execute,
            is-executed: false,
            execution-height: none,
        })
        (ok true)
    )
)

(define-public (execute-distribution (lockbox-id uint))
    (let (
            (lockbox (unwrap! (map-get? lockboxes { id: lockbox-id })
                ERR_LOCKBOX_NOT_FOUND
            ))
            (distribution (unwrap! (map-get? distribution-plans { lockbox-id: lockbox-id })
                ERR_DISTRIBUTION_NOT_FOUND
            ))
            (current-height burn-block-height)
            (total-amount (get deposit-amount lockbox))
        )
        (asserts! (>= current-height (get unlock-height lockbox))
            ERR_LOCKBOX_LOCKED
        )
        (asserts! (not (get is-executed distribution))
            ERR_DISTRIBUTION_ALREADY_EXECUTED
        )
        (asserts! (>= total-amount (get minimum-amount distribution))
            ERR_MINIMUM_AMOUNT_NOT_MET
        )
        (asserts!
            (or
                (is-eq tx-sender (get owner lockbox))
                (get auto-execute distribution)
            )
            ERR_NOT_AUTHORIZED
        )
        (try! (distribute-to-beneficiaries lockbox-id (get beneficiaries distribution)
            (get percentages distribution) total-amount
        ))
        (map-set distribution-plans { lockbox-id: lockbox-id }
            (merge distribution {
                is-executed: true,
                execution-height: (some current-height),
            })
        )
        (map-set lockboxes { id: lockbox-id }
            (merge lockbox { deposit-amount: u0 })
        )
        (ok true)
    )
)

(define-private (distribute-to-beneficiaries
        (lockbox-id uint)
        (beneficiaries (list 10 principal))
        (percentages (list 10 uint))
        (total-amount uint)
    )
    (let ((distribution-data {
            lockbox-id: lockbox-id,
            total-amount: total-amount,
            index: u0,
        }))
        (fold process-beneficiary-distribution (zip beneficiaries percentages)
            (ok distribution-data)
        )
    )
)

(define-private (process-beneficiary-distribution
        (beneficiary-data {
            beneficiary: principal,
            percentage: uint,
        })
        (previous-result (response {
            lockbox-id: uint,
            total-amount: uint,
            index: uint,
        }
            uint
        ))
    )
    (match previous-result
        ok-data (let (
                (amount-to-send (/
                    (* (get total-amount ok-data)
                        (get percentage beneficiary-data)
                    )
                    u100
                ))
                (current-height burn-block-height)
            )
            (match (as-contract (stx-transfer? amount-to-send tx-sender
                (get beneficiary beneficiary-data)
            ))
                success (begin
                    (map-set beneficiary-claims {
                        lockbox-id: (get lockbox-id ok-data),
                        beneficiary: (get beneficiary beneficiary-data),
                    } {
                        claimed-amount: amount-to-send,
                        claim-height: current-height,
                        is-claimed: true,
                    })
                    (ok (merge ok-data { index: (+ (get index ok-data) u1) }))
                )
                error (err error)
            )
        )
        err-val (err err-val)
    )
)

(define-private (zip
        (beneficiaries (list 10 principal))
        (percentages (list 10 uint))
    )
    (let (
            (len-ben (len beneficiaries))
            (len-per (len percentages))
        )
        (if (is-eq len-ben len-per)
            (map create-pair beneficiaries percentages)
            (list)
        )
    )
)

(define-private (create-pair
        (beneficiary principal)
        (percentage uint)
    )
    {
        beneficiary: beneficiary,
        percentage: percentage,
    }
)

(define-public (update-distribution-plan
        (lockbox-id uint)
        (beneficiaries (list 10 principal))
        (percentages (list 10 uint))
        (minimum-amount uint)
    )
    (let (
            (lockbox (unwrap! (map-get? lockboxes { id: lockbox-id })
                ERR_LOCKBOX_NOT_FOUND
            ))
            (distribution (unwrap! (map-get? distribution-plans { lockbox-id: lockbox-id })
                ERR_DISTRIBUTION_NOT_FOUND
            ))
            (total-percentage (fold + percentages u0))
        )
        (asserts! (is-eq tx-sender (get owner lockbox)) ERR_NOT_AUTHORIZED)
        (asserts! (not (get is-executed distribution))
            ERR_DISTRIBUTION_ALREADY_EXECUTED
        )
        (asserts! (is-eq (len beneficiaries) (len percentages))
            ERR_PERCENTAGE_MISMATCH
        )
        (asserts! (> (len beneficiaries) u0) ERR_INVALID_PERCENTAGE)
        (asserts! (<= (len beneficiaries) u10) ERR_TOO_MANY_BENEFICIARIES)
        (asserts! (is-eq total-percentage u100) ERR_INVALID_PERCENTAGE)
        (map-set distribution-plans { lockbox-id: lockbox-id }
            (merge distribution {
                beneficiaries: beneficiaries,
                percentages: percentages,
                minimum-amount: minimum-amount,
            })
        )
        (ok true)
    )
)

(define-public (cancel-distribution-plan (lockbox-id uint))
    (let (
            (lockbox (unwrap! (map-get? lockboxes { id: lockbox-id })
                ERR_LOCKBOX_NOT_FOUND
            ))
            (distribution (unwrap! (map-get? distribution-plans { lockbox-id: lockbox-id })
                ERR_DISTRIBUTION_NOT_FOUND
            ))
        )
        (asserts! (is-eq tx-sender (get owner lockbox)) ERR_NOT_AUTHORIZED)
        (asserts! (not (get is-executed distribution))
            ERR_DISTRIBUTION_ALREADY_EXECUTED
        )
        (map-delete distribution-plans { lockbox-id: lockbox-id })
        (ok true)
    )
)

(define-read-only (get-distribution-plan (lockbox-id uint))
    (map-get? distribution-plans { lockbox-id: lockbox-id })
)

(define-read-only (get-beneficiary-claim
        (lockbox-id uint)
        (beneficiary principal)
    )
    (map-get? beneficiary-claims {
        lockbox-id: lockbox-id,
        beneficiary: beneficiary,
    })
)

(define-read-only (calculate-beneficiary-share
        (lockbox-id uint)
        (beneficiary principal)
    )
    (match (map-get? distribution-plans { lockbox-id: lockbox-id })
        some-distribution (match (map-get? lockboxes { id: lockbox-id })
            some-lockbox (let (
                    (beneficiary-list (get beneficiaries some-distribution))
                    (percentage-list (get percentages some-distribution))
                    (beneficiary-index (index-of beneficiary-list beneficiary))
                )
                (match beneficiary-index
                    some-index (match (element-at percentage-list some-index)
                        some-percentage (ok {
                            percentage: some-percentage,
                            share-amount: (/
                                (* (get deposit-amount some-lockbox)
                                    some-percentage
                                )
                                u100
                            ),
                            total-amount: (get deposit-amount some-lockbox),
                        })
                        (err ERR_INVALID_PERCENTAGE)
                    )
                    (err ERR_NOT_AUTHORIZED)
                )
            )
            (err ERR_LOCKBOX_NOT_FOUND)
        )
        (err ERR_DISTRIBUTION_NOT_FOUND)
    )
)

(define-read-only (get-distribution-status (lockbox-id uint))
    (match (map-get? distribution-plans { lockbox-id: lockbox-id })
        some-distribution (match (map-get? lockboxes { id: lockbox-id })
            some-lockbox (let (
                    (current-height burn-block-height)
                    (is-unlocked (>= current-height (get unlock-height some-lockbox)))
                    (has-minimum (>= (get deposit-amount some-lockbox)
                        (get minimum-amount some-distribution)
                    ))
                )
                (ok {
                    has-plan: true,
                    is-executed: (get is-executed some-distribution),
                    can-execute: (and
                        is-unlocked
                        has-minimum
                        (not (get is-executed some-distribution))
                    ),
                    total-beneficiaries: (len (get beneficiaries some-distribution)),
                    minimum-amount: (get minimum-amount some-distribution),
                    current-amount: (get deposit-amount some-lockbox),
                })
            )
            (err ERR_LOCKBOX_NOT_FOUND)
        )
        (ok {
            has-plan: false,
            is-executed: false,
            can-execute: false,
            total-beneficiaries: u0,
            minimum-amount: u0,
            current-amount: u0,
        })
    )
)

(define-read-only (get-lockbox-dashboard (lockbox-id uint))
    (let (
            (lockbox (map-get? lockboxes { id: lockbox-id }))
            (recovery-config (map-get? recovery-configs { lockbox-id: lockbox-id }))
            (recovery-request (map-get? recovery-requests { lockbox-id: lockbox-id }))
            (inheritance-config (map-get? inheritance-configs { lockbox-id: lockbox-id }))
            (distribution (map-get? distribution-plans { lockbox-id: lockbox-id }))
            (nft-config (map-get? lockbox-nft-configs { lockbox-id: lockbox-id }))
            (current-height burn-block-height)
        )
        (match lockbox
            some-lockbox (ok {
                core: {
                    owner: (get owner some-lockbox),
                    is-active: (get is-active some-lockbox),
                    deposit-amount: (get deposit-amount some-lockbox),
                    unlock-height: (get unlock-height some-lockbox),
                    current-height: current-height,
                },
                recovery: {
                    has-config: (is-some recovery-config),
                    has-active-request: (is-some recovery-request),
                },
                inheritance: { has-inheritance: (is-some inheritance-config) },
                distribution: {
                    has-plan: (is-some distribution),
                    is-executed: (match distribution
                        some-distribution (get is-executed some-distribution)
                        false
                    ),
                },
                nft-access: {
                    has-nft-config: (is-some nft-config),
                    max-supply: (match nft-config
                        some-nft (get max-nft-supply some-nft)
                        u0
                    ),
                    current-minted: (match nft-config
                        some-nft (get current-minted some-nft)
                        u0
                    ),
                },
            })
            (err ERR_LOCKBOX_NOT_FOUND)
        )
    )
)
