;; title: Multi-Signature Piggy Bank
;; version: 1.0.0
;; summary: A 2-of-3 multi-signature wallet for STX
;; description: This contract implements a piggy bank that requires 2 out of 3
;;              predefined principals to approve before any STX can be withdrawn.

;; traits
;;

;; token definitions
;;

;; constants
;;

;; Error codes
(define-constant err-not-authorized (err u100))
(define-constant err-not-signer (err u101))
(define-constant err-already-approved (err u102))
(define-constant err-insufficient-approvals (err u103))
(define-constant err-no-pending-withdrawal (err u104))
(define-constant err-insufficient-balance (err u105))
(define-constant err-transfer-failed (err u106))
(define-constant err-invalid-amount (err u107))
(define-constant err-self-approval (err u108))

;; Contract owner (deployer)
(define-constant contract-owner tx-sender)

;; Minimum approvals required (2 out of 3)
(define-constant required-approvals u2)

;; data vars
;;

;; The three authorized signers (set at deployment)
(define-data-var signer-1 principal tx-sender)
(define-data-var signer-2 principal tx-sender)
(define-data-var signer-3 principal tx-sender)

;; Track if signers have been initialized
(define-data-var signers-initialized bool false)

;; Current pending withdrawal request
(define-data-var pending-withdrawal-id uint u0)
(define-data-var pending-withdrawal-amount uint u0)
(define-data-var pending-withdrawal-recipient principal tx-sender)

;; data maps
;;

;; Track approvals for current withdrawal request
;; Key: signer principal, Value: has approved current withdrawal
(define-map withdrawal-approvals
    { withdrawal-id: uint, signer: principal }
    { approved: bool }
)

;; Track total deposits by each user
(define-map user-deposits
    { depositor: principal }
    { amount: uint }
)

;; public functions
;;

;; Initialize the three signers (can only be called once by contract owner)
(define-public (initialize-signers (s1 principal) (s2 principal) (s3 principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-not-authorized)
        (asserts! (not (var-get signers-initialized)) err-not-authorized)
        (asserts! (and
            (not (is-eq s1 s2))
            (not (is-eq s1 s3))
            (not (is-eq s2 s3))
        ) err-not-authorized)

        (var-set signer-1 s1)
        (var-set signer-2 s2)
        (var-set signer-3 s3)
        (var-set signers-initialized true)

        (ok true)
    )
)

;; Deposit STX into the piggy bank
(define-public (deposit (amount uint))
    (let
        (
            (current-balance (default-to { amount: u0 }
                (map-get? user-deposits { depositor: tx-sender })))
        )
        (asserts! (> amount u0) err-invalid-amount)

        ;; Transfer STX from sender to contract
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))

        ;; Update user's deposit balance
        (map-set user-deposits
            { depositor: tx-sender }
            { amount: (+ (get amount current-balance) amount) }
        )

        (ok amount)
    )
)

;; Request a withdrawal (can be called by anyone, but requires 2/3 approval)
(define-public (request-withdrawal (amount uint) (recipient principal))
    (begin
        (asserts! (var-get signers-initialized) err-not-authorized)
        (asserts! (> amount u0) err-invalid-amount)
        (asserts! (<= amount (stx-get-balance (as-contract tx-sender)))
            err-insufficient-balance)

        ;; Increment withdrawal ID and set new pending withdrawal
        (var-set pending-withdrawal-id (+ (var-get pending-withdrawal-id) u1))
        (var-set pending-withdrawal-amount amount)
        (var-set pending-withdrawal-recipient recipient)

        ;; Clear previous approvals for new withdrawal
        (map-delete withdrawal-approvals
            { withdrawal-id: (var-get pending-withdrawal-id), signer: (var-get signer-1) })
        (map-delete withdrawal-approvals
            { withdrawal-id: (var-get pending-withdrawal-id), signer: (var-get signer-2) })
        (map-delete withdrawal-approvals
            { withdrawal-id: (var-get pending-withdrawal-id), signer: (var-get signer-3) })

        (ok (var-get pending-withdrawal-id))
    )
)

;; Approve the pending withdrawal (must be called by one of the 3 signers)
(define-public (approve-withdrawal)
    (let
        (
            (current-withdrawal-id (var-get pending-withdrawal-id))
            (caller tx-sender)
        )
        (asserts! (var-get signers-initialized) err-not-authorized)
        (asserts! (> current-withdrawal-id u0) err-no-pending-withdrawal)
        (asserts! (is-authorized-signer caller) err-not-signer)

        ;; Check if already approved
        (asserts! (is-none (map-get? withdrawal-approvals
            { withdrawal-id: current-withdrawal-id, signer: caller }))
            err-already-approved)

        ;; Record approval
        (map-set withdrawal-approvals
            { withdrawal-id: current-withdrawal-id, signer: caller }
            { approved: true }
        )

        (ok true)
    )
)

;; Execute the withdrawal if it has enough approvals (2 out of 3)
(define-public (execute-withdrawal)
    (let
        (
            (current-withdrawal-id (var-get pending-withdrawal-id))
            (amount (var-get pending-withdrawal-amount))
            (recipient (var-get pending-withdrawal-recipient))
            (approval-count (count-approvals current-withdrawal-id))
        )
        (asserts! (var-get signers-initialized) err-not-authorized)
        (asserts! (> current-withdrawal-id u0) err-no-pending-withdrawal)
        (asserts! (>= approval-count required-approvals) err-insufficient-approvals)
        (asserts! (<= amount (stx-get-balance (as-contract tx-sender)))
            err-insufficient-balance)

        ;; Execute the transfer
        (try! (as-contract (stx-transfer? amount tx-sender recipient)))

        ;; Clear the pending withdrawal
        (var-set pending-withdrawal-amount u0)

        (ok amount)
    )
)

;; Cancel the current pending withdrawal (only by signers)
(define-public (cancel-withdrawal)
    (begin
        (asserts! (var-get signers-initialized) err-not-authorized)
        (asserts! (is-authorized-signer tx-sender) err-not-signer)
        (asserts! (> (var-get pending-withdrawal-id) u0) err-no-pending-withdrawal)

        ;; Clear pending withdrawal
        (var-set pending-withdrawal-amount u0)
        (var-set pending-withdrawal-recipient tx-sender)

        (ok true)
    )
)

;; Revoke approval for current withdrawal
(define-public (revoke-approval)
    (let
        (
            (current-withdrawal-id (var-get pending-withdrawal-id))
        )
        (asserts! (var-get signers-initialized) err-not-authorized)
        (asserts! (is-authorized-signer tx-sender) err-not-signer)
        (asserts! (> current-withdrawal-id u0) err-no-pending-withdrawal)

        ;; Remove approval
        (map-delete withdrawal-approvals
            { withdrawal-id: current-withdrawal-id, signer: tx-sender })

        (ok true)
    )
)

;; read only functions
;;

;; Check if a principal is an authorized signer
(define-read-only (is-authorized-signer (user principal))
    (or
        (is-eq user (var-get signer-1))
        (or
            (is-eq user (var-get signer-2))
            (is-eq user (var-get signer-3))
        )
    )
)

;; Get the three signers
(define-read-only (get-signers)
    (ok {
        signer-1: (var-get signer-1),
        signer-2: (var-get signer-2),
        signer-3: (var-get signer-3),
        initialized: (var-get signers-initialized)
    })
)

;; Get contract balance
(define-read-only (get-balance)
    (ok (stx-get-balance (as-contract tx-sender)))
)

;; Get user's deposit amount
(define-read-only (get-user-deposits (user principal))
    (ok (get amount (default-to { amount: u0 }
        (map-get? user-deposits { depositor: user }))))
)

;; Get current pending withdrawal info
(define-read-only (get-pending-withdrawal)
    (ok {
        withdrawal-id: (var-get pending-withdrawal-id),
        amount: (var-get pending-withdrawal-amount),
        recipient: (var-get pending-withdrawal-recipient),
        approvals: (count-approvals (var-get pending-withdrawal-id))
    })
)

;; Check if a signer has approved the current withdrawal
(define-read-only (has-approved (signer principal))
    (is-some (map-get? withdrawal-approvals
        { withdrawal-id: (var-get pending-withdrawal-id), signer: signer }))
)

;; Get approval status for all signers
(define-read-only (get-approval-status)
    (ok {
        signer-1-approved: (has-approved (var-get signer-1)),
        signer-2-approved: (has-approved (var-get signer-2)),
        signer-3-approved: (has-approved (var-get signer-3)),
        total-approvals: (count-approvals (var-get pending-withdrawal-id))
    })
)

;; private functions
;;

;; Count how many approvals the current withdrawal has
(define-private (count-approvals (withdrawal-id uint))
    (let
        (
            (s1-approved (is-some (map-get? withdrawal-approvals
                { withdrawal-id: withdrawal-id, signer: (var-get signer-1) })))
            (s2-approved (is-some (map-get? withdrawal-approvals
                { withdrawal-id: withdrawal-id, signer: (var-get signer-2) })))
            (s3-approved (is-some (map-get? withdrawal-approvals
                { withdrawal-id: withdrawal-id, signer: (var-get signer-3) })))
        )
        (+
            (if s1-approved u1 u0)
            (+
                (if s2-approved u1 u0)
                (if s3-approved u1 u0)
            )
        )
    )
)
