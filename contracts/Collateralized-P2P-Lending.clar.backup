(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-insufficient-balance (err u101))
(define-constant err-invalid-amount (err u102))
(define-constant err-loan-not-found (err u103))
(define-constant err-loan-active (err u104))
(define-constant err-unauthorized (err u105))
(define-constant err-loan-expired (err u106))
(define-constant err-insufficient-collateral (err u107))
(define-constant err-loan-not-renewable (err u108))

(define-constant err-bid-not-found (err u110))
(define-constant err-bid-too-high (err u111))
(define-constant err-loan-not-open-for-bids (err u112))

(define-data-var platform-fee uint u1)
(define-data-var min-collateral-ratio uint u150)
(define-data-var renewal-fee-percentage uint u5)
(define-data-var max-renewals uint u3)

(define-map Loans
    { loan-id: uint }
    {
        borrower: principal,
        lender: principal,
        amount: uint,
        collateral: uint,
        interest-rate: uint,
        duration: uint,
        start-height: uint,
        status: (string-ascii 20),
        renewals-used: uint,
    }
)

(define-map UserLoans
    principal
    (list 10 uint)
)

(define-map CollateralVault
    principal
    uint
)

(define-map LoanBids
    {
        loan-id: uint,
        bidder: principal,
    }
    {
        interest-rate: uint,
        bid-height: uint,
    }
)

(define-map LoanBidders
    { loan-id: uint }
    (list 20 principal)
)

(define-private (transfer-stx
        (amount uint)
        (sender principal)
        (recipient principal)
    )
    (stx-transfer? amount sender recipient)
)

(define-private (get-current-height)
    burn-block-height
)

(define-read-only (get-loan (loan-id uint))
    (map-get? Loans { loan-id: loan-id })
)

(define-read-only (get-user-loans (user principal))
    (default-to (list) (map-get? UserLoans user))
)

(define-read-only (get-collateral-balance (user principal))
    (default-to u0 (map-get? CollateralVault user))
)

(define-read-only (get-loan-bid
        (loan-id uint)
        (bidder principal)
    )
    (map-get? LoanBids {
        loan-id: loan-id,
        bidder: bidder,
    })
)

(define-read-only (get-loan-bidders (loan-id uint))
    (default-to (list) (map-get? LoanBidders { loan-id: loan-id }))
)

(define-read-only (get-repayment-amount (loan-id uint))
    (match (get-loan loan-id)
        loan (+ (get amount loan)
            (/ (* (get amount loan) (get interest-rate loan)) u100)
        )
        u0
    )
)
(define-public (set-platform-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-fee u100) err-invalid-amount)
        (var-set platform-fee new-fee)
        (ok true)
    )
)

(define-public (deposit-collateral (amount uint))
    (begin
        (asserts! (> amount u0) err-invalid-amount)
        (try! (transfer-stx amount tx-sender (as-contract tx-sender)))
        (map-set CollateralVault tx-sender
            (+ (get-collateral-balance tx-sender) amount)
        )
        (ok true)
    )
)

(define-public (withdraw-collateral (amount uint))
    (begin
        (asserts! (>= (get-collateral-balance tx-sender) amount)
            err-insufficient-balance
        )
        (try! (as-contract (transfer-stx amount (as-contract tx-sender) tx-sender)))
        (map-set CollateralVault tx-sender
            (- (get-collateral-balance tx-sender) amount)
        )
        (ok true)
    )
)

(define-public (create-loan
        (amount uint)
        (collateral uint)
        (interest-rate uint)
        (duration uint)
    )
    (let (
            (loan-id (len (get-user-loans tx-sender)))
            (current-height (get-current-height))
        )
        (asserts! (and (> amount u0) (> collateral u0)) err-invalid-amount)
        (asserts! (>= (get-collateral-balance tx-sender) collateral)
            err-insufficient-collateral
        )
        (asserts!
            (>= collateral (* amount (/ (var-get min-collateral-ratio) u100)))
            err-insufficient-collateral
        )
        (asserts! (<= interest-rate u100) err-invalid-amount)
        (map-set Loans { loan-id: loan-id } {
            borrower: tx-sender,
            lender: tx-sender,
            amount: amount,
            collateral: collateral,
            interest-rate: interest-rate,
            duration: duration,
            start-height: current-height,
            status: "PENDING",
            renewals-used: u0,
        })
        (map-set UserLoans tx-sender
            (unwrap-panic (as-max-len? (append (get-user-loans tx-sender) loan-id) u10))
        )
        (map-set CollateralVault tx-sender
            (- (get-collateral-balance tx-sender) collateral)
        )
        (ok loan-id)
    )
)

(define-public (fund-loan (loan-id uint))
    (let (
            (loan (unwrap! (get-loan loan-id) err-loan-not-found))
            (fee (/ (* (var-get platform-fee) (get amount loan)) u100))
        )
        (asserts! (is-eq (get status loan) "PENDING") err-loan-active)
        (try! (transfer-stx (+ (get amount loan) fee) tx-sender (as-contract tx-sender)))
        (map-set Loans { loan-id: loan-id }
            (merge loan {
                lender: tx-sender,
                status: "ACTIVE",
                start-height: (get-current-height),
            })
        )
        (try! (as-contract (transfer-stx (get amount loan) (as-contract tx-sender)
            (get borrower loan)
        )))
        (try! (as-contract (transfer-stx fee (as-contract tx-sender) contract-owner)))
        (ok true)
    )
)

(define-public (repay-loan (loan-id uint))
    (let (
            (loan (unwrap! (get-loan loan-id) err-loan-not-found))
            (interest (/ (* (get amount loan) (get interest-rate loan)) u100))
        )
        (asserts! (is-eq (get borrower loan) tx-sender) err-unauthorized)
        (asserts! (is-eq (get status loan) "ACTIVE") err-loan-not-found)
        (try! (transfer-stx (+ (get amount loan) interest) tx-sender (get lender loan)))
        (map-set Loans { loan-id: loan-id } (merge loan { status: "REPAID" }))
        (map-set CollateralVault tx-sender
            (+ (get-collateral-balance tx-sender) (get collateral loan))
        )
        (ok true)
    )
)

(define-public (liquidate-loan (loan-id uint))
    (let (
            (loan (unwrap! (get-loan loan-id) err-loan-not-found))
            (current-height (get-current-height))
        )
        (asserts! (is-eq (get status loan) "ACTIVE") err-loan-not-found)
        (asserts!
            (>= current-height (+ (get start-height loan) (get duration loan)))
            err-unauthorized
        )
        (map-set Loans { loan-id: loan-id } (merge loan { status: "LIQUIDATED" }))
        (map-set CollateralVault (get lender loan)
            (+ (get-collateral-balance (get lender loan)) (get collateral loan))
        )
        (ok true)
    )
)

(define-read-only (can-renew-loan (loan-id uint))
    (match (get-loan loan-id)
        loan (let (
                (current-height (get-current-height))
                (expiry-height (+ (get start-height loan) (get duration loan)))
            )
            (and
                (is-eq (get status loan) "ACTIVE")
                (< current-height expiry-height)
                (< (get renewals-used loan) (var-get max-renewals))
            )
        )
        false
    )
)

(define-public (set-renewal-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-fee u50) err-invalid-amount)
        (var-set renewal-fee-percentage new-fee)
        (ok true)
    )
)

(define-public (renew-loan (loan-id uint))
    (let (
            (loan (unwrap! (get-loan loan-id) err-loan-not-found))
            (renewal-fee (/ (* (get amount loan) (var-get renewal-fee-percentage)) u100))
            (current-height (get-current-height))
        )
        (asserts! (is-eq (get borrower loan) tx-sender) err-unauthorized)
        (asserts! (can-renew-loan loan-id) err-loan-not-renewable)
        (try! (transfer-stx renewal-fee tx-sender (get lender loan)))
        (map-set Loans { loan-id: loan-id }
            (merge loan {
                start-height: current-height,
                renewals-used: (+ (get renewals-used loan) u1),
            })
        )
        (ok true)
    )
)

(define-public (place-bid
        (loan-id uint)
        (interest-rate uint)
    )
    (let (
            (loan (unwrap! (get-loan loan-id) err-loan-not-found))
            (current-bidders (get-loan-bidders loan-id))
        )
        (asserts! (is-eq (get status loan) "PENDING") err-loan-not-open-for-bids)
        (asserts! (< interest-rate (get interest-rate loan)) err-bid-too-high)
        (asserts! (> interest-rate u0) err-invalid-amount)
        (map-set LoanBids {
            loan-id: loan-id,
            bidder: tx-sender,
        } {
            interest-rate: interest-rate,
            bid-height: (get-current-height),
        })
        (if (is-none (index-of current-bidders tx-sender))
            (map-set LoanBidders { loan-id: loan-id }
                (unwrap-panic (as-max-len? (append current-bidders tx-sender) u20))
            )
            true
        )
        (ok true)
    )
)

(define-public (accept-bid
        (loan-id uint)
        (chosen-bidder principal)
    )
    (let (
            (loan (unwrap! (get-loan loan-id) err-loan-not-found))
            (bid (unwrap! (get-loan-bid loan-id chosen-bidder) err-bid-not-found))
            (fee (/ (* (var-get platform-fee) (get amount loan)) u100))
        )
        (asserts! (is-eq (get borrower loan) tx-sender) err-unauthorized)
        (asserts! (is-eq (get status loan) "PENDING") err-loan-not-open-for-bids)
        (try! (transfer-stx (+ (get amount loan) fee) chosen-bidder
            (as-contract tx-sender)
        ))
        (map-set Loans { loan-id: loan-id }
            (merge loan {
                lender: chosen-bidder,
                interest-rate: (get interest-rate bid),
                status: "ACTIVE",
                start-height: (get-current-height),
            })
        )
        (try! (as-contract (transfer-stx (get amount loan) (as-contract tx-sender) tx-sender)))
        (try! (as-contract (transfer-stx fee (as-contract tx-sender) contract-owner)))
        (ok true)
    )
)

(define-public (withdraw-bid (loan-id uint))
    (let (
            (loan (unwrap! (get-loan loan-id) err-loan-not-found))
            (bid (unwrap! (get-loan-bid loan-id tx-sender) err-bid-not-found))
        )
        (asserts! (is-eq (get status loan) "PENDING") err-loan-not-open-for-bids)
        (map-delete LoanBids {
            loan-id: loan-id,
            bidder: tx-sender,
        })
        (map-set LoanBidders { loan-id: loan-id }
            (filter is-not-sender (get-loan-bidders loan-id))
        )
        (ok true)
    )
)

(define-private (is-not-sender (bidder principal))
    (not (is-eq bidder tx-sender))
)
