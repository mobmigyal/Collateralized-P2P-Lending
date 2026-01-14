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

;; Credit Scoring System Error Constants
(define-constant err-credit-score-invalid (err u120))
(define-constant err-credit-history-not-found (err u121))
(define-constant err-active-borrow-limit (err u122))

(define-data-var platform-fee uint u1)
(define-data-var min-collateral-ratio uint u150)
(define-data-var renewal-fee-percentage uint u5)
(define-data-var max-renewals uint u3)
(define-data-var max-active-borrow-amount uint u100000000)

;; Credit Scoring System Configuration
(define-data-var credit-score-enabled bool true)
(define-data-var min-credit-score uint u300)
(define-data-var max-credit-score uint u850)
(define-data-var default-credit-score uint u500)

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

(define-map ActiveBorrowed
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

;; Credit Scoring System Data Maps
(define-map CreditScores
    principal
    {
        score: uint,
        last-updated: uint,
        total-loans: uint,
        successful-repayments: uint,
        defaults: uint,
        total-volume: uint,
        avg-loan-duration: uint,
    }
)

(define-map CreditHistory
    {
        borrower: principal,
        loan-id: uint,
    }
    {
        loan-amount: uint,
        interest-rate: uint,
        duration: uint,
        repaid-on-time: bool,
        completion-height: uint,
        score-impact: int,
    }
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

;; Credit Scoring System Private Functions
(define-private (calculate-credit-score
        (total-loans uint)
        (successful-repayments uint)
        (defaults uint)
        (total-volume uint)
    )
    (let (
            (repayment-rate (if (is-eq total-loans u0)
                u100
                (/ (* successful-repayments u100) total-loans)
            ))
            (default-rate (if (is-eq total-loans u0)
                u0
                (/ (* defaults u100) total-loans)
            ))
            (volume-factor (if (< total-volume u1000000)
                u0
                u50
            ))
            (base-score (var-get default-credit-score))
            (score-adjustment (+ (/ (* repayment-rate u3) u1) ;; 3x weight on repayment rate
                (- u0 (/ (* default-rate u5) u1)) ;; 5x penalty for defaults
                volume-factor
            ))
        )
        (let ((calculated-score (+ base-score score-adjustment)))
            (if (< calculated-score (var-get min-credit-score))
                (var-get min-credit-score)
                (if (> calculated-score (var-get max-credit-score))
                    (var-get max-credit-score)
                    calculated-score
                )
            )
        )
    )
)

(define-private (update-credit-score-on-repayment
        (borrower principal)
        (loan-amount uint)
        (was-on-time bool)
    )
    (let (
            (current-score (default-to {
                score: (var-get default-credit-score),
                last-updated: (get-current-height),
                total-loans: u0,
                successful-repayments: u0,
                defaults: u0,
                total-volume: u0,
                avg-loan-duration: u0,
            }
                (map-get? CreditScores borrower)
            ))
            (new-total-loans (+ (get total-loans current-score) u1))
            (new-successful (if was-on-time
                (+ (get successful-repayments current-score) u1)
                (get successful-repayments current-score)
            ))
            (new-defaults (if was-on-time
                (get defaults current-score)
                (+ (get defaults current-score) u1)
            ))
            (new-volume (+ (get total-volume current-score) loan-amount))
        )
        (let ((new-score (calculate-credit-score new-total-loans new-successful new-defaults
                new-volume
            )))
            (map-set CreditScores borrower {
                score: new-score,
                last-updated: (get-current-height),
                total-loans: new-total-loans,
                successful-repayments: new-successful,
                defaults: new-defaults,
                total-volume: new-volume,
                avg-loan-duration: (get avg-loan-duration current-score),
            })
            new-score
        )
    )
)

;; Credit Scoring System Read-Only Functions
(define-read-only (get-credit-score (user principal))
    (match (map-get? CreditScores user)
        score-data (get score score-data)
        (var-get default-credit-score)
    )
)

(define-read-only (get-credit-profile (user principal))
    (map-get? CreditScores user)
)

(define-read-only (get-credit-history-entry
        (borrower principal)
        (loan-id uint)
    )
    (map-get? CreditHistory {
        borrower: borrower,
        loan-id: loan-id,
    })
)

(define-read-only (calculate-interest-rate-discount (user principal))
    (let (
            (credit-score (get-credit-score user))
            (excellent-threshold u750)
            (good-threshold u650)
        )
        (if (>= credit-score excellent-threshold)
            u20 ;; 20% discount for excellent credit
            (if (>= credit-score good-threshold)
                u10 ;; 10% discount for good credit
                u0 ;; No discount for fair/poor credit
            )
        )
    )
)

(define-read-only (get-recommended-collateral-ratio (user principal))
    (let (
            (credit-score (get-credit-score user))
            (base-ratio (var-get min-collateral-ratio))
            (excellent-threshold u750)
            (good-threshold u650)
            (fair-threshold u550)
        )
        (if (>= credit-score excellent-threshold)
            (/ (* base-ratio u80) u100) ;; 20% reduction for excellent credit
            (if (>= credit-score good-threshold)
                (/ (* base-ratio u90) u100) ;; 10% reduction for good credit
                (if (>= credit-score fair-threshold)
                    base-ratio ;; Standard ratio for fair credit
                    (/ (* base-ratio u120) u100) ;; 20% increase for poor credit
                )
            )
        )
    )
)

;; Existing Functions (unchanged)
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

(define-read-only (preview-loan-offer
        (borrower principal)
        (amount uint)
        (duration uint)
    )
    (let (
            (ratio (get-recommended-collateral-ratio borrower))
            (min-collateral (/ (* amount ratio) u100))
            (discount (calculate-interest-rate-discount borrower))
            (base-rate u15)
            (effective-rate (- base-rate (/ (* base-rate discount) u100)))
            (max-rate (+ effective-rate u5))
        )
        {
            borrower: borrower,
            amount: amount,
            duration: duration,
            min-collateral: min-collateral,
            min-interest-rate: effective-rate,
            max-interest-rate: max-rate,
        }
    )
)

;; Credit Scoring System Public Functions
(define-public (set-credit-score-config
        (enabled bool)
        (min-score uint)
        (max-score uint)
        (default-score uint)
    )
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (and (>= min-score u300) (<= max-score u850))
            err-credit-score-invalid
        )
        (asserts! (and (>= default-score min-score) (<= default-score max-score))
            err-credit-score-invalid
        )
        (var-set credit-score-enabled enabled)
        (var-set min-credit-score min-score)
        (var-set max-credit-score max-score)
        (var-set default-credit-score default-score)
        (ok true)
    )
)

(define-public (initialize-credit-score (user principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-none (map-get? CreditScores user)) err-loan-active)
        (map-set CreditScores user {
            score: (var-get default-credit-score),
            last-updated: (get-current-height),
            total-loans: u0,
            successful-repayments: u0,
            defaults: u0,
            total-volume: u0,
            avg-loan-duration: u0,
        })
        (ok true)
    )
)

(define-read-only (get-active-borrowed (user principal))
    (default-to u0 (map-get? ActiveBorrowed user))
)

(define-public (set-max-active-borrow-amount (new-max uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set max-active-borrow-amount new-max)
        (ok true)
    )
)

;; Enhanced existing functions with credit scoring integration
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
            (recommended-ratio (get-recommended-collateral-ratio tx-sender))
            (min-collateral-required (/ (* amount recommended-ratio) u100))
            (current-active (default-to u0 (map-get? ActiveBorrowed tx-sender)))
            (new-active (+ current-active amount))
        )
        (asserts! (and (> amount u0) (> collateral u0)) err-invalid-amount)
        (asserts! (>= (get-collateral-balance tx-sender) collateral)
            err-insufficient-collateral
        )
        (asserts! (>= collateral min-collateral-required)
            err-insufficient-collateral
        )
        (asserts! (<= interest-rate u100) err-invalid-amount)
        (asserts! (<= new-active (var-get max-active-borrow-amount)) err-active-borrow-limit)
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
        (map-set ActiveBorrowed tx-sender new-active)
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
            (current-height (get-current-height))
            (due-height (+ (get start-height loan) (get duration loan)))
            (was-on-time (<= current-height due-height))
            (current-active (default-to u0 (map-get? ActiveBorrowed tx-sender)))
            (new-active (if (> current-active (get amount loan)) (- current-active (get amount loan)) u0))
        )
        (asserts! (is-eq (get borrower loan) tx-sender) err-unauthorized)
        (asserts! (is-eq (get status loan) "ACTIVE") err-loan-not-found)
        (try! (transfer-stx (+ (get amount loan) interest) tx-sender (get lender loan)))
        (map-set Loans { loan-id: loan-id } (merge loan { status: "REPAID" }))
        (map-set CollateralVault tx-sender
            (+ (get-collateral-balance tx-sender) (get collateral loan))
        )
        (map-set ActiveBorrowed tx-sender new-active)
        (let ((new-score (update-credit-score-on-repayment tx-sender (get amount loan)
                was-on-time
            )))
            (map-set CreditHistory {
                borrower: tx-sender,
                loan-id: loan-id,
            } {
                loan-amount: (get amount loan),
                interest-rate: (get interest-rate loan),
                duration: (get duration loan),
                repaid-on-time: was-on-time,
                completion-height: current-height,
                score-impact: (if was-on-time
                    25
                    -50
                ),
            })
            (ok true)
        )
    )
)

(define-public (liquidate-loan (loan-id uint))
    (let (
            (loan (unwrap! (get-loan loan-id) err-loan-not-found))
            (current-height (get-current-height))
            (borrower (get borrower loan))
            (current-active (default-to u0 (map-get? ActiveBorrowed borrower)))
            (new-active (if (> current-active (get amount loan)) (- current-active (get amount loan)) u0))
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
        (map-set ActiveBorrowed borrower new-active)
        (let ((new-score (update-credit-score-on-repayment borrower
                (get amount loan) false
            )))
            (map-set CreditHistory {
                borrower: borrower,
                loan-id: loan-id,
            } {
                loan-amount: (get amount loan),
                interest-rate: (get interest-rate loan),
                duration: (get duration loan),
                repaid-on-time: false,
                completion-height: current-height,
                score-impact: -100,
            })
            (ok true)
        )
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
            (borrower-credit-score (get-credit-score (get borrower loan)))
            (discount (calculate-interest-rate-discount (get borrower loan)))
            (adjusted-rate (- interest-rate (/ (* interest-rate discount) u100)))
        )
        (asserts! (is-eq (get status loan) "PENDING") err-loan-not-open-for-bids)
        (asserts! (< adjusted-rate (get interest-rate loan)) err-bid-too-high)
        (asserts! (> interest-rate u0) err-invalid-amount)
        (map-set LoanBids {
            loan-id: loan-id,
            bidder: tx-sender,
        } {
            interest-rate: adjusted-rate,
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
