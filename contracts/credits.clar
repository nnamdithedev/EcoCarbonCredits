;; EcoCarbon Credits - Sustainable environmental impact rewards

;; Constants
(define-constant eco-authority tx-sender)
(define-constant err-authority-only (err u300))
(define-constant err-insufficient-credits (err u301))
(define-constant err-invalid-participant (err u302))
(define-constant err-no-carbon-rewards (err u303))
(define-constant err-eco-transfer-failed (err u304))
(define-constant err-carbon-update-failed (err u305))
(define-constant err-credit-balance-failed (err u306))
(define-constant err-invalid-credit-amount (err u307))

;; Data Variables
(define-data-var credit-name (string-ascii 32) "EcoCarbon")
(define-data-var credit-code (string-ascii 10) "ECOCRB")
(define-data-var credit-scale uint u6)
(define-data-var total-credits uint u0)
(define-data-var carbon-rewards-per-credit uint u0)

;; Maps
(define-map participant-credits principal uint)
(define-map carbon-rewards-earned principal uint)

;; Private Functions
(define-private (is-eco-authority)
    (is-eq tx-sender eco-authority))

(define-private (validate-participant (participant principal))
    (if (and (is-eq tx-sender participant) (is-some (map-get? participant-credits participant)))
        (ok true)
        err-invalid-participant))

;; Credit Management
(define-private (boost-credits (participant principal) (credits uint))
    (let ((enhanced-credits (+ (default-to u0 (map-get? participant-credits participant)) credits)))
        (if (map-set participant-credits participant enhanced-credits)
            (ok true)
            err-credit-balance-failed)))

(define-private (reduce-credits (participant principal) (credits uint))
    (let ((existing-credits (default-to u0 (map-get? participant-credits participant))))
        (asserts! (>= existing-credits credits) err-insufficient-credits)
        (if (map-set participant-credits participant (- existing-credits credits))
            (ok true)
            err-credit-balance-failed)))

;; Carbon Reward Functions
(define-private (calculate-outstanding-carbon-rewards (participant principal))
    (let ((credits (default-to u0 (map-get? participant-credits participant)))
          (earned (default-to u0 (map-get? carbon-rewards-earned participant))))
        (- (* credits (var-get carbon-rewards-per-credit)) earned)))

(define-private (update-carbon-reward-record (participant principal))
    (let ((new-record (* (default-to u0 (map-get? participant-credits participant)) 
                        (var-get carbon-rewards-per-credit))))
        (if (map-set carbon-rewards-earned participant new-record)
            (ok true)
            err-carbon-update-failed)))

;; Public Functions
(define-public (exchange-credits (credits uint) 
                                (sender-participant principal) 
                                (receiver-participant principal) 
                                (transfer-memo (optional (buff 34))))
    (begin
        (asserts! (> credits u0) err-invalid-credit-amount)
        (asserts! (is-some (map-get? participant-credits sender-participant)) err-invalid-participant)
        (asserts! (is-some (map-get? participant-credits receiver-participant)) err-invalid-participant)
        (try! (validate-participant sender-participant))
        (try! (update-carbon-reward-record sender-participant))
        (try! (update-carbon-reward-record receiver-participant))
        (try! (reduce-credits sender-participant credits))
        (try! (boost-credits receiver-participant credits))
        (ok true)))

(define-public (issue-credits (credits uint) (participant principal))
    (begin
        (asserts! (is-eco-authority) err-authority-only)
        (asserts! (> credits u0) err-invalid-credit-amount)
        (asserts! (is-some (map-get? participant-credits participant)) err-invalid-participant)
        (try! (update-carbon-reward-record participant))
        (var-set total-credits (+ (var-get total-credits) credits))
        (try! (boost-credits participant credits))
        (ok true)))

(define-public (allocate-carbon-rewards)
    (let ((reward-fund (stx-get-balance tx-sender)))
        (begin
            (asserts! (is-eco-authority) err-authority-only)
            (asserts! (> (var-get total-credits) u0) err-eco-transfer-failed)
            (var-set carbon-rewards-per-credit 
                (+ (var-get carbon-rewards-per-credit)
                   (/ (* reward-fund u1000000) (var-get total-credits))))
            (try! (stx-transfer? reward-fund tx-sender (as-contract tx-sender)))
            (ok true))))

(define-public (harvest-carbon-rewards)
    (let ((reward-amount (calculate-outstanding-carbon-rewards tx-sender)))
        (begin
            (asserts! (> reward-amount u0) err-no-carbon-rewards)
            (try! (update-carbon-reward-record tx-sender))
            (try! (as-contract (stx-transfer? reward-amount tx-sender tx-sender)))
            (ok true))))

;; Read-only Functions
(define-read-only (get-credit-name)
    (ok (var-get credit-name)))

(define-read-only (get-credit-symbol)
    (ok (var-get credit-code)))

(define-read-only (get-credit-decimals)
    (ok (var-get credit-scale)))

(define-read-only (get-participant-credits (participant principal))
    (ok (default-to u0 (map-get? participant-credits participant))))

(define-read-only (get-total-credits)
    (ok (var-get total-credits)))

(define-read-only (get-outstanding-carbon-rewards (participant principal))
    (ok (calculate-outstanding-carbon-rewards participant)))