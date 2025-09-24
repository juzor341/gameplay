;; Gaming Rewards Token - Earn rewards from gameplay achievements

;; Constants
(define-constant game-master tx-sender)
(define-constant err-master-only (err u200))
(define-constant err-insufficient-coins (err u201))
(define-constant err-invalid-player (err u202))
(define-constant err-no-rewards (err u203))
(define-constant err-coin-transfer-failed (err u204))
(define-constant err-reward-update-failed (err u205))
(define-constant err-coin-balance-failed (err u206))
(define-constant err-invalid-coin-amount (err u207))

;; Data Variables
(define-data-var coin-title (string-ascii 32) "GameCoin")
(define-data-var coin-ticker (string-ascii 10) "GCOIN")
(define-data-var coin-precision uint u6)
(define-data-var total-coins uint u0)
(define-data-var rewards-per-coin uint u0)

;; Maps
(define-map player-coins principal uint)
(define-map rewards-claimed principal uint)

;; Private Functions
(define-private (is-game-master)
    (is-eq tx-sender game-master))

(define-private (validate-player (player principal))
    (if (and (is-eq tx-sender player) (is-some (map-get? player-coins player)))
        (ok true)
        err-invalid-player))

;; Coin Management
(define-private (increase-coins (player principal) (coins uint))
    (let ((updated-coins (+ (default-to u0 (map-get? player-coins player)) coins)))
        (if (map-set player-coins player updated-coins)
            (ok true)
            err-coin-balance-failed)))

(define-private (decrease-coins (player principal) (coins uint))
    (let ((current-coins (default-to u0 (map-get? player-coins player))))
        (asserts! (>= current-coins coins) err-insufficient-coins)
        (if (map-set player-coins player (- current-coins coins))
            (ok true)
            err-coin-balance-failed)))

;; Reward Functions
(define-private (calculate-pending-rewards (player principal))
    (let ((coins (default-to u0 (map-get? player-coins player)))
          (claimed (default-to u0 (map-get? rewards-claimed player))))
        (- (* coins (var-get rewards-per-coin)) claimed)))

(define-private (update-reward-tracking (player principal))
    (let ((new-tracking (* (default-to u0 (map-get? player-coins player)) 
                          (var-get rewards-per-coin))))
        (if (map-set rewards-claimed player new-tracking)
            (ok true)
            err-reward-update-failed)))

;; Public Functions
(define-public (transfer-coins (coins uint) 
                              (from-player principal) 
                              (to-player principal) 
                              (note (optional (buff 34))))
    (begin
        (asserts! (> coins u0) err-invalid-coin-amount)
        (asserts! (is-some (map-get? player-coins from-player)) err-invalid-player)
        (asserts! (is-some (map-get? player-coins to-player)) err-invalid-player)
        (try! (validate-player from-player))
        (try! (update-reward-tracking from-player))
        (try! (update-reward-tracking to-player))
        (try! (decrease-coins from-player coins))
        (try! (increase-coins to-player coins))
        (ok true)))

(define-public (award-coins (coins uint) (player principal))
    (begin
        (asserts! (is-game-master) err-master-only)
        (asserts! (> coins u0) err-invalid-coin-amount)
        (asserts! (is-some (map-get? player-coins player)) err-invalid-player)
        (try! (update-reward-tracking player))
        (var-set total-coins (+ (var-get total-coins) coins))
        (try! (increase-coins player coins))
        (ok true)))

(define-public (distribute-rewards)
    (let ((reward-pool (stx-get-balance tx-sender)))
        (begin
            (asserts! (is-game-master) err-master-only)
            (asserts! (> (var-get total-coins) u0) err-coin-transfer-failed)
            (var-set rewards-per-coin 
                (+ (var-get rewards-per-coin)
                   (/ (* reward-pool u1000000) (var-get total-coins))))
            (try! (stx-transfer? reward-pool tx-sender (as-contract tx-sender)))
            (ok true))))

(define-public (claim-rewards)
    (let ((reward-amount (calculate-pending-rewards tx-sender)))
        (begin
            (asserts! (> reward-amount u0) err-no-rewards)
            (try! (update-reward-tracking tx-sender))
            (try! (as-contract (stx-transfer? reward-amount tx-sender tx-sender)))
            (ok true))))

;; Read-only Functions
(define-read-only (get-coin-name)
    (ok (var-get coin-title)))

(define-read-only (get-coin-symbol)
    (ok (var-get coin-ticker)))

(define-read-only (get-coin-decimals)
    (ok (var-get coin-precision)))

(define-read-only (get-player-coins (player principal))
    (ok (default-to u0 (map-get? player-coins player))))

(define-read-only (get-total-coins)
    (ok (var-get total-coins)))

(define-read-only (get-pending-rewards (player principal))
    (ok (calculate-pending-rewards player)))