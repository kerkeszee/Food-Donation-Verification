(define-constant err-not-found (err u301))
(define-constant err-insufficient-points (err u302))
(define-constant err-invalid-reward (err u303))

(define-map reward-balances principal {
    points: uint,
    tier: uint,
    streak: uint,
    total-earned: uint,
    last-activity: uint
})

(define-map reward-catalog uint {
    name: (string-ascii 50),
    cost: uint,
    active: bool
})

(define-map redemption-history principal (list 50 uint))

(define-data-var reward-counter uint u0)

(define-read-only (get-reward-balance (entity principal))
    (map-get? reward-balances entity)
)

(define-read-only (get-reward-item (reward-id uint))
    (map-get? reward-catalog reward-id)
)

(define-read-only (get-redemption-history (entity principal))
    (default-to (list) (map-get? redemption-history entity))
)

(define-public (earn-points (entity principal) (points uint) (activity-type (string-ascii 20)))
    (let (
        (current-balance (default-to {
            points: u0,
            tier: u1,
            streak: u0,
            total-earned: u0,
            last-activity: u0
        } (map-get? reward-balances entity)))
        (new-points (+ (get points current-balance) points))
        (new-total (+ (get total-earned current-balance) points))
        (streak-bonus (if (< (- stacks-block-height (get last-activity current-balance)) u144) u1 u0))
        (new-streak (+ (get streak current-balance) streak-bonus))
        (new-tier (if (>= new-total u1000) u3 (if (>= new-total u500) u2 u1)))
    )
        (map-set reward-balances entity {
            points: new-points,
            tier: new-tier,
            streak: new-streak,
            total-earned: new-total,
            last-activity: stacks-block-height
        })
        (ok new-points)
    )
)

(define-public (redeem-reward (reward-id uint))
    (let (
        (reward-info (unwrap! (map-get? reward-catalog reward-id) err-not-found))
        (user-balance (unwrap! (map-get? reward-balances tx-sender) err-not-found))
        (redemption-list (default-to (list) (map-get? redemption-history tx-sender)))
    )
        (asserts! (get active reward-info) err-invalid-reward)
        (asserts! (>= (get points user-balance) (get cost reward-info)) err-insufficient-points)
        
        (map-set reward-balances tx-sender 
            (merge user-balance {points: (- (get points user-balance) (get cost reward-info))}))
        
        (map-set redemption-history tx-sender 
            (unwrap-panic (as-max-len? (append redemption-list reward-id) u50)))
        
        (ok reward-id)
    )
)

(define-public (create-reward (name (string-ascii 50)) (cost uint))
    (let (
        (reward-id (+ (var-get reward-counter) u1))
    )
        (map-set reward-catalog reward-id {
            name: name,
            cost: cost,
            active: true
        })
        (var-set reward-counter reward-id)
        (ok reward-id)
    )
)
