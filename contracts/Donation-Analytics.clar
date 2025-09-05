(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-calculation (err u105))

(define-map reputation-scores principal {
    impact-score: uint,
    reliability-score: uint,
    total-donations: uint,
    completed-donations: uint,
    cancelled-donations: uint,
    avg-completion-time: uint,
    last-updated: uint
})

(define-map monthly-stats principal {
    month: uint,
    donations-count: uint,
    impact-points: uint,
    reliability-points: uint
})

(define-data-var global-impact-counter uint u0)

(define-read-only (get-reputation (entity principal))
    (map-get? reputation-scores entity)
)

(define-read-only (get-monthly-stats (entity principal))
    (map-get? monthly-stats entity)
)

(define-read-only (get-global-impact)
    (var-get global-impact-counter)
)

(define-read-only (calculate-impact-score (entity principal))
    (let (
        (reputation-data (default-to {
            impact-score: u0,
            reliability-score: u0,
            total-donations: u0,
            completed-donations: u0,
            cancelled-donations: u0,
            avg-completion-time: u0,
            last-updated: u0
        } (map-get? reputation-scores entity)))
        (completion-rate (if (> (get total-donations reputation-data) u0)
            (/ (* (get completed-donations reputation-data) u100) (get total-donations reputation-data))
            u0))
        (reliability-factor (if (> (get total-donations reputation-data) u0)
            (/ (* (- (get total-donations reputation-data) (get cancelled-donations reputation-data)) u100) (get total-donations reputation-data))
            u0))
        (base-score (* completion-rate reliability-factor))
        (bonus-points (if (> (get completed-donations reputation-data) u10) u25 u0))
        (final-score (+ base-score bonus-points))
    )
        (ok final-score)
    )
)

(define-public (update-reputation (entity principal) (donation-status (string-ascii 20)) (completion-time uint))
    (let (
        (current-reputation (default-to {
            impact-score: u0,
            reliability-score: u0,
            total-donations: u0,
            completed-donations: u0,
            cancelled-donations: u0,
            avg-completion-time: u0,
            last-updated: u0
        } (map-get? reputation-scores entity)))
        (new-total (+ (get total-donations current-reputation) u1))
        (new-completed (if (is-eq donation-status "completed") 
            (+ (get completed-donations current-reputation) u1) 
            (get completed-donations current-reputation)))
        (new-cancelled (if (is-eq donation-status "cancelled") 
            (+ (get cancelled-donations current-reputation) u1) 
            (get cancelled-donations current-reputation)))
        (new-avg-time (if (is-eq donation-status "completed")
            (/ (+ (* (get avg-completion-time current-reputation) (get completed-donations current-reputation)) completion-time) new-completed)
            (get avg-completion-time current-reputation)))
        (impact-score (unwrap! (calculate-impact-score entity) err-invalid-calculation))
    )
        (map-set reputation-scores entity {
            impact-score: impact-score,
            reliability-score: (if (> new-total u0) (/ (* new-completed u100) new-total) u0),
            total-donations: new-total,
            completed-donations: new-completed,
            cancelled-donations: new-cancelled,
            avg-completion-time: new-avg-time,
            last-updated: stacks-block-height
        })
        
        (if (is-eq donation-status "completed")
            (var-set global-impact-counter (+ (var-get global-impact-counter) u1))
            true)
        
        (ok true)
    )
)
