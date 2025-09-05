(define-constant err-not-found (err u201))
(define-constant err-unauthorized (err u202))
(define-constant err-already-flagged (err u203))

(define-map safety-alerts uint {
    donation-id: uint,
    alert-type: (string-ascii 30),
    severity: uint,
    flagged-at: uint,
    resolved: bool,
    notes: (string-ascii 200)
})

(define-map restaurant-safety-scores principal {
    total-alerts: uint,
    high-severity-count: uint,
    avg-shelf-life: uint,
    last-incident: uint
})

(define-data-var alert-counter uint u0)
(define-data-var global-safety-threshold uint u24)

(define-read-only (get-safety-alert (alert-id uint))
    (map-get? safety-alerts alert-id)
)

(define-read-only (get-restaurant-safety-score (restaurant principal))
    (map-get? restaurant-safety-scores restaurant)
)

(define-read-only (get-alert-counter)
    (var-get alert-counter)
)

(define-read-only (check-expiry-risk (expiry-date uint))
    (let (
        (current-block stacks-block-height)
        (blocks-until-expiry (if (> expiry-date current-block) (- expiry-date current-block) u0))
        (hours-until-expiry (/ blocks-until-expiry u6))
    )
        (if (<= hours-until-expiry (var-get global-safety-threshold))
            (ok { risk-level: u3, hours-remaining: hours-until-expiry })
            (if (<= hours-until-expiry u48)
                (ok { risk-level: u2, hours-remaining: hours-until-expiry })
                (ok { risk-level: u1, hours-remaining: hours-until-expiry })
            )
        )
    )
)

(define-public (flag-safety-concern 
    (donation-id uint) 
    (alert-type (string-ascii 30)) 
    (severity uint) 
    (notes (string-ascii 200))
)
    (let (
        (alert-id (+ (var-get alert-counter) u1))
    )
        (asserts! (<= severity u3) err-unauthorized)
        (asserts! (is-none (map-get? safety-alerts alert-id)) err-already-flagged)
        
        (map-set safety-alerts alert-id {
            donation-id: donation-id,
            alert-type: alert-type,
            severity: severity,
            flagged-at: stacks-block-height,
            resolved: false,
            notes: notes
        })
        
        (var-set alert-counter alert-id)
        (ok alert-id)
    )
)

(define-public (resolve-alert (alert-id uint))
    (let (
        (alert-data (unwrap! (map-get? safety-alerts alert-id) err-not-found))
    )
        (map-set safety-alerts alert-id 
            (merge alert-data { resolved: true }))
        (ok true)
    )
)

(define-public (update-safety-score (restaurant principal) (shelf-life uint) (had-incident bool))
    (let (
        (current-score (default-to {
            total-alerts: u0,
            high-severity-count: u0,
            avg-shelf-life: u0,
            last-incident: u0
        } (map-get? restaurant-safety-scores restaurant)))
        (new-incidents (if had-incident (+ (get total-alerts current-score) u1) (get total-alerts current-score)))
        (new-high-severity (if had-incident (+ (get high-severity-count current-score) u1) (get high-severity-count current-score)))
    )
        (map-set restaurant-safety-scores restaurant {
            total-alerts: new-incidents,
            high-severity-count: new-high-severity,
            avg-shelf-life: shelf-life,
            last-incident: (if had-incident stacks-block-height (get last-incident current-score))
        })
        (ok true)
    )
)
