(define-constant err-not-found (err u401))
(define-constant err-unauthorized (err u402))
(define-constant err-invalid-status (err u403))
(define-constant err-already-disputed (err u404))
(define-constant err-not-mediator (err u405))

(define-data-var dispute-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map disputes uint {
    dispute-id: uint,
    donation-id: uint,
    filed-by: principal,
    respondent: principal,
    dispute-type: (string-ascii 50),
    status: (string-ascii 20),
    filed-at: uint,
    resolved-at: (optional uint),
    mediator: (optional principal),
    resolution: (string-ascii 500)
})

(define-map evidence-submissions { dispute-id: uint, party: principal } (list 5 (string-ascii 300)))

(define-map mediators principal bool)

(define-map donation-disputes uint uint)

(define-read-only (get-dispute (dispute-id uint))
    (map-get? disputes dispute-id)
)

(define-read-only (get-evidence (dispute-id uint) (party principal))
    (default-to (list) (map-get? evidence-submissions { dispute-id: dispute-id, party: party }))
)

(define-read-only (is-mediator (account principal))
    (default-to false (map-get? mediators account))
)

(define-read-only (get-donation-dispute (donation-id uint))
    (map-get? donation-disputes donation-id)
)

(define-public (register-mediator (mediator principal))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) err-unauthorized)
        (map-set mediators mediator true)
        (ok true)
    )
)

(define-public (file-dispute (donation-id uint) (respondent principal) (dispute-type (string-ascii 50)))
    (let (
        (dispute-id (+ (var-get dispute-counter) u1))
    )
        (asserts! (is-none (map-get? donation-disputes donation-id)) err-already-disputed)
        (map-set disputes dispute-id {
            dispute-id: dispute-id,
            donation-id: donation-id,
            filed-by: tx-sender,
            respondent: respondent,
            dispute-type: dispute-type,
            status: "filed",
            filed-at: stacks-block-height,
            resolved-at: none,
            mediator: none,
            resolution: ""
        })
        (map-set donation-disputes donation-id dispute-id)
        (var-set dispute-counter dispute-id)
        (ok dispute-id)
    )
)

(define-public (submit-evidence (dispute-id uint) (evidence (string-ascii 300)))
    (let (
        (dispute-data (unwrap! (map-get? disputes dispute-id) err-not-found))
        (current-evidence (default-to (list) (map-get? evidence-submissions { dispute-id: dispute-id, party: tx-sender })))
    )
        (asserts! (or 
            (is-eq tx-sender (get filed-by dispute-data))
            (is-eq tx-sender (get respondent dispute-data))
        ) err-unauthorized)
        (map-set evidence-submissions 
            { dispute-id: dispute-id, party: tx-sender }
            (unwrap-panic (as-max-len? (append current-evidence evidence) u5)))
        (ok true)
    )
)

(define-public (assign-mediator (dispute-id uint))
    (let (
        (dispute-data (unwrap! (map-get? disputes dispute-id) err-not-found))
    )
        (asserts! (default-to false (map-get? mediators tx-sender)) err-not-mediator)
        (asserts! (is-eq (get status dispute-data) "filed") err-invalid-status)
        (map-set disputes dispute-id 
            (merge dispute-data { 
                status: "under-review",
                mediator: (some tx-sender)
            }))
        (ok true)
    )
)

(define-public (resolve-dispute (dispute-id uint) (resolution (string-ascii 500)))
    (let (
        (dispute-data (unwrap! (map-get? disputes dispute-id) err-not-found))
    )
        (asserts! (is-eq (some tx-sender) (get mediator dispute-data)) err-unauthorized)
        (asserts! (is-eq (get status dispute-data) "under-review") err-invalid-status)
        (map-set disputes dispute-id 
            (merge dispute-data { 
                status: "resolved",
                resolved-at: (some stacks-block-height),
                resolution: resolution
            }))
        (ok true)
    )
)