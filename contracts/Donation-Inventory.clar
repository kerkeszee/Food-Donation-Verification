(define-constant err-not-found (err u501))
(define-constant err-unauthorized (err u502))
(define-constant err-already-exists (err u503))
(define-constant err-invalid-quantity (err u504))
(define-constant err-expired (err u505))

(define-data-var inventory-counter uint u0)
(define-data-var request-counter uint u0)

(define-map inventory-items uint {
    restaurant: principal,
    food-type: (string-ascii 50),
    quantity: uint,
    unit: (string-ascii 20),
    expiry-block: uint,
    available: bool,
    listed-at: uint
})

(define-map charity-requests uint {
    charity: principal,
    food-type: (string-ascii 50),
    min-quantity: uint,
    max-expiry-hours: uint,
    status: (string-ascii 20),
    created-at: uint
})

(define-map restaurant-inventory principal (list 50 uint))
(define-map charity-wishlist principal (list 30 uint))

(define-read-only (get-inventory-item (item-id uint))
    (map-get? inventory-items item-id)
)

(define-read-only (get-charity-request (request-id uint))
    (map-get? charity-requests request-id)
)

(define-read-only (get-restaurant-inventory (restaurant principal))
    (default-to (list) (map-get? restaurant-inventory restaurant))
)

(define-read-only (get-charity-wishlist (charity principal))
    (default-to (list) (map-get? charity-wishlist charity))
)

(define-read-only (check-expiry-status (item-id uint))
    (let (
        (item (unwrap! (map-get? inventory-items item-id) err-not-found))
        (blocks-remaining (if (> (get expiry-block item) stacks-block-height)
            (- (get expiry-block item) stacks-block-height)
            u0))
    )
        (ok { expired: (is-eq blocks-remaining u0), blocks-remaining: blocks-remaining })
    )
)

(define-public (list-inventory 
    (food-type (string-ascii 50))
    (quantity uint)
    (unit (string-ascii 20))
    (expiry-block uint)
)
    (let (
        (item-id (+ (var-get inventory-counter) u1))
        (current-list (default-to (list) (map-get? restaurant-inventory tx-sender)))
    )
        (asserts! (> quantity u0) err-invalid-quantity)
        (asserts! (> expiry-block stacks-block-height) err-expired)
        
        (map-set inventory-items item-id {
            restaurant: tx-sender,
            food-type: food-type,
            quantity: quantity,
            unit: unit,
            expiry-block: expiry-block,
            available: true,
            listed-at: stacks-block-height
        })
        
        (map-set restaurant-inventory tx-sender 
            (unwrap-panic (as-max-len? (append current-list item-id) u50)))
        
        (var-set inventory-counter item-id)
        (ok item-id)
    )
)

(define-public (request-food 
    (food-type (string-ascii 50))
    (min-quantity uint)
    (max-expiry-hours uint)
)
    (let (
        (request-id (+ (var-get request-counter) u1))
        (current-wishlist (default-to (list) (map-get? charity-wishlist tx-sender)))
    )
        (map-set charity-requests request-id {
            charity: tx-sender,
            food-type: food-type,
            min-quantity: min-quantity,
            max-expiry-hours: max-expiry-hours,
            status: "open",
            created-at: stacks-block-height
        })
        
        (map-set charity-wishlist tx-sender
            (unwrap-panic (as-max-len? (append current-wishlist request-id) u30)))
        
        (var-set request-counter request-id)
        (ok request-id)
    )
)

(define-public (claim-inventory (item-id uint))
    (let (
        (item (unwrap! (map-get? inventory-items item-id) err-not-found))
    )
        (asserts! (get available item) err-unauthorized)
        (asserts! (> (get expiry-block item) stacks-block-height) err-expired)
        
        (map-set inventory-items item-id 
            (merge item { available: false }))
        (ok true)
    )
)

(define-public (remove-inventory (item-id uint))
    (let (
        (item (unwrap! (map-get? inventory-items item-id) err-not-found))
    )
        (asserts! (is-eq tx-sender (get restaurant item)) err-unauthorized)
        
        (map-set inventory-items item-id 
            (merge item { available: false }))
        (ok true)
    )
)

(define-public (fulfill-request (request-id uint) (item-id uint))
    (let (
        (request (unwrap! (map-get? charity-requests request-id) err-not-found))
        (item (unwrap! (map-get? inventory-items item-id) err-not-found))
    )
        (asserts! (is-eq tx-sender (get restaurant item)) err-unauthorized)
        (asserts! (is-eq (get status request) "open") err-invalid-quantity)
        (asserts! (get available item) err-unauthorized)
        
        (map-set charity-requests request-id 
            (merge request { status: "fulfilled" }))
        
        (map-set inventory-items item-id 
            (merge item { available: false }))
        
        (ok true)
    )
)
