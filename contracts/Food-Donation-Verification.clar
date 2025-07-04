(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-already-exists (err u104))

(define-data-var donation-counter uint u0)

(define-map restaurants principal {
    name: (string-ascii 100),
    address: (string-ascii 200),
    verified: bool,
    total-donations: uint
})

(define-map charities principal {
    name: (string-ascii 100),
    address: (string-ascii 200),
    verified: bool,
    total-received: uint
})

(define-map donations uint {
    id: uint,
    restaurant: principal,
    charity: principal,
    food-type: (string-ascii 50),
    quantity: uint,
    unit: (string-ascii 20),
    expiry-date: uint,
    status: (string-ascii 20),
    created-at: uint,
    pickup-time: (optional uint),
    delivered-time: (optional uint),
    notes: (string-ascii 500)
})

(define-map donation-history principal (list 100 uint))

(define-read-only (get-restaurant (restaurant principal))
    (map-get? restaurants restaurant)
)

(define-read-only (get-charity (charity principal))
    (map-get? charities charity)
)

(define-read-only (get-donation (donation-id uint))
    (map-get? donations donation-id)
)

(define-read-only (get-donation-counter)
    (var-get donation-counter)
)

(define-read-only (get-restaurant-donations (restaurant principal))
    (default-to (list) (map-get? donation-history restaurant))
)

(define-read-only (get-charity-donations (charity principal))
    (default-to (list) (map-get? donation-history charity))
)

(define-public (register-restaurant (name (string-ascii 100)) (address (string-ascii 200)))
    (begin
        (asserts! (is-none (map-get? restaurants tx-sender)) err-already-exists)
        (map-set restaurants tx-sender {
            name: name,
            address: address,
            verified: false,
            total-donations: u0
        })
        (ok true)
    )
)

(define-public (register-charity (name (string-ascii 100)) (address (string-ascii 200)))
    (begin
        (asserts! (is-none (map-get? charities tx-sender)) err-already-exists)
        (map-set charities tx-sender {
            name: name,
            address: address,
            verified: false,
            total-received: u0
        })
        (ok true)
    )
)

(define-public (verify-restaurant (restaurant principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-some (map-get? restaurants restaurant)) err-not-found)
        (map-set restaurants restaurant 
            (merge (unwrap-panic (map-get? restaurants restaurant)) {verified: true}))
        (ok true)
    )
)

(define-public (verify-charity (charity principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-some (map-get? charities charity)) err-not-found)
        (map-set charities charity 
            (merge (unwrap-panic (map-get? charities charity)) {verified: true}))
        (ok true)
    )
)

(define-public (create-donation 
    (charity principal)
    (food-type (string-ascii 50))
    (quantity uint)
    (unit (string-ascii 20))
    (expiry-date uint)
    (notes (string-ascii 500))
)
    (let (
        (donation-id (+ (var-get donation-counter) u1))
        (restaurant-data (unwrap! (map-get? restaurants tx-sender) err-not-found))
        (charity-data (unwrap! (map-get? charities charity) err-not-found))
        (current-donations (default-to (list) (map-get? donation-history tx-sender)))
    )
        (asserts! (get verified restaurant-data) err-unauthorized)
        (asserts! (get verified charity-data) err-unauthorized)
        
        (map-set donations donation-id {
            id: donation-id,
            restaurant: tx-sender,
            charity: charity,
            food-type: food-type,
            quantity: quantity,
            unit: unit,
            expiry-date: expiry-date,
            status: "pending",
            created-at: stacks-block-height,
            pickup-time: none,
            delivered-time: none,
            notes: notes
        })
        
        (map-set donation-history tx-sender (unwrap-panic (as-max-len? (append current-donations donation-id) u100)))
        
        (let ((charity-donations (default-to (list) (map-get? donation-history charity))))
            (map-set donation-history charity (unwrap-panic (as-max-len? (append charity-donations donation-id) u100)))
        )
        
        (var-set donation-counter donation-id)
        (ok donation-id)
    )
)

(define-public (accept-donation (donation-id uint))
    (let (
        (donation-data (unwrap! (map-get? donations donation-id) err-not-found))
    )
        (asserts! (is-eq tx-sender (get charity donation-data)) err-unauthorized)
        (asserts! (is-eq (get status donation-data) "pending") err-invalid-status)
        
        (map-set donations donation-id 
            (merge donation-data {status: "accepted"}))
        (ok true)
    )
)

(define-public (pickup-donation (donation-id uint))
    (let (
        (donation-data (unwrap! (map-get? donations donation-id) err-not-found))
    )
        (asserts! (is-eq tx-sender (get charity donation-data)) err-unauthorized)
        (asserts! (is-eq (get status donation-data) "accepted") err-invalid-status)
        
        (map-set donations donation-id 
            (merge donation-data {
                status: "picked-up",
                pickup-time: (some stacks-block-height)
            }))
        (ok true)
    )
)

(define-public (complete-donation (donation-id uint))
    (let (
        (donation-data (unwrap! (map-get? donations donation-id) err-not-found))
        (restaurant-data (unwrap-panic (map-get? restaurants (get restaurant donation-data))))
        (charity-data (unwrap-panic (map-get? charities (get charity donation-data))))
    )
        (asserts! (is-eq tx-sender (get charity donation-data)) err-unauthorized)
        (asserts! (is-eq (get status donation-data) "picked-up") err-invalid-status)
        
        (map-set donations donation-id 
            (merge donation-data {
                status: "completed",
                delivered-time: (some stacks-block-height)
            }))
        
        (map-set restaurants (get restaurant donation-data)
            (merge restaurant-data {total-donations: (+ (get total-donations restaurant-data) u1)}))
        
        (map-set charities (get charity donation-data)
            (merge charity-data {total-received: (+ (get total-received charity-data) u1)}))
        
        (ok true)
    )
)

(define-public (cancel-donation (donation-id uint))
    (let (
        (donation-data (unwrap! (map-get? donations donation-id) err-not-found))
    )
        (asserts! (or 
            (is-eq tx-sender (get restaurant donation-data))
            (is-eq tx-sender (get charity donation-data))
        ) err-unauthorized)
        (asserts! (not (is-eq (get status donation-data) "completed")) err-invalid-status)
        
        (map-set donations donation-id 
            (merge donation-data {status: "cancelled"}))
        (ok true)
    )
)

