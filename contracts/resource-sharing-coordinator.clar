;; Library Resource Sharing Coordinator
;; Inter-library loan system for book and resource sharing

(define-constant ERR-UNAUTHORIZED (err u5000))
(define-constant ERR-NOT-FOUND (err u5001))
(define-constant ERR-INVALID-INPUT (err u5002))
(define-constant ERR-ALREADY-EXISTS (err u5003))
(define-constant ERR-NOT-AVAILABLE (err u5004))
(define-constant ERR-OVERDUE (err u5005))
(define-constant ERR-LOAN-ACTIVE (err u5006))

(define-constant CONTRACT-OWNER tx-sender)

(define-map libraries
    { library-id: uint }
    {
        name: (string-ascii 100),
        admin: principal,
        location: (string-ascii 100),
        total-resources: uint,
        total-loans: uint,
        active: bool
    }
)

(define-map resources
    { resource-id: uint }
    {
        library-id: uint,
        title: (string-ascii 200),
        author: (string-ascii 100),
        resource-type: (string-ascii 30),
        isbn: (string-ascii 20),
        quantity: uint,
        available: uint,
        active: bool
    }
)

(define-map loans
    { loan-id: uint }
    {
        resource-id: uint,
        borrowing-library-id: uint,
        lending-library-id: uint,
        quantity: uint,
        loan-date: uint,
        due-date: uint,
        return-date: uint,
        status: (string-ascii 20),
        delivery-tracking: (string-ascii 100)
    }
)

(define-map loan-requests
    { request-id: uint }
    {
        resource-id: uint,
        requesting-library-id: uint,
        quantity: uint,
        request-date: uint,
        status: (string-ascii 20),
        approved-by: (optional principal)
    }
)

(define-data-var library-counter uint u0)
(define-data-var resource-counter uint u0)
(define-data-var loan-counter uint u0)
(define-data-var request-counter uint u0)

(define-private (is-valid-resource-type (resource-type (string-ascii 30)))
    (or (is-eq resource-type "book")
        (or (is-eq resource-type "journal")
            (or (is-eq resource-type "dvd")
                (or (is-eq resource-type "magazine")
                    (is-eq resource-type "digital")
                )
            )
        )
    )
)

(define-public (register-library (name (string-ascii 100)) (location (string-ascii 100)))
    (let ((library-id (+ (var-get library-counter) u1)))
        (asserts! (> (len name) u0) ERR-INVALID-INPUT)
        (asserts! (> (len location) u0) ERR-INVALID-INPUT)
        
        (map-set libraries
            { library-id: library-id }
            {
                name: name,
                admin: tx-sender,
                location: location,
                total-resources: u0,
                total-loans: u0,
                active: true
            }
        )
        
        (var-set library-counter library-id)
        (ok library-id)
    )
)

(define-public (add-resource (library-id uint) (title (string-ascii 200)) (author (string-ascii 100)) (resource-type (string-ascii 30)) (isbn (string-ascii 20)) (quantity uint))
    (let (
        (resource-id (+ (var-get resource-counter) u1))
        (library-info (unwrap! (map-get? libraries { library-id: library-id }) ERR-NOT-FOUND))
    )
        (asserts! (is-eq tx-sender (get admin library-info)) ERR-UNAUTHORIZED)
        (asserts! (is-valid-resource-type resource-type) ERR-INVALID-INPUT)
        (asserts! (> quantity u0) ERR-INVALID-INPUT)
        
        (map-set resources
            { resource-id: resource-id }
            {
                library-id: library-id,
                title: title,
                author: author,
                resource-type: resource-type,
                isbn: isbn,
                quantity: quantity,
                available: quantity,
                active: true
            }
        )
        
        (map-set libraries
            { library-id: library-id }
            (merge library-info { total-resources: (+ (get total-resources library-info) u1) })
        )
        
        (var-set resource-counter resource-id)
        (ok resource-id)
    )
)

(define-public (request-loan (resource-id uint) (requesting-library-id uint) (quantity uint))
    (let (
        (request-id (+ (var-get request-counter) u1))
        (resource-info (unwrap! (map-get? resources { resource-id: resource-id }) ERR-NOT-FOUND))
        (requesting-library (unwrap! (map-get? libraries { library-id: requesting-library-id }) ERR-NOT-FOUND))
    )
        (asserts! (is-eq tx-sender (get admin requesting-library)) ERR-UNAUTHORIZED)
        (asserts! (get active resource-info) ERR-NOT-AVAILABLE)
        (asserts! (>= (get available resource-info) quantity) ERR-NOT-AVAILABLE)
        (asserts! (> quantity u0) ERR-INVALID-INPUT)
        
        (map-set loan-requests
            { request-id: request-id }
            {
                resource-id: resource-id,
                requesting-library-id: requesting-library-id,
                quantity: quantity,
                request-date: block-height,
                status: "pending",
                approved-by: none
            }
        )
        
        (var-set request-counter request-id)
        (ok request-id)
    )
)

(define-public (approve-loan-request (request-id uint) (delivery-tracking (string-ascii 100)))
    (let (
        (request-info (unwrap! (map-get? loan-requests { request-id: request-id }) ERR-NOT-FOUND))
        (resource-info (unwrap! (map-get? resources { resource-id: (get resource-id request-info) }) ERR-NOT-FOUND))
        (lending-library (unwrap! (map-get? libraries { library-id: (get library-id resource-info) }) ERR-NOT-FOUND))
        (loan-id (+ (var-get loan-counter) u1))
    )
        (asserts! (is-eq tx-sender (get admin lending-library)) ERR-UNAUTHORIZED)
        (asserts! (is-eq (get status request-info) "pending") ERR-INVALID-INPUT)
        (asserts! (>= (get available resource-info) (get quantity request-info)) ERR-NOT-AVAILABLE)
        
        ;; Create loan
        (map-set loans
            { loan-id: loan-id }
            {
                resource-id: (get resource-id request-info),
                borrowing-library-id: (get requesting-library-id request-info),
                lending-library-id: (get library-id resource-info),
                quantity: (get quantity request-info),
                loan-date: block-height,
                due-date: (+ block-height u4320),
                return-date: u0,
                status: "active",
                delivery-tracking: delivery-tracking
            }
        )
        
        ;; Update resource availability
        (map-set resources
            { resource-id: (get resource-id request-info) }
            (merge resource-info { available: (- (get available resource-info) (get quantity request-info)) })
        )
        
        ;; Update request status
        (map-set loan-requests
            { request-id: request-id }
            (merge request-info { status: "approved", approved-by: (some tx-sender) })
        )
        
        ;; Update library loan count
        (map-set libraries
            { library-id: (get library-id resource-info) }
            (merge lending-library { total-loans: (+ (get total-loans lending-library) u1) })
        )
        
        (var-set loan-counter loan-id)
        (ok loan-id)
    )
)

(define-public (return-resource (loan-id uint))
    (let (
        (loan-info (unwrap! (map-get? loans { loan-id: loan-id }) ERR-NOT-FOUND))
        (resource-info (unwrap! (map-get? resources { resource-id: (get resource-id loan-info) }) ERR-NOT-FOUND))
        (borrowing-library (unwrap! (map-get? libraries { library-id: (get borrowing-library-id loan-info) }) ERR-NOT-FOUND))
    )
        (asserts! (is-eq tx-sender (get admin borrowing-library)) ERR-UNAUTHORIZED)
        (asserts! (is-eq (get status loan-info) "active") ERR-INVALID-INPUT)
        
        ;; Update loan status
        (map-set loans
            { loan-id: loan-id }
            (merge loan-info { 
                status: "returned",
                return-date: block-height
            })
        )
        
        ;; Update resource availability
        (map-set resources
            { resource-id: (get resource-id loan-info) }
            (merge resource-info { available: (+ (get available resource-info) (get quantity loan-info)) })
        )
        
        (ok true)
    )
)

(define-read-only (get-library (library-id uint))
    (ok (map-get? libraries { library-id: library-id }))
)

(define-read-only (get-resource (resource-id uint))
    (ok (map-get? resources { resource-id: resource-id }))
)

(define-read-only (get-loan (loan-id uint))
    (ok (map-get? loans { loan-id: loan-id }))
)

(define-read-only (get-loan-request (request-id uint))
    (ok (map-get? loan-requests { request-id: request-id }))
)

(define-read-only (check-overdue (loan-id uint))
    (match (map-get? loans { loan-id: loan-id })
        loan-info
        (ok (and 
            (is-eq (get status loan-info) "active")
            (> block-height (get due-date loan-info))
        ))
        ERR-NOT-FOUND
    )
)

(define-read-only (get-counters)
    (ok {
        libraries: (var-get library-counter),
        resources: (var-get resource-counter),
        loans: (var-get loan-counter),
        requests: (var-get request-counter)
    })
)

(define-public (update-delivery-tracking (loan-id uint) (new-tracking (string-ascii 100)))
    (let (
        (loan-info (unwrap! (map-get? loans { loan-id: loan-id }) ERR-NOT-FOUND))
        (lending-library (unwrap! (map-get? libraries { library-id: (get lending-library-id loan-info) }) ERR-NOT-FOUND))
    )
        (asserts! (is-eq tx-sender (get admin lending-library)) ERR-UNAUTHORIZED)
        
        (map-set loans
            { loan-id: loan-id }
            (merge loan-info { delivery-tracking: new-tracking })
        )
        
        (ok true)
    )
)

(define-public (cancel-loan-request (request-id uint))
    (let (
        (request-info (unwrap! (map-get? loan-requests { request-id: request-id }) ERR-NOT-FOUND))
        (requesting-library (unwrap! (map-get? libraries { library-id: (get requesting-library-id request-info) }) ERR-NOT-FOUND))
    )
        (asserts! (is-eq tx-sender (get admin requesting-library)) ERR-UNAUTHORIZED)
        (asserts! (is-eq (get status request-info) "pending") ERR-INVALID-INPUT)
        
        (map-set loan-requests
            { request-id: request-id }
            (merge request-info { status: "cancelled" })
        )
        
        (ok true)
    )
)
