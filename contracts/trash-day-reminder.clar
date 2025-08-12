;; Simple Trash Day Reminder Contract

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-day (err u102))

;; Data Variables
(define-data-var next-reminder-id uint u1)

;; Data Maps
(define-map reminders uint {
    owner: principal,
    collection-day: uint,
    bin-type: (string-ascii 20),
    address: (string-ascii 100),
    active: bool,
    created-at: uint
})

(define-map user-reminders principal (list 10 uint))

;; Public Functions
(define-public (create-reminder (collection-day uint) (bin-type (string-ascii 20)) (address (string-ascii 100)))
    (let ((reminder-id (var-get next-reminder-id)))
        (asserts! (and (>= collection-day u1) (<= collection-day u7)) err-invalid-day)
        (map-set reminders reminder-id {
            owner: tx-sender,
            collection-day: collection-day,
            bin-type: bin-type,
            address: address,
            active: true,
            created-at: stacks-block-height
        })
        (map-set user-reminders tx-sender
            (unwrap-panic (as-max-len?
                (append (default-to (list) (map-get? user-reminders tx-sender)) reminder-id)
                u10)))
        (var-set next-reminder-id (+ reminder-id u1))
        (ok reminder-id)))

(define-public (toggle-reminder (reminder-id uint))
    (let ((reminder (unwrap! (map-get? reminders reminder-id) err-not-found)))
        (asserts! (is-eq (get owner reminder) tx-sender) err-owner-only)
        (map-set reminders reminder-id
            (merge reminder { active: (not (get active reminder)) }))
        (ok true)))

(define-public (share-bin (reminder-id uint) (neighbor principal))
    (let ((reminder (unwrap! (map-get? reminders reminder-id) err-not-found)))
        (asserts! (is-eq (get owner reminder) tx-sender) err-owner-only)
        (create-reminder
            (get collection-day reminder)
            (get bin-type reminder)
            (get address reminder))))

;; Read-only Functions
(define-read-only (get-reminder (reminder-id uint))
    (map-get? reminders reminder-id))

(define-read-only (get-user-reminders (user principal))
    (map-get? user-reminders user))

(define-read-only (get-active-reminders (user principal))
    (filter is-active-reminder
        (map get-reminder-details
            (default-to (list) (map-get? user-reminders user)))))

;; Private Functions
(define-private (get-reminder-details (reminder-id uint))
    (match (map-get? reminders reminder-id)
        reminder (merge reminder { id: reminder-id })
        { id: u0, owner: tx-sender, collection-day: u0, bin-type: "", address: "", active: false, created-at: u0 }))

(define-private (is-active-reminder (reminder { id: uint, owner: principal, collection-day: uint, bin-type: (string-ascii 20), address: (string-ascii 100), active: bool, created-at: uint }))
    (get active reminder))
