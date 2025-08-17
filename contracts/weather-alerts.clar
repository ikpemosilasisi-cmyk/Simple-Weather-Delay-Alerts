;; Simple Weather Delay Alerts
;; School closing notification system with activity suggestions and coordination

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_ALERT (err u101))
(define-constant ERR_ALERT_NOT_FOUND (err u102))
(define-constant ERR_INVALID_ACTIVITY (err u103))

;; Alert types
(define-constant ALERT_CLOSED u1)
(define-constant ALERT_DELAYED u2)
(define-constant ALERT_EARLY_DISMISSAL u3)

;; Data maps
(define-map alerts
  { alert-id: uint }
  {
    alert-type: uint,
    message: (string-ascii 500),
    created-at: uint,
    active: bool,
    makeup-date: (optional uint)
  }
)

(define-map activities
  { activity-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 300),
    age-group: (string-ascii 20),
    duration-minutes: uint
  }
)

(define-map childcare-requests
  { request-id: uint }
  {
    parent: principal,
    children-count: uint,
    preferred-hours: uint,
    contact: (string-ascii 50),
    fulfilled: bool
  }
)

;; Data vars
(define-data-var next-alert-id uint u1)
(define-data-var next-activity-id uint u1)
(define-data-var next-request-id uint u1)
(define-data-var authorized-districts (list 10 principal) (list))

;; Authorization functions
(define-public (add-authorized-district (district principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set authorized-districts
      (unwrap! (as-max-len? (append (var-get authorized-districts) district) u10)
               ERR_INVALID_ALERT))
    (ok true)
  )
)

(define-private (is-authorized-district (district principal))
  (is-some (index-of (var-get authorized-districts) district))
)

;; Alert management
(define-public (create-alert (alert-type uint) (message (string-ascii 500)) (makeup-date (optional uint)))
  (let ((alert-id (var-get next-alert-id)))
    (asserts! (is-authorized-district tx-sender) ERR_UNAUTHORIZED)
    (asserts! (and (>= alert-type u1) (<= alert-type u3)) ERR_INVALID_ALERT)

    (map-set alerts
      { alert-id: alert-id }
      {
        alert-type: alert-type,
        message: message,
        created-at: stacks-block-height,
        active: true,
        makeup-date: makeup-date
      }
    )

    (var-set next-alert-id (+ alert-id u1))
    (ok alert-id)
  )
)

(define-public (deactivate-alert (alert-id uint))
  (let ((alert (unwrap! (map-get? alerts { alert-id: alert-id }) ERR_ALERT_NOT_FOUND)))
    (asserts! (is-authorized-district tx-sender) ERR_UNAUTHORIZED)

    (map-set alerts
      { alert-id: alert-id }
      (merge alert { active: false })
    )
    (ok true)
  )
)

;; Activity suggestions
(define-public (add-activity (title (string-ascii 100)) (description (string-ascii 300))
                           (age-group (string-ascii 20)) (duration-minutes uint))
  (let ((activity-id (var-get next-activity-id)))
    (asserts! (is-authorized-district tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> duration-minutes u0) ERR_INVALID_ACTIVITY)

    (map-set activities
      { activity-id: activity-id }
      {
        title: title,
        description: description,
        age-group: age-group,
        duration-minutes: duration-minutes
      }
    )

    (var-set next-activity-id (+ activity-id u1))
    (ok activity-id)
  )
)

;; Childcare coordination
(define-public (request-childcare (children-count uint) (preferred-hours uint) (contact (string-ascii 50)))
  (let ((request-id (var-get next-request-id)))
    (asserts! (and (> children-count u0) (> preferred-hours u0)) ERR_INVALID_ALERT)

    (map-set childcare-requests
      { request-id: request-id }
      {
        parent: tx-sender,
        children-count: children-count,
        preferred-hours: preferred-hours,
        contact: contact,
        fulfilled: false
      }
    )

    (var-set next-request-id (+ request-id u1))
    (ok request-id)
  )
)

(define-public (fulfill-childcare-request (request-id uint))
  (let ((request (unwrap! (map-get? childcare-requests { request-id: request-id }) ERR_ALERT_NOT_FOUND)))
    (asserts! (is-authorized-district tx-sender) ERR_UNAUTHORIZED)

    (map-set childcare-requests
      { request-id: request-id }
      (merge request { fulfilled: true })
    )
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-alert (alert-id uint))
  (map-get? alerts { alert-id: alert-id })
)

(define-read-only (get-active-alerts)
  (filter is-alert-active (map get-alert-by-index (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10)))
)

(define-read-only (get-activity (activity-id uint))
  (map-get? activities { activity-id: activity-id })
)

(define-read-only (get-childcare-request (request-id uint))
  (map-get? childcare-requests { request-id: request-id })
)

(define-read-only (get-pending-childcare-requests)
  (filter is-request-pending (map get-request-by-index (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10)))
)

;; Private helper functions
(define-private (get-alert-by-index (index uint))
  (map-get? alerts { alert-id: index })
)

(define-private (is-alert-active (alert-opt (optional { alert-type: uint, message: (string-ascii 500), created-at: uint, active: bool, makeup-date: (optional uint) })))
  (match alert-opt
    alert (get active alert)
    false
  )
)

(define-private (get-request-by-index (index uint))
  (map-get? childcare-requests { request-id: index })
)

(define-private (is-request-pending (request-opt (optional { parent: principal, children-count: uint, preferred-hours: uint, contact: (string-ascii 50), fulfilled: bool })))
  (match request-opt
    request (not (get fulfilled request))
    false
  )
)
