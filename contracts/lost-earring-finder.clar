(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))

(define-data-var next-item-id uint u1)

(define-map lost-items
  { item-id: uint }
  {
    owner: principal,
    item-type: (string-ascii 50),
    description: (string-ascii 500),
    last-seen-location: (string-ascii 200),
    date-lost: uint,
    reward-amount: uint,
    status: (string-ascii 20),
    finder: (optional principal)
  }
)

(define-map user-items
  { owner: principal, item-id: uint }
  { active: bool }
)

(define-public (register-lost-item
  (item-type (string-ascii 50))
  (description (string-ascii 500))
  (location (string-ascii 200))
  (reward uint))
  (let ((item-id (var-get next-item-id)))
    (map-set lost-items
      { item-id: item-id }
      {
        owner: tx-sender,
        item-type: item-type,
        description: description,
        last-seen-location: location,
        date-lost: stacks-block-height,
        reward-amount: reward,
        status: "lost",
        finder: none
      })
    (map-set user-items
      { owner: tx-sender, item-id: item-id }
      { active: true })
    (var-set next-item-id (+ item-id u1))
    (ok item-id)))

(define-public (report-found-item (item-id uint) (finder-location (string-ascii 200)))
  (match (map-get? lost-items { item-id: item-id })
    item-data
    (if (is-eq (get status item-data) "lost")
      (begin
        (map-set lost-items
          { item-id: item-id }
          (merge item-data {
            status: "found-pending",
            finder: (some tx-sender)
          }))
        (ok true))
      (err u104))
    err-not-found))

(define-public (confirm-recovery (item-id uint))
  (match (map-get? lost-items { item-id: item-id })
    item-data
    (if (is-eq tx-sender (get owner item-data))
      (begin
        (map-set lost-items
          { item-id: item-id }
          (merge item-data { status: "recovered" }))
        (map-set user-items
          { owner: (get owner item-data), item-id: item-id }
          { active: false })
        (ok true))
      err-unauthorized)
    err-not-found))

(define-read-only (get-item-details (item-id uint))
  (map-get? lost-items { item-id: item-id }))

(define-read-only (get-user-items (owner principal))
  (filter get-active-items
    (map get-item-id-from-range (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10))))

(define-private (get-item-id-from-range (id uint))
  (match (map-get? lost-items { item-id: id })
    item-data (some { item-id: id, data: item-data })
    none))

(define-private (get-active-items (item-entry (optional { item-id: uint, data: { owner: principal, item-type: (string-ascii 50), description: (string-ascii 500), last-seen-location: (string-ascii 200), date-lost: uint, reward-amount: uint, status: (string-ascii 20), finder: (optional principal) } })))
  (match item-entry
    entry (is-eq (get status (get data entry)) "lost")
    false))

;; location-tracker.clar
;; Location Tracking and Proximity Matching

(define-constant err-invalid-location (err u200))

(define-map location-reports
  { item-id: uint, report-id: uint }
  {
    reporter: principal,
    location: (string-ascii 200),
    timestamp: uint,
    confidence: uint
  }
)

(define-map item-report-count
  { item-id: uint }
  { count: uint }
)

(define-public (report-item-location
  (item-id uint)
  (location (string-ascii 200))
  (confidence uint))
  (let ((report-count (default-to u0 (get count (map-get? item-report-count { item-id: item-id })))))
    (map-set location-reports
      { item-id: item-id, report-id: report-count }
      {
        reporter: tx-sender,
        location: location,
        timestamp: stacks-block-height,
        confidence: confidence
      })
    (map-set item-report-count
      { item-id: item-id }
      { count: (+ report-count u1) })
    (ok report-count)))

(define-read-only (get-location-reports (item-id uint))
  (let ((count (default-to u0 (get count (map-get? item-report-count { item-id: item-id })))))
    (map get-report-by-id (list u0 u1 u2 u3 u4))))

(define-private (get-report-by-id (report-id uint))
  (map-get? location-reports { item-id: u1, report-id: report-id }))

(define-read-only (get-recent-reports-in-area (location-filter (string-ascii 200)))
  (filter match-location-filter
    (unwrap-panic (as-max-len?
      (fold concat-reports (list u1 u2 u3 u4 u5) (list))
      u25))))

(define-private (concat-reports (item-id uint) (acc (list 25 (optional { reporter: principal, location: (string-ascii 200), timestamp: uint, confidence: uint }))))
  (unwrap-panic (as-max-len? (concat acc (get-location-reports item-id)) u25)))

(define-private (match-location-filter (report-opt (optional { reporter: principal, location: (string-ascii 200), timestamp: uint, confidence: uint })))
  (match report-opt
    report (> (get timestamp report) (- stacks-block-height u144))
    false))
