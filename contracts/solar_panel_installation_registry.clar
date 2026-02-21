;; title: solar_panel_installation_registry
;; version: 1.0.0
;; summary: Smart contract for Solar Panel Installation Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var total-installations uint u0)
(define-data-var registry-active bool true)

(define-map installations
  { installation-id: uint }
  {
    owner: principal,
    address: (string-ascii 256),
    panel-count: uint,
    capacity-kw: uint,
    created-at: uint,
    status: (string-ascii 20),
    installer: principal
  }
)

(define-map owner-installations
  { owner: principal, index: uint }
  { installation-id: uint }
)

(define-map installer-ratings
  { installer: principal }
  { total-jobs: uint, avg-rating: uint }
)

(define-read-only (get-installation (installation-id uint))
  (ok (map-get? installations { installation-id: installation-id }))
)

(define-read-only (get-installer-stats (installer principal))
  (ok (map-get? installer-ratings { installer: installer }))
)

(define-read-only (get-total-installations)
  (ok (var-get total-installations))
)

(define-public (register-installation
  (owner principal)
  (address (string-ascii 256))
  (panel-count uint)
  (capacity-kw uint)
  (installer principal)
)
  (let (
    (new-id (+ (var-get total-installations) u1))
  )
    (if (not (var-get registry-active))
      (err ERR-UNAUTHORIZED)
      (if (or (is-eq panel-count u0) (is-eq capacity-kw u0))
        (err ERR-INVALID-INPUT)
        (begin
          (map-set installations
            { installation-id: new-id }
            {
              owner: owner,
              address: address,
              panel-count: panel-count,
              capacity-kw: capacity-kw,
              created-at: burn-block-height,
              status: "active",
              installer: installer
            }
          )
          (var-set total-installations new-id)
          (ok new-id)
        )
      )
    )
  )
)

(define-public (update-installation-status
  (installation-id uint)
  (new-status (string-ascii 20))
)
  (let (
    (installation (map-get? installations { installation-id: installation-id }))
  )
    (if (is-none installation)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender (get owner (unwrap! installation (err ERR-NOT-FOUND)))))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set installations
            { installation-id: installation-id }
            (merge (unwrap! installation (err ERR-NOT-FOUND)) { status: new-status })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (rate-installer
  (installer principal)
  (rating uint)
)
  (if (or (< rating u1) (> rating u5))
    (err ERR-INVALID-INPUT)
    (let (
      (current (map-get? installer-ratings { installer: installer }))
    )
      (if (is-none current)
        (begin
          (map-set installer-ratings
            { installer: installer }
            { total-jobs: u1, avg-rating: rating }
          )
          (ok true)
        )
        (let (
          (stats (unwrap! current (err ERR-NOT-FOUND)))
          (new-total (+ (get total-jobs stats) u1))
          (new-avg (/ (+ (get avg-rating stats) rating) u2))
        )
          (map-set installer-ratings
            { installer: installer }
            { total-jobs: new-total, avg-rating: new-avg }
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (deactivate-registry)
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    (err ERR-UNAUTHORIZED)
    (begin
      (var-set registry-active false)
      (ok true)
    )
  )
)
