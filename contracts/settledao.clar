;; SettleDAO - Blockchain Refuge Settlement Program (single-contract)
;; Verified housing allocation with transparent state and simple governance.
;; Requirements:
;; - One .clar file, no cross-contract calls or traits
;; - Clean, simple implementation, >=200 LOC

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants and error codes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-constant ERR_UNAUTHORIZED u100)
(define-constant ERR_NOT_FOUND u101)
(define-constant ERR_ALREADY_EXISTS u102)
(define-constant ERR_INVALID_INPUT u103)
(define-constant ERR_NOT_VERIFIED u104)
(define-constant ERR_PAUSED u105)
(define-constant ERR_UNIT_INACTIVE u106)
(define-constant ERR_NO_CAPACITY u107)
(define-constant ERR_BAD_STATUS u108)
(define-constant ERR_OCCUPANCY_UNDERFLOW u109)
(define-constant ERR_CAPACITY_TOO_LOW u110)

;; allocation status codes
(define-constant STATUS_PENDING u0)
(define-constant STATUS_ACCEPTED u1)
(define-constant STATUS_CANCELLED u2)
(define-constant STATUS_RELEASED u3)

;; size limits
(define-constant MAX_META_LEN u200)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data variables
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Optional admin; must be initialized once via (init-admin)
(define-data-var admin (optional principal) none)

;; Global pause switch for allocations
(define-data-var paused bool false)

;; Auto-incrementing ids (start at u1)
(define-data-var next-refugee-id uint u1)
(define-data-var next-unit-id uint u1)
(define-data-var next-allocation-id uint u1)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data maps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Verifiers registry: principal => bool (true when active)
(define-map verifiers { who: principal } { active: bool })

;; Refugees: id => fields
(define-map refugees
  { id: uint }
  {
    owner: principal,            ;; the principal representing the refugee or custodian
    household: uint,             ;; household size
    verified: bool,              ;; set by verifiers
    meta: (string-utf8 200),     ;; metadata blob (free-form)
    created-by: principal,       ;; who registered
    created-at: uint             ;; block height snapshot
  }
)

;; Index: principal => refugee-id (enforces at most one per principal)
(define-map refugees-by-owner { who: principal } { id: uint })

;; Housing units: id => fields
(define-map units
  { id: uint }
  {
    owner: principal,            ;; registrar / unit owner
    capacity: uint,              ;; total capacity
    occupied: uint,              ;; accepted allocations count
    active: bool,                ;; can be deactivated
    meta: (string-utf8 200),     ;; metadata
    created-by: principal,
    created-at: uint
  }
)

;; Allocations: id => fields
(define-map allocations
  { id: uint }
  {
    refugee-id: uint,
    unit-id: uint,
    status: uint,                ;; STATUS_*
    created-by: principal,
    created-at: uint,
    accepted-by: (optional principal),
    accepted-at: (optional uint)
  }
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Utility helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (is-admin (who principal))
  (match (var-get admin)
    a (is-eq a who)
    false
  )
)

(define-read-only (is-verifier (who principal))
  (match (map-get? verifiers { who: who })
    ver
      (get active ver)
    false
  )
)

(define-private (ensure-admin (who principal))
  (match (var-get admin)
    a (if (is-eq a who) (ok true) (err ERR_UNAUTHORIZED))
    (err ERR_UNAUTHORIZED)
  )
)

(define-private (ensure-verifier (who principal))
  (if (is-verifier who)
      (ok true)
      (err ERR_UNAUTHORIZED)
  )
)

(define-private (ensure-not-paused)
  (if (var-get paused)
      (err ERR_PAUSED)
      (ok true)
  )
)

(define-private (u+1 (n uint)) (+ n u1))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Admin functions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (init-admin)
  (match (var-get admin)
    a (err ERR_ALREADY_EXISTS)
    (begin (var-set admin (some tx-sender)) (ok tx-sender))
  )
)

(define-public (set-paused (flag bool))
  (match (ensure-admin tx-sender)
    okv (begin (var-set paused flag) (ok flag))
    errv (err errv)
  )
)

(define-public (add-verifier (who principal))
  (match (ensure-admin tx-sender)
    okv (begin (map-set verifiers { who: who } { active: true }) (ok who))
    errv (err errv)
  )
)

(define-public (remove-verifier (who principal))
  (match (ensure-admin tx-sender)
    okv (begin (map-set verifiers { who: who } { active: false }) (ok who))
    errv (err errv)
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Refugee registry
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (register-refugee (household uint) (meta (string-utf8 200)))
  (if (or (<= household u0) (> (len meta) MAX_META_LEN))
      (err ERR_INVALID_INPUT)
      (if (is-some (map-get? refugees-by-owner { who: tx-sender }))
          (err ERR_ALREADY_EXISTS)
          (let ((rid (var-get next-refugee-id)))
            (map-set refugees { id: rid }
              {
                owner: tx-sender,
                household: household,
                verified: false,
                meta: meta,
                created-by: tx-sender,
                created-at: u0
              }
            )
            (map-set refugees-by-owner { who: tx-sender } { id: rid })
            (var-set next-refugee-id (u+1 rid))
            (ok rid)
          )
      )
  )
)

(define-public (update-refugee-meta (rid uint) (meta (string-utf8 200)))
  (let ((r (map-get? refugees { id: rid })))
    (if (not (is-some r))
        (err ERR_NOT_FOUND)
        (let ((rec (unwrap! r (err ERR_NOT_FOUND))))
          (if (not (is-eq (get owner rec) tx-sender))
              (err ERR_UNAUTHORIZED)
              (if (> (len meta) MAX_META_LEN)
                  (err ERR_INVALID_INPUT)
                  (begin
                    (map-set refugees { id: rid }
                      {
                        owner: (get owner rec),
                        household: (get household rec),
                        verified: (get verified rec),
                        meta: meta,
                        created-by: (get created-by rec),
                        created-at: (get created-at rec)
                      }
                    )
                    (ok true)
                  )
              )
          )
        )
    )
  )
)

(define-public (verify-refugee (rid uint) (flag bool))
  (match (ensure-verifier tx-sender)
    okv
      (let ((r (map-get? refugees { id: rid })))
        (if (not (is-some r))
            (err ERR_NOT_FOUND)
            (let ((rec (unwrap! r (err ERR_NOT_FOUND))))
              (map-set refugees { id: rid }
                {
                  owner: (get owner rec),
                  household: (get household rec),
                  verified: flag,
                  meta: (get meta rec),
                  created-by: (get created-by rec),
                  created-at: (get created-at rec)
                }
              )
              (ok flag)
            )
        )
      )
    errv (err errv)
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Housing units
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (add-unit (capacity uint) (meta (string-utf8 200)))
  (if (or (<= capacity u0) (> (len meta) MAX_META_LEN))
      (err ERR_INVALID_INPUT)
      (let ((uid (var-get next-unit-id)))
        (map-set units { id: uid }
          {
            owner: tx-sender,
            capacity: capacity,
            occupied: u0,
            active: true,
            meta: meta,
            created-by: tx-sender,
            created-at: u0
          }
        )
        (var-set next-unit-id (u+1 uid))
        (ok uid)
      )
  )
)

(define-public (deactivate-unit (uid uint))
  (let ((u (map-get? units { id: uid })))
    (if (not (is-some u))
        (err ERR_NOT_FOUND)
        (let ((rec (unwrap! u (err ERR_NOT_FOUND))))
          (if (and (not (is-eq (get owner rec) tx-sender)) (not (is-admin tx-sender)))
              (err ERR_UNAUTHORIZED)
              (if (> (get occupied rec) u0)
                  (err ERR_INVALID_INPUT)
                  (begin
                    (map-set units { id: uid }
                      {
                        owner: (get owner rec),
                        capacity: (get capacity rec),
                        occupied: (get occupied rec),
                        active: false,
                        meta: (get meta rec),
                        created-by: (get created-by rec),
                        created-at: (get created-at rec)
                      }
                    )
                    (ok true)
                  )
              )
          )
        )
    )
  )
)

(define-public (update-unit-capacity (uid uint) (new-cap uint))
  (let ((u (map-get? units { id: uid })))
    (if (or (not (is-some u)) (<= new-cap u0))
        (err ERR_INVALID_INPUT)
        (let ((rec (unwrap! u (err ERR_NOT_FOUND))))
          (if (and (not (is-eq (get owner rec) tx-sender)) (not (is-admin tx-sender)))
              (err ERR_UNAUTHORIZED)
              (if (< new-cap (get occupied rec))
                  (err ERR_CAPACITY_TOO_LOW)
                  (begin
                    (map-set units { id: uid }
                      {
                        owner: (get owner rec),
                        capacity: new-cap,
                        occupied: (get occupied rec),
                        active: (get active rec),
                        meta: (get meta rec),
                        created-by: (get created-by rec),
                        created-at: (get created-at rec)
                      }
                    )
                    (ok new-cap)
                  )
              )
          )
        )
    )
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Allocation workflow
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (allocate (rid uint) (uid uint))
  (if (is-eq (var-get paused) true)
      (err ERR_PAUSED)
      (let ((ropt (map-get? refugees { id: rid })))
        (if (not (is-some ropt))
            (err ERR_NOT_FOUND)
            (let ((ru (unwrap! ropt (err ERR_NOT_FOUND))))
              (if (not (get verified ru))
                  (err ERR_NOT_VERIFIED)
                  (let ((uopt (map-get? units { id: uid })))
                    (if (not (is-some uopt))
                        (err ERR_NOT_FOUND)
                        (let ((u (unwrap! uopt (err ERR_NOT_FOUND))))
                          (if (not (get active u))
                              (err ERR_UNIT_INACTIVE)
                              (let ((aid (var-get next-allocation-id)))
                                (map-set allocations { id: aid }
                                  {
                                    refugee-id: rid,
                                    unit-id: uid,
                                    status: STATUS_PENDING,
                                    created-by: tx-sender,
                                    created-at: u0,
                                    accepted-by: none,
                                    accepted-at: none
                                  }
                                )
                                (var-set next-allocation-id (u+1 aid))
                                (ok aid)
                              )
                          )
                        )
                    )
                  )
              )
            )
      )
  )
)
)

(define-public (cancel-allocation (aid uint))
  (let ((aopt (map-get? allocations { id: aid })))
    (if (not (is-some aopt))
        (err ERR_NOT_FOUND)
        (let ((a (unwrap! aopt (err ERR_NOT_FOUND))))
          (if (not (is-eq (get status a) STATUS_PENDING))
              (err ERR_BAD_STATUS)
              (let ((creator (get created-by a)))
                (if (and (not (is-eq creator tx-sender)) (not (is-admin tx-sender)))
                    (err ERR_UNAUTHORIZED)
                    (begin
                      (map-set allocations { id: aid }
                        {
                          refugee-id: (get refugee-id a),
                          unit-id: (get unit-id a),
                          status: STATUS_CANCELLED,
                          created-by: creator,
                          created-at: (get created-at a),
                          accepted-by: none,
                          accepted-at: none
                        }
                      )
                      (ok true)
                    )
                )
              )
          )
        )
    )
  )
)

(define-public (accept-allocation (aid uint))
  (let ((aopt (map-get? allocations { id: aid })))
    (if (not (is-some aopt))
        (err ERR_NOT_FOUND)
        (let ((a (unwrap! aopt (err ERR_NOT_FOUND))))
          (if (not (is-eq (get status a) STATUS_PENDING))
              (err ERR_BAD_STATUS)
              (let ((rid (get refugee-id a)) (uid (get unit-id a)))
                (let ((ropt (map-get? refugees { id: rid })))
                  (if (not (is-some ropt))
                      (err ERR_NOT_FOUND)
                      (let ((r (unwrap! ropt (err ERR_NOT_FOUND))))
                        (if (not (is-eq (get owner r) tx-sender))
                            (err ERR_UNAUTHORIZED)
                            (let ((uopt (map-get? units { id: uid })))
                              (if (not (is-some uopt))
                                  (err ERR_NOT_FOUND)
                                  (let ((u (unwrap! uopt (err ERR_NOT_FOUND))))
                                    (if (or (not (get active u)) (>= (get occupied u) (get capacity u)))
                                        (err ERR_NO_CAPACITY)
                                        (begin
                                          (map-set units { id: uid }
                                            {
                                              owner: (get owner u),
                                              capacity: (get capacity u),
                                              occupied: (+ (get occupied u) u1),
                                              active: (get active u),
                                              meta: (get meta u),
                                              created-by: (get created-by u),
                                              created-at: (get created-at u)
                                            }
                                          )
                                          (map-set allocations { id: aid }
                                            {
                                              refugee-id: rid,
                                              unit-id: uid,
                                              status: STATUS_ACCEPTED,
                                              created-by: (get created-by a),
                                              created-at: (get created-at a),
                                              accepted-by: (some tx-sender),
                                              accepted-at: (some u0)
                                            }
                                          )
                                          (ok true)
                                        )
                                    )
                                  )
                              )
                            )
                        )
                      )
                  )
                )
              )
          )
        )
    )
  )
)

(define-public (release-allocation (aid uint))
  (let ((aopt (map-get? allocations { id: aid })))
    (if (not (is-some aopt))
        (err ERR_NOT_FOUND)
        (let ((a (unwrap! aopt (err ERR_NOT_FOUND))))
          (if (not (is-eq (get status a) STATUS_ACCEPTED))
              (err ERR_BAD_STATUS)
              (let ((rid (get refugee-id a)) (uid (get unit-id a)))
                (let ((r (unwrap! (map-get? refugees { id: rid }) (err ERR_NOT_FOUND))))
                  (if (and (not (is-eq (get owner r) tx-sender)) (not (is-admin tx-sender)))
                      (err ERR_UNAUTHORIZED)
                      (let ((u (unwrap! (map-get? units { id: uid }) (err ERR_NOT_FOUND))))
                        (if (<= (get occupied u) u0)
                            (err ERR_OCCUPANCY_UNDERFLOW)
                            (begin
                              (map-set units { id: uid }
                                {
                                  owner: (get owner u),
                                  capacity: (get capacity u),
                                  occupied: (- (get occupied u) u1),
                                  active: (get active u),
                                  meta: (get meta u),
                                  created-by: (get created-by u),
                                  created-at: (get created-at u)
                                }
                              )
                              (map-set allocations { id: aid }
                                {
                                  refugee-id: rid,
                                  unit-id: uid,
                                  status: STATUS_RELEASED,
                                  created-by: (get created-by a),
                                  created-at: (get created-at a),
                                  accepted-by: (get accepted-by a),
                                  accepted-at: (get accepted-at a)
                                }
                              )
                              (ok true)
                            )
                        )
                      )
                  )
                )
              )
          )
        )
    )
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Read-only views
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (get-paused) (var-get paused))
(define-read-only (get-next-ids) { refugees: (var-get next-refugee-id), units: (var-get next-unit-id), allocations: (var-get next-allocation-id) })
(define-read-only (get-contract-admin) (var-get admin))

(define-read-only (get-refugee (rid uint)) (map-get? refugees { id: rid }))
(define-read-only (get-refugee-id-by-owner (who principal)) (map-get? refugees-by-owner { who: who }))

(define-read-only (get-unit (uid uint)) (map-get? units { id: uid }))

(define-read-only (get-allocation (aid uint)) (map-get? allocations { id: aid }))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Convenience predicates
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (refugee-verified (rid uint))
  (match (map-get? refugees { id: rid }) r (get verified r) false)
)

(define-read-only (unit-has-capacity (uid uint))
  (match (map-get? units { id: uid })
    u (< (get occupied u) (get capacity u))
    false
  )
)

(define-read-only (allocation-status (aid uint))
  (match (map-get? allocations { id: aid }) a (get status a) u999)
)
