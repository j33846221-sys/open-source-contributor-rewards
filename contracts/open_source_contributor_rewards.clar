;; title: open_source_contributor_rewards
;; version: 1.0.0
;; summary: Smart contract for Open Source Contributor Rewards

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INSUFFICIENT-BALANCE u402)
(define-constant ERR-INVALID-AMOUNT u403)
(define-constant ERR-ALREADY-CLAIMED u405)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-rewards uint u0)
(define-data-var reward-pool uint u1000000)

(define-map contributors
  { contributor: principal }
  { total-earned: uint, contributions-count: uint, last-reward-height: uint }
)

(define-map reward-claims
  { contributor: principal, claim-id: uint }
  { amount: uint, claimed-at: uint, project: (string-ascii 64) }
)

(define-map project-budgets
  { project-name: (string-ascii 64) }
  { allocated: uint, spent: uint, owner: principal }
)

(define-map claim-counter
  { contributor: principal }
  { count: uint }
)

(define-public (register-project
  (project-name (string-ascii 64))
  (budget uint)
)
  (let ((caller tx-sender))
    (if (> budget u0)
      (begin
        (map-set project-budgets
          { project-name: project-name }
          { allocated: budget, spent: u0, owner: caller }
        )
        (ok true)
      )
      (err ERR-INVALID-AMOUNT)
    )
  )
)

(define-public (submit-contribution
  (contributor principal)
  (project-name (string-ascii 64))
  (reward-amount uint)
)
  (let (
    (caller tx-sender)
    (project (map-get? project-budgets { project-name: project-name }))
  )
    (if (is-some project)
      (let ((proj-data (unwrap! project (err ERR-NOT-FOUND))))
        (if (and
          (is-eq caller (get owner proj-data))
          (<= (+ (get spent proj-data) reward-amount) (get allocated proj-data))
          (> reward-amount u0)
        )
          (begin
            (map-set project-budgets
              { project-name: project-name }
              { allocated: (get allocated proj-data), spent: (+ (get spent proj-data) reward-amount), owner: caller }
            )
            (let ((existing (map-get? contributors { contributor: contributor })))
              (map-set contributors
                { contributor: contributor }
                { total-earned: (+ (if (is-some existing) (get total-earned (unwrap! existing (err ERR-NOT-FOUND))) u0) reward-amount), contributions-count: (+ (if (is-some existing) (get contributions-count (unwrap! existing (err ERR-NOT-FOUND))) u0) u1), last-reward-height: burn-block-height }
              )
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (claim-reward
  (project-name (string-ascii 64))
  (amount uint)
)
  (let ((caller tx-sender))
    (if (<= amount (var-get reward-pool))
      (begin
        (var-set reward-pool (- (var-get reward-pool) amount))
        (var-set total-rewards (+ (var-get total-rewards) amount))
        (let ((claim-count (get count (map-get? claim-counter { contributor: caller }))))
          (map-set reward-claims
            { contributor: caller, claim-id: (if (is-some claim-count) (unwrap! claim-count (err ERR-NOT-FOUND)) u0) }
            { amount: amount, claimed-at: burn-block-height, project: project-name }
          )
          (map-set claim-counter
            { contributor: caller }
            { count: (+ (if (is-some claim-count) (unwrap! claim-count (err ERR-NOT-FOUND)) u0) u1) }
          )
        )
        (ok true)
      )
      (err ERR-INSUFFICIENT-BALANCE)
    )
  )
)

(define-read-only (get-contributor-stats
  (contributor principal)
)
  (let ((contributor-data (map-get? contributors { contributor: contributor })))
    (if (is-some contributor-data)
      (ok (unwrap! contributor-data (err ERR-NOT-FOUND)))
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-project-status
  (project-name (string-ascii 64))
)
  (let ((project (map-get? project-budgets { project-name: project-name })))
    (if (is-some project)
      (let ((proj-data (unwrap! project (err ERR-NOT-FOUND))))
        (ok { allocated: (get allocated proj-data), spent: (get spent proj-data), remaining: (- (get allocated proj-data) (get spent proj-data)) })
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-pool-balance)
  (ok (var-get reward-pool))
)
