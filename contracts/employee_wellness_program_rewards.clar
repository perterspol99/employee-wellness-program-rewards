;; title: employee_wellness_program_rewards
;; version: 1.0.0
;; summary: Smart contract for Employee Wellness Program Rewards

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-CLAIMED u409)
(define-constant ERR-INSUFFICIENT-BALANCE u400)
(define-constant ERR-INVALID-ACTIVITY u422)

(define-constant POINTS-PER-STEP u1)
(define-constant POINTS-PER-MEDITATION u5)
(define-constant POINTS-PER-WORKOUT u10)
(define-constant REWARD-THRESHOLD u100)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-rewards-issued uint u0)

(define-map employee-profiles
  { employee-id: principal }
  { 
    name: (string-ascii 100),
    wellness-points: uint,
    total-rewards-claimed: uint,
    last-activity-block: uint
  }
)

(define-map activity-log
  { employee-id: principal, activity-type: (string-ascii 20) }
  { 
    count: uint,
    last-recorded: uint
  }
)

(define-map reward-claims
  { employee-id: principal, claim-block: uint }
  { amount: uint, claimed-at: uint }
)

(define-read-only (get-employee-profile (employee-id principal))
  (map-get? employee-profiles { employee-id: employee-id })
)

(define-read-only (get-activity-count (employee-id principal) (activity-type (string-ascii 20)))
  (match (map-get? activity-log { employee-id: employee-id, activity-type: activity-type })
    activity (ok (get count activity))
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-employee-points (employee-id principal))
  (match (map-get? employee-profiles { employee-id: employee-id })
    profile (ok (get wellness-points profile))
    (err ERR-NOT-FOUND)
  )
)

(define-public (register-employee (employee-id principal) (name (string-ascii 100)))
  (if (is-eq (var-get contract-owner) tx-sender)
    (begin
      (map-set employee-profiles
        { employee-id: employee-id }
        { 
          name: name,
          wellness-points: u0,
          total-rewards-claimed: u0,
          last-activity-block: burn-block-height
        }
      )
      (ok true)
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-public (log-activity (activity-type (string-ascii 20)) (amount uint))
  (let (
    (employee-id tx-sender)
    (points-earned (if (is-eq activity-type "steps") (* amount POINTS-PER-STEP) 
                   (if (is-eq activity-type "meditation") (* amount POINTS-PER-MEDITATION)
                   (if (is-eq activity-type "workout") (* amount POINTS-PER-WORKOUT)
                   u0))))
  )
    (if (is-eq points-earned u0)
      (err ERR-INVALID-ACTIVITY)
      (match (map-get? employee-profiles { employee-id: employee-id })
        profile (begin
          (map-set activity-log
            { employee-id: employee-id, activity-type: activity-type }
            { count: (+ (default-to u0 (get count (map-get? activity-log { employee-id: employee-id, activity-type: activity-type }))) amount), last-recorded: burn-block-height }
          )
          (map-set employee-profiles
            { employee-id: employee-id }
            (merge profile { wellness-points: (+ (get wellness-points profile) points-earned), last-activity-block: burn-block-height })
          )
          (ok points-earned)
        )
        (err ERR-NOT-FOUND)
      )
    )
  )
)

(define-public (claim-reward)
  (let (
    (employee-id tx-sender)
  )
    (match (map-get? employee-profiles { employee-id: employee-id })
      profile (if (>= (get wellness-points profile) REWARD-THRESHOLD)
        (let (
          (reward-amount (/ (get wellness-points profile) REWARD-THRESHOLD))
        )
          (map-set employee-profiles
            { employee-id: employee-id }
            (merge profile { 
              wellness-points: (mod (get wellness-points profile) REWARD-THRESHOLD),
              total-rewards-claimed: (+ (get total-rewards-claimed profile) reward-amount)
            })
          )
          (map-set reward-claims
            { employee-id: employee-id, claim-block: burn-block-height }
            { amount: reward-amount, claimed-at: burn-block-height }
          )
          (var-set total-rewards-issued (+ (var-get total-rewards-issued) reward-amount))
          (ok reward-amount)
        )
        (err ERR-INSUFFICIENT-BALANCE)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (reset-employee-points (employee-id principal))
  (if (is-eq (var-get contract-owner) tx-sender)
    (match (map-get? employee-profiles { employee-id: employee-id })
      profile (begin
        (map-set employee-profiles
          { employee-id: employee-id }
          (merge profile { wellness-points: u0 })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
    (err ERR-UNAUTHORIZED)
  )
)
