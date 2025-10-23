;; scientific-grant-distributor
;; Community-funded research with democratic voting and milestone-based distribution

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u400))
(define-constant err-not-found (err u401))
(define-constant err-unauthorized (err u402))
(define-constant err-invalid-amount (err u403))
(define-constant err-already-voted (err u404))
(define-constant err-voting-closed (err u405))
(define-constant err-insufficient-funds (err u406))
(define-constant err-milestone-incomplete (err u407))

;; Grant status
(define-constant status-proposed u1)
(define-constant status-voting u2)
(define-constant status-approved u3)
(define-constant status-active u4)
(define-constant status-completed u5)
(define-constant status-rejected u6)

;; Data Variables
(define-data-var grant-nonce uint u0)
(define-data-var milestone-nonce uint u0)
(define-data-var min-quorum uint u100) ;; Minimum votes for approval

;; Data Maps
(define-map grants
  { grant-id: uint }
  { researcher: principal, title: (string-ascii 100), description: (string-ascii 500), 
    total-requested: uint, total-raised: uint, votes-for: uint, votes-against: uint,
    status: uint, created-at: uint, voting-ends: uint }
)

(define-map contributions
  { grant-id: uint, contributor: principal }
  { amount: uint, contributed-at: uint }
)

(define-map votes
  { grant-id: uint, voter: principal }
  { vote: bool, voted-at: uint }
)

(define-map milestones
  { grant-id: uint, milestone-id: uint }
  { description: (string-ascii 200), amount: uint, completed: bool, 
    verified: bool, completed-at: (optional uint) }
)

(define-map milestone-count
  { grant-id: uint }
  { count: uint }
)

(define-map grant-outcomes
  { grant-id: uint }
  { results: (string-ascii 500), published-at: uint, impact-score: uint }
)

;; Private Functions
(define-private (calculate-total-votes (grant-id uint))
  (let ((grant (unwrap! (map-get? grants { grant-id: grant-id }) u0)))
    (+ (get votes-for grant) (get votes-against grant))
  )
)

;; Public Functions

;; Propose new research grant
(define-public (propose-grant 
    (title (string-ascii 100))
    (description (string-ascii 500))
    (total-requested uint)
    (voting-duration uint))
  (let ((grant-id (+ (var-get grant-nonce) u1)))
    (begin
      (asserts! (> total-requested u0) err-invalid-amount)
      (asserts! (> voting-duration u0) err-invalid-amount)
      (map-set grants { grant-id: grant-id }
        { researcher: tx-sender, title: title, description: description,
          total-requested: total-requested, total-raised: u0, votes-for: u0,
          votes-against: u0, status: status-voting, created-at: stacks-block-height,
          voting-ends: (+ stacks-block-height voting-duration) })
      (map-set milestone-count { grant-id: grant-id } { count: u0 })
      (var-set grant-nonce grant-id)
      (ok grant-id)
    )
  )
)

;; Vote on grant proposal
(define-public (vote-on-grant (grant-id uint) (vote-for bool))
  (let ((grant (unwrap! (map-get? grants { grant-id: grant-id }) err-not-found)))
    (begin
      (asserts! (is-none (map-get? votes { grant-id: grant-id, voter: tx-sender })) err-already-voted)
      (asserts! (is-eq (get status grant) status-voting) err-voting-closed)
      (asserts! (<= stacks-block-height (get voting-ends grant)) err-voting-closed)
      (map-set votes { grant-id: grant-id, voter: tx-sender }
        { vote: vote-for, voted-at: stacks-block-height })
      (map-set grants { grant-id: grant-id }
        (merge grant {
          votes-for: (if vote-for (+ (get votes-for grant) u1) (get votes-for grant)),
          votes-against: (if vote-for (get votes-against grant) (+ (get votes-against grant) u1))
        }))
      (ok true)
    )
  )
)

;; Finalize voting and approve/reject grant
(define-public (finalize-voting (grant-id uint))
  (let ((grant (unwrap! (map-get? grants { grant-id: grant-id }) err-not-found))
        (total-votes (calculate-total-votes grant-id)))
    (begin
      (asserts! (is-eq (get status grant) status-voting) err-unauthorized)
      (asserts! (> stacks-block-height (get voting-ends grant)) err-voting-closed)
      (asserts! (>= total-votes (var-get min-quorum)) err-insufficient-funds)
      (map-set grants { grant-id: grant-id }
        (merge grant {
          status: (if (> (get votes-for grant) (get votes-against grant)) 
                    status-approved 
                    status-rejected)
        }))
      (ok (> (get votes-for grant) (get votes-against grant)))
    )
  )
)

;; Contribute funds to approved grant
(define-public (contribute (grant-id uint) (amount uint))
  (let ((grant (unwrap! (map-get? grants { grant-id: grant-id }) err-not-found))
        (existing (default-to { amount: u0, contributed-at: u0 } 
                   (map-get? contributions { grant-id: grant-id, contributor: tx-sender }))))
    (begin
      (asserts! (is-eq (get status grant) status-approved) err-unauthorized)
      (asserts! (> amount u0) err-invalid-amount)
      (map-set contributions { grant-id: grant-id, contributor: tx-sender }
        { amount: (+ (get amount existing) amount), contributed-at: stacks-block-height })
      (map-set grants { grant-id: grant-id }
        (merge grant { 
          total-raised: (+ (get total-raised grant) amount),
          status: (if (>= (+ (get total-raised grant) amount) (get total-requested grant))
                    status-active
                    (get status grant))
        }))
      (ok true)
    )
  )
)

;; Add milestone to grant
(define-public (add-milestone 
    (grant-id uint)
    (description (string-ascii 200))
    (amount uint))
  (let ((grant (unwrap! (map-get? grants { grant-id: grant-id }) err-not-found))
        (count-data (default-to { count: u0 } (map-get? milestone-count { grant-id: grant-id })))
        (milestone-id (+ (get count count-data) u1)))
    (begin
      (asserts! (is-eq tx-sender (get researcher grant)) err-unauthorized)
      (asserts! (or (is-eq (get status grant) status-approved) 
                    (is-eq (get status grant) status-active)) err-unauthorized)
      (map-set milestones { grant-id: grant-id, milestone-id: milestone-id }
        { description: description, amount: amount, completed: false,
          verified: false, completed-at: none })
      (map-set milestone-count { grant-id: grant-id } { count: milestone-id })
      (ok milestone-id)
    )
  )
)

;; Complete milestone
(define-public (complete-milestone (grant-id uint) (milestone-id uint))
  (let ((grant (unwrap! (map-get? grants { grant-id: grant-id }) err-not-found))
        (milestone (unwrap! (map-get? milestones { grant-id: grant-id, milestone-id: milestone-id }) err-not-found)))
    (begin
      (asserts! (is-eq tx-sender (get researcher grant)) err-unauthorized)
      (asserts! (not (get completed milestone)) err-unauthorized)
      (map-set milestones { grant-id: grant-id, milestone-id: milestone-id }
        (merge milestone { completed: true, completed-at: (some stacks-block-height) }))
      (ok true)
    )
  )
)

;; Verify milestone (admin/community)
(define-public (verify-milestone (grant-id uint) (milestone-id uint))
  (let ((milestone (unwrap! (map-get? milestones { grant-id: grant-id, milestone-id: milestone-id }) err-not-found)))
    (begin
      (asserts! (is-eq tx-sender contract-owner) err-owner-only)
      (asserts! (get completed milestone) err-milestone-incomplete)
      (map-set milestones { grant-id: grant-id, milestone-id: milestone-id }
        (merge milestone { verified: true }))
      (ok true)
    )
  )
)

;; Record research outcomes
(define-public (record-outcome 
    (grant-id uint)
    (results (string-ascii 500))
    (impact-score uint))
  (let ((grant (unwrap! (map-get? grants { grant-id: grant-id }) err-not-found)))
    (begin
      (asserts! (is-eq tx-sender (get researcher grant)) err-unauthorized)
      (asserts! (is-eq (get status grant) status-active) err-unauthorized)
      (map-set grant-outcomes { grant-id: grant-id }
        { results: results, published-at: stacks-block-height, impact-score: impact-score })
      (map-set grants { grant-id: grant-id }
        (merge grant { status: status-completed }))
      (ok true)
    )
  )
)

;; Read-Only Functions
(define-read-only (get-grant (grant-id uint))
  (ok (unwrap! (map-get? grants { grant-id: grant-id }) err-not-found))
)

(define-read-only (get-contribution (grant-id uint) (contributor principal))
  (ok (default-to { amount: u0, contributed-at: u0 } 
      (map-get? contributions { grant-id: grant-id, contributor: contributor })))
)

(define-read-only (get-vote (grant-id uint) (voter principal))
  (ok (map-get? votes { grant-id: grant-id, voter: voter }))
)

(define-read-only (get-milestone (grant-id uint) (milestone-id uint))
  (ok (unwrap! (map-get? milestones { grant-id: grant-id, milestone-id: milestone-id }) err-not-found))
)

(define-read-only (get-outcome (grant-id uint))
  (ok (unwrap! (map-get? grant-outcomes { grant-id: grant-id }) err-not-found))
)

(define-read-only (get-milestone-count (grant-id uint))
  (ok (get count (default-to { count: u0 } (map-get? milestone-count { grant-id: grant-id }))))
)

(define-read-only (get-grant-nonce)
  (ok (var-get grant-nonce))
)
