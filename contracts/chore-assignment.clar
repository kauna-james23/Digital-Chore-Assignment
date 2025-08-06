;; Digital Chore Assignment System
;; A comprehensive household task management system with rotation, completion tracking,
;; reward points, and family member profiles.

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u1001))
(define-constant ERR_MEMBER_NOT_FOUND (err u1002))
(define-constant ERR_CHORE_NOT_FOUND (err u1003))
(define-constant ERR_CHORE_ALREADY_COMPLETED (err u1004))
(define-constant ERR_INVALID_PARAMETERS (err u1005))
(define-constant ERR_MEMBER_ALREADY_EXISTS (err u1006))
(define-constant ERR_INSUFFICIENT_POINTS (err u1007))
(define-constant ERR_REWARD_NOT_FOUND (err u1008))

;; Data Variables
(define-data-var next-member-id uint u1)
(define-data-var next-chore-id uint u1)
(define-data-var next-reward-id uint u1)
(define-data-var household-name (string-ascii 50) "")

;; Family Member Profile Structure
(define-map family-members
  { member-id: uint }
  {
    name: (string-ascii 50),
    wallet: principal,
    total-points: uint,
    chores-completed: uint,
    is-active: bool,
    joined-at: uint
  }
)

;; Chore Definition Structure
(define-map chores
  { chore-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 200),
    points-reward: uint,
    frequency-days: uint,
    is-active: bool,
    created-at: uint,
    created-by: uint
  }
)

;; Chore Assignment Structure
(define-map chore-assignments
  { assignment-id: uint }
  {
    chore-id: uint,
    assigned-to: uint,
    assigned-at: uint,
    due-date: uint,
    completed-at: (optional uint),
    verified-by: (optional uint),
    status: (string-ascii 20) ;; "pending", "completed", "overdue"
  }
)

;; Reward System Structure
(define-map rewards
  { reward-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 200),
    points-cost: uint,
    is-available: bool,
    created-by: uint
  }
)

;; Tracking Maps
(define-map member-wallet-to-id principal uint)
(define-map assignment-counter uint uint)
(define-map chore-rotation
  { chore-id: uint }
  { current-assignee-index: uint, member-list: (list 20 uint) }
)

;; Read-only functions

(define-read-only (get-household-name)
  (var-get household-name)
)

(define-read-only (get-family-member (member-id uint))
  (map-get? family-members { member-id: member-id })
)

(define-read-only (get-member-by-wallet (wallet principal))
  (match (map-get? member-wallet-to-id wallet)
    member-id (get-family-member member-id)
    none
  )
)

(define-read-only (get-chore (chore-id uint))
  (map-get? chores { chore-id: chore-id })
)

(define-read-only (get-assignment (assignment-id uint))
  (map-get? chore-assignments { assignment-id: assignment-id })
)

(define-read-only (get-reward (reward-id uint))
  (map-get? rewards { reward-id: reward-id })
)

(define-read-only (get-member-points (member-id uint))
  (match (get-family-member member-id)
    member (get total-points member)
    u0
  )
)

(define-read-only (get-pending-assignments (member-id uint))
  (filter is-pending-assignment
    (map get-assignment-with-id (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10))
  )
)

;; Private helper functions

(define-private (is-pending-assignment (assignment-opt (optional { assignment-id: uint, assignment: (optional { chore-id: uint, assigned-to: uint, assigned-at: uint, due-date: uint, completed-at: (optional uint), verified-by: (optional uint), status: (string-ascii 20) }) })))
  (match assignment-opt
    assignment-data (match (get assignment assignment-data)
      assignment (and
        (is-eq (get status assignment) "pending")
        (is-eq (get assigned-to assignment) (get assignment-id assignment-data))
      )
      false
    )
    false
  )
)

(define-private (get-assignment-with-id (assignment-id uint))
  (some { assignment-id: assignment-id, assignment: (get-assignment assignment-id) })
)

(define-private (is-household-admin (wallet principal))
  (is-eq wallet CONTRACT_OWNER)
)

(define-private (calculate-due-date (frequency-days uint))
  (+ stacks-block-height (* frequency-days u144)) ;; ~144 blocks per day
)

(define-private (update-member-points (member-id uint) (points-to-add uint))
  (match (get-family-member member-id)
    member (map-set family-members
      { member-id: member-id }
      (merge member {
        total-points: (+ (get total-points member) points-to-add),
        chores-completed: (+ (get chores-completed member) u1)
      })
    )
    false
  )
)

;; Public functions

(define-public (set-household-name (name (string-ascii 50)))
  (begin
    (asserts! (is-household-admin tx-sender) ERR_NOT_AUTHORIZED)
    (var-set household-name name)
    (ok true)
  )
)

(define-public (add-family-member (name (string-ascii 50)) (wallet principal))
  (let ((member-id (var-get next-member-id)))
    (asserts! (is-household-admin tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-none (map-get? member-wallet-to-id wallet)) ERR_MEMBER_ALREADY_EXISTS)

    (map-set family-members
      { member-id: member-id }
      {
        name: name,
        wallet: wallet,
        total-points: u0,
        chores-completed: u0,
        is-active: true,
        joined-at: stacks-block-height
      }
    )

    (map-set member-wallet-to-id wallet member-id)
    (var-set next-member-id (+ member-id u1))

    (ok member-id)
  )
)

(define-public (create-chore (title (string-ascii 100)) (description (string-ascii 200)) (points-reward uint) (frequency-days uint))
  (let ((chore-id (var-get next-chore-id))
        (creator-id (unwrap! (map-get? member-wallet-to-id tx-sender) ERR_MEMBER_NOT_FOUND)))

    (asserts! (> (len title) u0) ERR_INVALID_PARAMETERS)
    (asserts! (> points-reward u0) ERR_INVALID_PARAMETERS)
    (asserts! (> frequency-days u0) ERR_INVALID_PARAMETERS)

    (map-set chores
      { chore-id: chore-id }
      {
        title: title,
        description: description,
        points-reward: points-reward,
        frequency-days: frequency-days,
        is-active: true,
        created-at: stacks-block-height,
        created-by: creator-id
      }
    )

    (var-set next-chore-id (+ chore-id u1))

    (ok chore-id)
  )
)

(define-public (assign-chore (chore-id uint) (member-id uint))
  (let ((assignment-id (default-to u1 (map-get? assignment-counter member-id)))
        (chore (unwrap! (get-chore chore-id) ERR_CHORE_NOT_FOUND))
        (member (unwrap! (get-family-member member-id) ERR_MEMBER_NOT_FOUND)))

    (asserts! (is-household-admin tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (get is-active chore) ERR_CHORE_NOT_FOUND)
    (asserts! (get is-active member) ERR_MEMBER_NOT_FOUND)

    (map-set chore-assignments
      { assignment-id: assignment-id }
      {
        chore-id: chore-id,
        assigned-to: member-id,
        assigned-at: stacks-block-height,
        due-date: (calculate-due-date (get frequency-days chore)),
        completed-at: none,
        verified-by: none,
        status: "pending"
      }
    )

    (map-set assignment-counter member-id (+ assignment-id u1))

    (ok assignment-id)
  )
)

(define-public (complete-chore (assignment-id uint))
  (let ((assignment (unwrap! (get-assignment assignment-id) ERR_CHORE_NOT_FOUND))
        (member-id (unwrap! (map-get? member-wallet-to-id tx-sender) ERR_MEMBER_NOT_FOUND))
        (chore (unwrap! (get-chore (get chore-id assignment)) ERR_CHORE_NOT_FOUND)))

    (asserts! (is-eq (get assigned-to assignment) member-id) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status assignment) "pending") ERR_CHORE_ALREADY_COMPLETED)

    ;; Update assignment status
    (map-set chore-assignments
      { assignment-id: assignment-id }
      (merge assignment {
        completed-at: (some stacks-block-height),
        status: "completed"
      })
    )

    ;; Award points to member
    (update-member-points member-id (get points-reward chore))

    (ok true)
  )
)

(define-public (verify-chore-completion (assignment-id uint))
  (let ((assignment (unwrap! (get-assignment assignment-id) ERR_CHORE_NOT_FOUND))
        (verifier-id (unwrap! (map-get? member-wallet-to-id tx-sender) ERR_MEMBER_NOT_FOUND)))

    (asserts! (is-eq (get status assignment) "completed") ERR_INVALID_PARAMETERS)
    (asserts! (not (is-eq (get assigned-to assignment) verifier-id)) ERR_NOT_AUTHORIZED)

    (map-set chore-assignments
      { assignment-id: assignment-id }
      (merge assignment {
        verified-by: (some verifier-id)
      })
    )

    (ok true)
  )
)

(define-public (create-reward (title (string-ascii 100)) (description (string-ascii 200)) (points-cost uint))
  (let ((reward-id (var-get next-reward-id))
        (creator-id (unwrap! (map-get? member-wallet-to-id tx-sender) ERR_MEMBER_NOT_FOUND)))

    (asserts! (> (len title) u0) ERR_INVALID_PARAMETERS)
    (asserts! (> points-cost u0) ERR_INVALID_PARAMETERS)

    (map-set rewards
      { reward-id: reward-id }
      {
        title: title,
        description: description,
        points-cost: points-cost,
        is-available: true,
        created-by: creator-id
      }
    )

    (var-set next-reward-id (+ reward-id u1))

    (ok reward-id)
  )
)

(define-public (redeem-reward (reward-id uint))
  (let ((reward (unwrap! (get-reward reward-id) ERR_REWARD_NOT_FOUND))
        (member-id (unwrap! (map-get? member-wallet-to-id tx-sender) ERR_MEMBER_NOT_FOUND))
        (member (unwrap! (get-family-member member-id) ERR_MEMBER_NOT_FOUND)))

    (asserts! (get is-available reward) ERR_REWARD_NOT_FOUND)
    (asserts! (>= (get total-points member) (get points-cost reward)) ERR_INSUFFICIENT_POINTS)

    ;; Deduct points from member
    (map-set family-members
      { member-id: member-id }
      (merge member {
        total-points: (- (get total-points member) (get points-cost reward))
      })
    )

    (ok true)
  )
)

(define-public (rotate-chore-assignment (chore-id uint) (member-ids (list 20 uint)))
  (let ((current-rotation (default-to { current-assignee-index: u0, member-list: (list) }
                                     (map-get? chore-rotation { chore-id: chore-id })))
        (current-index (get current-assignee-index current-rotation))
        (member-list (if (is-eq (len (get member-list current-rotation)) u0) member-ids (get member-list current-rotation)))
        (list-length (len member-list))
        (next-index (if (< (+ current-index u1) list-length) (+ current-index u1) u0))
        (next-assignee-id (unwrap! (element-at member-list next-index) ERR_MEMBER_NOT_FOUND)))

    (asserts! (is-household-admin tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (> list-length u0) ERR_INVALID_PARAMETERS)

    ;; Update rotation tracking
    (map-set chore-rotation
      { chore-id: chore-id }
      { current-assignee-index: next-index, member-list: member-list }
    )

    ;; Create new assignment
    (assign-chore chore-id next-assignee-id)
  )
)

(define-public (deactivate-member (member-id uint))
  (let ((member (unwrap! (get-family-member member-id) ERR_MEMBER_NOT_FOUND)))
    (asserts! (is-household-admin tx-sender) ERR_NOT_AUTHORIZED)

    (map-set family-members
      { member-id: member-id }
      (merge member { is-active: false })
    )

    (ok true)
  )
)

(define-public (update-chore-status (chore-id uint) (is-active bool))
  (let ((chore (unwrap! (get-chore chore-id) ERR_CHORE_NOT_FOUND)))
    (asserts! (is-household-admin tx-sender) ERR_NOT_AUTHORIZED)

    (map-set chores
      { chore-id: chore-id }
      (merge chore { is-active: is-active })
    )

    (ok true)
  )
)
