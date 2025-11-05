(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-balance (err u103))
(define-constant err-goal-not-reached (err u104))

(define-map savings-accounts principal
  {
    account-name: (string-ascii 100),
    total-saved: uint,
    active: bool,
    account-created: uint
  }
)

(define-map savings-goals uint
  {
    account-holder: principal,
    goal-name: (string-ascii 100),
    target-amount: uint,
    current-amount: uint,
    deadline-block: uint,
    completed: bool
  }
)

(define-map automated-deposits uint
  {
    account-holder: principal,
    deposit-amount: uint,
    frequency-blocks: uint,
    last-deposit-block: uint,
    active: bool
  }
)

(define-map educational-progress principal
  {
    modules-completed: uint,
    quiz-score: uint,
    last-activity-block: uint
  }
)

(define-data-var goal-nonce uint u0)
(define-data-var deposit-plan-nonce uint u0)

(define-read-only (get-account (account-holder principal))
  (map-get? savings-accounts account-holder)
)

(define-read-only (get-goal (goal-id uint))
  (map-get? savings-goals goal-id)
)

(define-read-only (get-deposit-plan (plan-id uint))
  (map-get? automated-deposits plan-id)
)

(define-read-only (get-education-progress (user principal))
  (map-get? educational-progress user)
)

(define-public (create-account (account-name (string-ascii 100)))
  (let ((holder tx-sender))
    (asserts! (is-none (map-get? savings-accounts holder)) err-already-exists)
    (ok (map-set savings-accounts holder
      {
        account-name: account-name,
        total-saved: u0,
        active: true,
        account-created: stacks-block-height
      }
    ))
  )
)

(define-public (deposit-savings (amount uint))
  (let
    (
      (holder tx-sender)
      (account (unwrap! (map-get? savings-accounts holder) err-not-found))
    )
    (asserts! (get active account) err-insufficient-balance)
    (ok (map-set savings-accounts holder
      (merge account {
        total-saved: (+ (get total-saved account) amount)
      })
    ))
  )
)

(define-public (create-goal (goal-name (string-ascii 100)) (target-amount uint) (deadline-block uint))
  (let
    (
      (holder tx-sender)
      (goal-id (+ (var-get goal-nonce) u1))
      (account (unwrap! (map-get? savings-accounts holder) err-not-found))
    )
    (map-set savings-goals goal-id
      {
        account-holder: holder,
        goal-name: goal-name,
        target-amount: target-amount,
        current-amount: u0,
        deadline-block: deadline-block,
        completed: false
      }
    )
    (var-set goal-nonce goal-id)
    (ok goal-id)
  )
)

(define-public (contribute-to-goal (goal-id uint) (amount uint))
  (let
    (
      (holder tx-sender)
      (goal (unwrap! (map-get? savings-goals goal-id) err-not-found))
      (account (unwrap! (map-get? savings-accounts holder) err-not-found))
      (new-amount (+ (get current-amount goal) amount))
    )
    (asserts! (is-eq holder (get account-holder goal)) err-owner-only)
    (asserts! (>= (get total-saved account) amount) err-insufficient-balance)
    (map-set savings-goals goal-id
      (merge goal {
        current-amount: new-amount,
        completed: (>= new-amount (get target-amount goal))
      })
    )
    (ok (map-set savings-accounts holder
      (merge account {
        total-saved: (- (get total-saved account) amount)
      })
    ))
  )
)

(define-public (setup-automated-deposit (deposit-amount uint) (frequency-blocks uint))
  (let
    (
      (holder tx-sender)
      (plan-id (+ (var-get deposit-plan-nonce) u1))
      (account (unwrap! (map-get? savings-accounts holder) err-not-found))
    )
    (map-set automated-deposits plan-id
      {
        account-holder: holder,
        deposit-amount: deposit-amount,
        frequency-blocks: frequency-blocks,
        last-deposit-block: stacks-block-height,
        active: true
      }
    )
    (var-set deposit-plan-nonce plan-id)
    (ok plan-id)
  )
)

(define-public (update-education-progress (modules uint) (score uint))
  (let
    (
      (user tx-sender)
      (current-progress (default-to
        { modules-completed: u0, quiz-score: u0, last-activity-block: u0 }
        (map-get? educational-progress user)
      ))
    )
    (ok (map-set educational-progress user
      {
        modules-completed: (+ (get modules-completed current-progress) modules),
        quiz-score: score,
        last-activity-block: stacks-block-height
      }
    ))
  )
)

