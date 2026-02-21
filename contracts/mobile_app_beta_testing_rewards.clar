;; title: mobile_app_beta_testing_rewards
;; version: 1.0.0
;; summary: Smart contract for Mobile App Beta Testing Rewards

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-AMOUNT (err u400))
(define-constant ERR-ALREADY-REGISTERED (err u409))
(define-constant ERR-INSUFFICIENT-BALANCE (err u402))
(define-constant ERR-TEST-NOT-ACTIVE (err u403))
(define-constant ERR-INVALID-REWARD-TIER (err u405))

(define-data-var contract-active bool true)
(define-data-var total-reward-pool uint u0)
(define-data-var reward-per-test uint u100)
(define-data-var minimum-report-length uint u50)

(define-map beta-testers
  { tester-address: principal }
  {
    joined-block: uint,
    total-tests-completed: uint,
    total-rewards-earned: uint,
    reputation-score: uint,
    is-active: bool
  }
)

(define-map test-sessions
  { session-id: uint }
  {
    tester: principal,
    app-version: (string-ascii 20),
    start-block: uint,
    end-block: uint,
    status: (string-ascii 10),
    reward-claimed: bool,
    reward-amount: uint
  }
)

(define-map test-reports
  { report-id: uint }
  {
    session-id: uint,
    tester: principal,
    report-content: (string-ascii 500),
    bugs-found: uint,
    submitted-block: uint,
    review-status: (string-ascii 10)
  }
)

(define-map tester-rewards
  { tester-address: principal }
  {
    pending-rewards: uint,
    claimed-rewards: uint,
    last-claim-block: uint
  }
)

(define-data-var next-session-id uint u1)
(define-data-var next-report-id uint u1)

(define-private (cap-reputation (score uint))
  (if (> score u100) u100 score)
)

(define-read-only (get-tester-info (tester-address principal))
  (map-get? beta-testers { tester-address: tester-address })
)

(define-read-only (get-test-session (session-id uint))
  (map-get? test-sessions { session-id: session-id })
)

(define-read-only (get-test-report (report-id uint))
  (map-get? test-reports { report-id: report-id })
)

(define-read-only (get-tester-rewards (tester-address principal))
  (map-get? tester-rewards { tester-address: tester-address })
)

(define-read-only (get-contract-active)
  (var-get contract-active)
)

(define-read-only (get-total-reward-pool)
  (var-get total-reward-pool)
)

(define-public (register-beta-tester)
  (let ((tester tx-sender))
    (if (is-some (map-get? beta-testers { tester-address: tester }))
      ERR-ALREADY-REGISTERED
      (begin
        (map-set beta-testers
          { tester-address: tester }
          {
            joined-block: burn-block-height,
            total-tests-completed: u0,
            total-rewards-earned: u0,
            reputation-score: u50,
            is-active: true
          }
        )
        (map-set tester-rewards
          { tester-address: tester }
          {
            pending-rewards: u0,
            claimed-rewards: u0,
            last-claim-block: burn-block-height
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (start-test-session (app-version (string-ascii 20)))
  (let ((tester tx-sender)
        (session-id (var-get next-session-id)))
    (if (not (var-get contract-active))
      ERR-TEST-NOT-ACTIVE
      (if (is-none (map-get? beta-testers { tester-address: tester }))
        ERR-NOT-FOUND
        (begin
          (map-set test-sessions
            { session-id: session-id }
            {
              tester: tester,
              app-version: app-version,
              start-block: burn-block-height,
              end-block: u0,
              status: "active",
              reward-claimed: false,
              reward-amount: u0
            }
          )
          (var-set next-session-id (+ session-id u1))
          (ok session-id)
        )
      )
    )
  )
)

(define-public (submit-test-report (session-id uint) (report-content (string-ascii 500)) (bugs-found uint))
  (let ((tester tx-sender)
        (report-id (var-get next-report-id)))
    (if (< (len report-content) (var-get minimum-report-length))
      ERR-INVALID-AMOUNT
      (match (map-get? test-sessions { session-id: session-id })
        session (if (not (is-eq (get tester session) tester))
          ERR-UNAUTHORIZED
          (begin
            (map-set test-reports
              { report-id: report-id }
              {
                session-id: session-id,
                tester: tester,
                report-content: report-content,
                bugs-found: bugs-found,
                submitted-block: burn-block-height,
                review-status: "pending"
              }
            )
            (var-set next-report-id (+ report-id u1))
            (ok report-id)
          )
        )
        ERR-NOT-FOUND
      )
    )
  )
)

(define-private (update-tester-info (tester principal) (reward-amount uint))
  (match (map-get? beta-testers { tester-address: tester })
    tester-info (begin
      (map-set beta-testers
        { tester-address: tester }
        {
          joined-block: (get joined-block tester-info),
          total-tests-completed: (+ (get total-tests-completed tester-info) u1),
          total-rewards-earned: (+ (get total-rewards-earned tester-info) reward-amount),
          reputation-score: (cap-reputation (+ (get reputation-score tester-info) u5)),
          is-active: (get is-active tester-info)
        }
      )
      (ok true)
    )
    ERR-NOT-FOUND
  )
)

(define-public (complete-test-session (session-id uint))
  (let ((tester tx-sender)
        (reward-amount (var-get reward-per-test)))
    (match (map-get? test-sessions { session-id: session-id })
      session (if (not (is-eq (get tester session) tester))
        ERR-UNAUTHORIZED
        (begin
          (map-set test-sessions
            { session-id: session-id }
            (merge session { end-block: burn-block-height, status: "completed", reward-amount: reward-amount })
          )
          (match (map-get? tester-rewards { tester-address: tester })
            rewards (begin
              (map-set tester-rewards
                { tester-address: tester }
                {
                  pending-rewards: (+ (get pending-rewards rewards) reward-amount),
                  claimed-rewards: (get claimed-rewards rewards),
                  last-claim-block: (get last-claim-block rewards)
                }
              )
              (update-tester-info tester reward-amount)
            )
            (begin
              (map-set tester-rewards
                { tester-address: tester }
                {
                  pending-rewards: reward-amount,
                  claimed-rewards: u0,
                  last-claim-block: burn-block-height
                }
              )
              (update-tester-info tester reward-amount)
            )
          )
        )
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (claim-rewards)
  (let ((tester tx-sender))
    (match (map-get? tester-rewards { tester-address: tester })
      rewards (let ((pending (get pending-rewards rewards)))
        (if (is-eq pending u0)
          ERR-INSUFFICIENT-BALANCE
          (begin
            (map-set tester-rewards
              { tester-address: tester }
              {
                pending-rewards: u0,
                claimed-rewards: (+ (get claimed-rewards rewards) pending),
                last-claim-block: burn-block-height
              }
            )
            (ok pending)
          )
        )
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (set-reward-per-test (new-reward uint))
  (if (is-eq tx-sender CONTRACT-OWNER)
    (begin
      (var-set reward-per-test new-reward)
      (ok true)
    )
    ERR-UNAUTHORIZED
  )
)

(define-public (set-contract-active (active bool))
  (if (is-eq tx-sender CONTRACT-OWNER)
    (begin
      (var-set contract-active active)
      (ok true)
    )
    ERR-UNAUTHORIZED
  )
)

(define-public (add-reward-pool (amount uint))
  (if (is-eq tx-sender CONTRACT-OWNER)
    (begin
      (var-set total-reward-pool (+ (var-get total-reward-pool) amount))
      (ok true)
    )
    ERR-UNAUTHORIZED
  )
)

(define-public (set-minimum-report-length (length uint))
  (if (is-eq tx-sender CONTRACT-OWNER)
    (begin
      (var-set minimum-report-length length)
      (ok true)
    )
    ERR-UNAUTHORIZED
  )
)
