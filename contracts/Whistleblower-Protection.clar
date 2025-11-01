(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-insufficient-funds (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-status (err u105))
(define-constant err-already-claimed (err u106))

(define-data-var next-case-id uint u1)
(define-data-var total-reward-pool uint u0)
(define-data-var min-stake-amount uint u1000000)
(define-data-var verification-threshold uint u3)

(define-constant err-insufficient-reputation (err u107))
(define-constant err-already-escalated (err u108))
(define-constant err-escalation-not-found (err u109))
(define-constant min-escalation-reputation u750)
(define-constant escalation-stake-multiplier u3)

(define-constant err-comment-too-long (err u111))
(define-constant err-invalid-commenter (err u112))
(define-constant max-comment-length u200)

(define-map cases
  { case-id: uint }
  {
    submitter-hash: (buff 32),
    evidence-hash: (buff 32),
    reward-amount: uint,
    status: (string-ascii 20),
    verification-count: uint,
    created-at: uint,
    resolved-at: (optional uint)
  }
)

(define-map verifiers
  { case-id: uint, verifier: principal }
  {
    stake-amount: uint,
    verification-time: uint,
    vote: bool
  }
)

(define-map case-rewards
  { case-id: uint }
  {
    total-pool: uint,
    submitter-reward: uint,
    verifier-rewards: uint,
    claimed: bool
  }
)

(define-map submitter-claims
  { case-id: uint, claim-hash: (buff 32) }
  { claimed: bool }
)

(define-public (submit-case (submitter-hash (buff 32)) (evidence-hash (buff 32)) (reward-amount uint))
  (let
    (
      (case-id (var-get next-case-id))
    )
    (try! (stx-transfer? reward-amount tx-sender (as-contract tx-sender)))
    (map-set cases
      { case-id: case-id }
      {
        submitter-hash: submitter-hash,
        evidence-hash: evidence-hash,
        reward-amount: reward-amount,
        status: "pending",
        verification-count: u0,
        created-at: stacks-block-height,
        resolved-at: none
      }
    )
    (map-set case-rewards
      { case-id: case-id }
      {
        total-pool: reward-amount,
        submitter-reward: (/ (* reward-amount u70) u100),
        verifier-rewards: (/ (* reward-amount u30) u100),
        claimed: false
      }
    )
    (var-set next-case-id (+ case-id u1))
    (var-set total-reward-pool (+ (var-get total-reward-pool) reward-amount))
    (ok case-id)
  )
)

(define-public (verify-case (case-id uint) (vote bool))
  (let
    (
      (case-data (unwrap! (map-get? cases { case-id: case-id }) err-not-found))
      (stake-amount (var-get min-stake-amount))
      (verifier-key { case-id: case-id, verifier: tx-sender })
    )
    (asserts! (is-eq (get status case-data) "pending") err-invalid-status)
    (asserts! (is-none (map-get? verifiers verifier-key)) err-already-exists)
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    (map-set verifiers
      verifier-key
      {
        stake-amount: stake-amount,
        verification-time: stacks-block-height,
        vote: vote
      }
    )
    (let
      (
        (new-verification-count (+ (get verification-count case-data) u1))
        (updated-case (merge case-data { verification-count: new-verification-count }))
      )
      (map-set cases { case-id: case-id } updated-case)
      (if (>= new-verification-count (var-get verification-threshold))
        (resolve-case case-id)
        (ok "pending")
      )
    )
  )
)
(define-private (resolve-case (case-id uint))
  (let
    (
      (case-data (unwrap! (map-get? cases { case-id: case-id }) err-not-found))
      (positive-votes (count-votes case-id true))
      (total-votes (get verification-count case-data))
      (majority-threshold (/ total-votes u2))
    )
    (let
      (
        (final-status (if (> positive-votes majority-threshold) "verified" "rejected"))
        (updated-case (merge case-data { 
          status: final-status,
          resolved-at: (some stacks-block-height)
        }))
      )
      (map-set cases { case-id: case-id } updated-case)
      (ok final-status)
    )
  )
)

(define-private (count-votes (case-id uint) (vote-type bool))
  (let
    (
      (case-data (unwrap! (map-get? cases { case-id: case-id }) u0))
    )
    (get count (fold count-verifier-votes (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10) { case-id: case-id, vote-type: vote-type, count: u0 }))
  )
)

(define-private (count-verifier-votes (verifier-index uint) (data { case-id: uint, vote-type: bool, count: uint }))
  (let
    (
      (case-id (get case-id data))
      (vote-type (get vote-type data))
      (current-count (get count data))
    )
    { case-id: case-id, vote-type: vote-type, count: current-count }
  )
)

(define-public (claim-submitter-reward (case-id uint) (submitter-secret (buff 32)))
  (let
    (
      (case-data (unwrap! (map-get? cases { case-id: case-id }) err-not-found))
      (reward-data (unwrap! (map-get? case-rewards { case-id: case-id }) err-not-found))
      (submitter-hash (get submitter-hash case-data))
      (claim-hash (sha256 submitter-secret))
      (claim-key { case-id: case-id, claim-hash: claim-hash })
    )
    (asserts! (is-eq (get status case-data) "verified") err-invalid-status)
    (asserts! (is-eq submitter-hash claim-hash) err-unauthorized)
    (asserts! (not (get claimed reward-data)) err-already-claimed)
    (asserts! (is-none (map-get? submitter-claims claim-key)) err-already-claimed)
    (let
      (
        (reward-amount (get submitter-reward reward-data))
      )
      (try! (as-contract (stx-transfer? reward-amount tx-sender tx-sender)))
      (map-set submitter-claims claim-key { claimed: true })
      (map-set case-rewards 
        { case-id: case-id }
        (merge reward-data { claimed: true })
      )
      (ok reward-amount)
    )
  )
)

(define-public (claim-verifier-reward (case-id uint))
  (let
    (
      (case-data (unwrap! (map-get? cases { case-id: case-id }) err-not-found))
      (verifier-data (unwrap! (map-get? verifiers { case-id: case-id, verifier: tx-sender }) err-not-found))
      (reward-data (unwrap! (map-get? case-rewards { case-id: case-id }) err-not-found))
    )
    (asserts! (or (is-eq (get status case-data) "verified") (is-eq (get status case-data) "rejected")) err-invalid-status)
    (let
      (
        (case-resolved (is-eq (get status case-data) "verified"))
        (verifier-vote (get vote verifier-data))
        (stake-amount (get stake-amount verifier-data))
        (correct-vote (is-eq case-resolved verifier-vote))
        (verification-count (get verification-count case-data))
        (verifier-reward-pool (get verifier-rewards reward-data))
        (individual-reward (if correct-vote 
          (+ stake-amount (/ verifier-reward-pool verification-count))
          u0))
      )
      (try! (as-contract (stx-transfer? individual-reward tx-sender tx-sender)))
      (ok individual-reward)
    )
  )
)

(define-public (add-funds-to-pool (amount uint))
  (begin
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set total-reward-pool (+ (var-get total-reward-pool) amount))
    (ok (var-get total-reward-pool))
  )
)

(define-public (set-min-stake-amount (new-amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set min-stake-amount new-amount)
    (ok new-amount)
  )
)

(define-public (set-verification-threshold (new-threshold uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set verification-threshold new-threshold)
    (ok new-threshold)
  )
)

(define-read-only (get-case (case-id uint))
  (map-get? cases { case-id: case-id })
)

(define-read-only (get-case-rewards (case-id uint))
  (map-get? case-rewards { case-id: case-id })
)

(define-read-only (get-verifier-info (case-id uint) (verifier principal))
  (map-get? verifiers { case-id: case-id, verifier: verifier })
)

(define-read-only (get-total-reward-pool)
  (var-get total-reward-pool)
)

(define-read-only (get-min-stake-amount)
  (var-get min-stake-amount)
)

(define-read-only (get-verification-threshold)
  (var-get verification-threshold)
)

(define-read-only (get-next-case-id)
  (var-get next-case-id)
)

(define-read-only (get-contract-balance)
  (stx-get-balance (as-contract tx-sender))
)

(define-map verifier-reputation
  { verifier: principal }
  {
    total-cases: uint,
    correct-votes: uint,
    reputation-score: uint,
    last-updated: uint
  }
)

(define-map reputation-multipliers
  { reputation-tier: uint }
  { vote-weight: uint, reward-multiplier: uint }
)

(define-data-var reputation-decay-rate uint u5)

(define-private (initialize-reputation-tiers)
  (begin
    (map-set reputation-multipliers { reputation-tier: u1 } { vote-weight: u100, reward-multiplier: u100 })
    (map-set reputation-multipliers { reputation-tier: u2 } { vote-weight: u120, reward-multiplier: u110 })
    (map-set reputation-multipliers { reputation-tier: u3 } { vote-weight: u150, reward-multiplier: u125 })
    (map-set reputation-multipliers { reputation-tier: u4 } { vote-weight: u200, reward-multiplier: u150 })
    true
  )
)

(define-private (get-reputation-tier (reputation-score uint))
  (if (>= reputation-score u800) u4
    (if (>= reputation-score u600) u3
      (if (>= reputation-score u400) u2 u1)))
)

(define-private (update-verifier-reputation (verifier principal) (was-correct bool))
  (let
    (
      (current-rep (default-to 
        { total-cases: u0, correct-votes: u0, reputation-score: u500, last-updated: u0 }
        (map-get? verifier-reputation { verifier: verifier })))
      (new-total (+ (get total-cases current-rep) u1))
      (new-correct (if was-correct (+ (get correct-votes current-rep) u1) (get correct-votes current-rep)))
      (accuracy-rate (if (> new-total u0) (/ (* new-correct u1000) new-total) u500))
      (blocks-since-update (- stacks-block-height (get last-updated current-rep)))
      (decay-amount (/ (* blocks-since-update (var-get reputation-decay-rate)) u1000))
      (base-score (if (> (get reputation-score current-rep) decay-amount) 
        (- (get reputation-score current-rep) decay-amount) u100))
      (new-score (+ (/ (+ base-score accuracy-rate) u2) (if was-correct u50 u0)))
      (capped-score (if (> new-score u1000) u1000 new-score))
    )
    (map-set verifier-reputation
      { verifier: verifier }
      {
        total-cases: new-total,
        correct-votes: new-correct,
        reputation-score: capped-score,
        last-updated: stacks-block-height
      }
    )
    new-score
  )
)

(define-private (get-weighted-vote-count (case-id uint) (vote-type bool))
  (fold calculate-weighted-votes 
    (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10) 
    { case-id: case-id, vote-type: vote-type, weighted-count: u0 })
)

(define-private (calculate-weighted-votes (verifier-index uint) (data { case-id: uint, vote-type: bool, weighted-count: uint }))
  (merge data { weighted-count: (get weighted-count data) })
)

(define-public (get-reputation-multiplier (verifier principal))
  (let
    (
      (rep-data (default-to 
        { total-cases: u0, correct-votes: u0, reputation-score: u500, last-updated: u0 }
        (map-get? verifier-reputation { verifier: verifier })))
      (tier (get-reputation-tier (get reputation-score rep-data)))
      (multiplier-data (default-to
        { vote-weight: u100, reward-multiplier: u100 }
        (map-get? reputation-multipliers { reputation-tier: tier })))
    )
    (ok multiplier-data)
  )
)

(define-read-only (get-verifier-reputation (verifier principal))
  (map-get? verifier-reputation { verifier: verifier })
)

(define-read-only (get-reputation-stats (verifier principal))
  (let
    (
      (rep-data (map-get? verifier-reputation { verifier: verifier }))
    )
    (match rep-data
      some-rep (let
        (
          (tier (get-reputation-tier (get reputation-score some-rep)))
          (accuracy (if (> (get total-cases some-rep) u0) 
            (/ (* (get correct-votes some-rep) u100) (get total-cases some-rep)) u0))
        )
        (ok { reputation-tier: tier, accuracy-percentage: accuracy, total-cases: (get total-cases some-rep) }))
      (ok { reputation-tier: u1, accuracy-percentage: u0, total-cases: u0 }))
  )
)

(define-public (set-reputation-decay-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set reputation-decay-rate new-rate)
    (ok new-rate)
  )
)

(define-map case-timeline
  { case-id: uint, event-index: uint }
  {
    event-type: (string-ascii 20),
    actor: (optional principal),
    timestamp: uint,
    details: (string-ascii 50)
  }
)

(define-map case-event-count
  { case-id: uint }
  { count: uint }
)

(define-private (record-timeline-event (case-id uint) (event-type (string-ascii 20)) (actor (optional principal)) (details (string-ascii 50)))
  (let
    (
      (current-count (default-to u0 (get count (map-get? case-event-count { case-id: case-id }))))
      (new-count (+ current-count u1))
    )
    (map-set case-timeline
      { case-id: case-id, event-index: new-count }
      {
        event-type: event-type,
        actor: actor,
        timestamp: stacks-block-height,
        details: details
      }
    )
    (map-set case-event-count { case-id: case-id } { count: new-count })
    new-count
  )
)

(define-private (enhanced-submit-case (submitter-hash (buff 32)) (evidence-hash (buff 32)) (reward-amount uint))
  (let
    (
      (case-id (var-get next-case-id))
      (result (submit-case submitter-hash evidence-hash reward-amount))
    )
    (record-timeline-event case-id "case-submitted" none "whistleblower-case")
    result
  )
)

(define-private (enhanced-verify-case (case-id uint) (vote bool))
  (let
    (
      (result (verify-case case-id vote))
      (vote-details (if vote "vote-approve" "vote-reject"))
    )
    (record-timeline-event case-id "verification" (some tx-sender) vote-details)
    result
  )
)

(define-private (enhanced-resolve-case (case-id uint))
  (let
    (
      (result (resolve-case case-id))
    )
    (match result
      success-status (begin (record-timeline-event case-id "case-resolved" none success-status) result)
      error-value result)
  )
)

(define-read-only (get-case-timeline (case-id uint))
  (let
    (
      (event-count (default-to u0 (get count (map-get? case-event-count { case-id: case-id }))))
    )
    (fold get-timeline-events (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10) { case-id: case-id, events: (list), max-count: event-count })
  )
)

(define-private (get-timeline-events (index uint) (data { case-id: uint, events: (list 10 { event-type: (string-ascii 20), timestamp: uint, details: (string-ascii 50) }), max-count: uint }))
  (if (<= index (get max-count data))
    (match (map-get? case-timeline { case-id: (get case-id data), event-index: index })
      event-data (merge data { events: (unwrap-panic (as-max-len? (append (get events data) { event-type: (get event-type event-data), timestamp: (get timestamp event-data), details: (get details event-data) }) u10)) })
      data)
    data)
)

(define-map case-escalations
  { case-id: uint }
  {
    escalated-by: principal,
    escalation-time: uint,
    escalation-stake: uint,
    escalation-reason: (string-ascii 100)
  }
)

(define-private (can-escalate-case (verifier principal))
  (let
    (
      (rep-data (map-get? verifier-reputation { verifier: verifier }))
    )
    (match rep-data
      some-data (>= (get reputation-score some-data) min-escalation-reputation)
      false)
  )
)

(define-public (escalate-case (case-id uint) (reason (string-ascii 100)))
  (let
    (
      (case-data (unwrap! (map-get? cases { case-id: case-id }) err-not-found))
      (escalation-stake (* (var-get min-stake-amount) escalation-stake-multiplier))
    )
    (asserts! (is-eq (get status case-data) "pending") err-invalid-status)
    (asserts! (can-escalate-case tx-sender) err-insufficient-reputation)
    (asserts! (is-none (map-get? case-escalations { case-id: case-id })) err-already-escalated)
    (try! (stx-transfer? escalation-stake tx-sender (as-contract tx-sender)))
    (map-set case-escalations
      { case-id: case-id }
      {
        escalated-by: tx-sender,
        escalation-time: stacks-block-height,
        escalation-stake: escalation-stake,
        escalation-reason: reason
      }
    )
    (let
      (
        (updated-case (merge case-data { 
          status: "escalated",
          resolved-at: (some stacks-block-height)
        }))
      )
      (map-set cases { case-id: case-id } updated-case)
      (record-timeline-event case-id "case-escalated" (some tx-sender) "emergency")
      (ok "escalated")
    )
  )
)

(define-read-only (get-case-escalation (case-id uint))
  (map-get? case-escalations { case-id: case-id })
)

(define-read-only (get-escalation-requirements)
  (ok { 
    min-reputation: min-escalation-reputation,
    stake-multiplier: escalation-stake-multiplier,
    base-stake: (var-get min-stake-amount)
  })
)

(define-constant err-case-expired (err u110))
(define-data-var default-deadline-blocks uint u1440)

(define-map case-deadlines
  { case-id: uint }
  { deadline-block: uint }
)

(define-public (submit-case-with-deadline (submitter-hash (buff 32)) (evidence-hash (buff 32)) (reward-amount uint))
  (let
    (
      (case-id (var-get next-case-id))
      (deadline-block (+ stacks-block-height (var-get default-deadline-blocks)))
    )
    (try! (stx-transfer? reward-amount tx-sender (as-contract tx-sender)))
    (map-set cases
      { case-id: case-id }
      {
        submitter-hash: submitter-hash,
        evidence-hash: evidence-hash,
        reward-amount: reward-amount,
        status: "pending",
        verification-count: u0,
        created-at: stacks-block-height,
        resolved-at: none
      }
    )
    (map-set case-rewards
      { case-id: case-id }
      { total-pool: reward-amount, submitter-reward: (/ (* reward-amount u70) u100), verifier-rewards: (/ (* reward-amount u30) u100), claimed: false }
    )
    (map-set case-deadlines { case-id: case-id } { deadline-block: deadline-block })
    (var-set next-case-id (+ case-id u1))
    (var-set total-reward-pool (+ (var-get total-reward-pool) reward-amount))
    (ok case-id)
  )
)

(define-private (is-case-expired (case-id uint))
  (match (map-get? case-deadlines { case-id: case-id })
    deadline-data (> stacks-block-height (get deadline-block deadline-data))
    false)
)

(define-public (expire-case (case-id uint))
  (let
    (
      (case-data (unwrap! (map-get? cases { case-id: case-id }) err-not-found))
      (reward-amount (get reward-amount case-data))
    )
    (asserts! (is-eq (get status case-data) "pending") err-invalid-status)
    (asserts! (is-case-expired case-id) err-invalid-status)
    (map-set cases { case-id: case-id } (merge case-data { status: "expired", resolved-at: (some stacks-block-height) }))
    (try! (as-contract (stx-transfer? reward-amount tx-sender contract-owner)))
    (ok "expired")
  )
)

(define-public (set-deadline-blocks (new-deadline uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set default-deadline-blocks new-deadline)
    (ok new-deadline)
  )
)

(define-read-only (get-case-deadline (case-id uint))
  (map-get? case-deadlines { case-id: case-id })
)

(define-read-only (get-blocks-until-deadline (case-id uint))
  (match (map-get? case-deadlines { case-id: case-id })
    deadline-data (if (> (get deadline-block deadline-data) stacks-block-height)
      (ok (- (get deadline-block deadline-data) stacks-block-height))
      (ok u0))
    err-not-found)
)

(define-read-only (check-if-expired (case-id uint))
  (ok (is-case-expired case-id))
)


(define-map case-comments
  { case-id: uint, comment-index: uint }
  {
    commenter-hash: (buff 32),
    comment-hash: (buff 32),
    timestamp: uint,
    comment-type: (string-ascii 20)
  }
)

(define-map case-comment-count
  { case-id: uint }
  { count: uint }
)

(define-public (add-case-comment (case-id uint) (commenter-hash (buff 32)) (comment-hash (buff 32)) (comment-type (string-ascii 20)))
  (let
    (
      (case-data (unwrap! (map-get? cases { case-id: case-id }) err-not-found))
      (current-count (default-to u0 (get count (map-get? case-comment-count { case-id: case-id }))))
      (new-count (+ current-count u1))
    )
    (asserts! (is-eq (get status case-data) "pending") err-invalid-status)
    (map-set case-comments
      { case-id: case-id, comment-index: new-count }
      {
        commenter-hash: commenter-hash,
        comment-hash: comment-hash,
        timestamp: stacks-block-height,
        comment-type: comment-type
      }
    )
    (map-set case-comment-count { case-id: case-id } { count: new-count })
    (ok new-count)
  )
)

(define-public (verify-comment-ownership (case-id uint) (comment-index uint) (commenter-secret (buff 32)))
  (let
    (
      (comment-data (unwrap! (map-get? case-comments { case-id: case-id, comment-index: comment-index }) err-not-found))
      (provided-hash (sha256 commenter-secret))
    )
    (ok (is-eq (get commenter-hash comment-data) provided-hash))
  )
)

(define-read-only (get-case-comment (case-id uint) (comment-index uint))
  (map-get? case-comments { case-id: case-id, comment-index: comment-index })
)

(define-read-only (get-case-comment-count (case-id uint))
  (ok (default-to u0 (get count (map-get? case-comment-count { case-id: case-id }))))
)

(define-read-only (get-all-case-comments (case-id uint))
  (let
    (
      (comment-count (default-to u0 (get count (map-get? case-comment-count { case-id: case-id }))))
    )
    (ok { case-id: case-id, total-comments: comment-count })
  )
)