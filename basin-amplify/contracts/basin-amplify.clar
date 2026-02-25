;; Basin-Amplify DAO Governance Contract

;; ============================================================
;; Constants
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u101))
(define-constant ERR-PROPOSAL-EXPIRED (err u102))
(define-constant ERR-PROPOSAL-ACTIVE (err u103))
(define-constant ERR-ALREADY-VOTED (err u104))
(define-constant ERR-INSUFFICIENT-STAKE (err u105))
(define-constant ERR-INVALID-VOTES (err u106))
(define-constant ERR-PROPOSAL-NOT-ENDED (err u107))
(define-constant ERR-ALREADY-EXECUTED (err u108))

;; Voting cost multiplier (quadratic: cost = votes^2)
(define-constant QUADRATIC-BASE u1)

;; Minimum stake required to submit a proposal (in micro-tokens)
(define-constant MIN-PROPOSAL-STAKE u1000000)

;; Proposal duration in blocks (~1 week at ~10 min/block)
(define-constant PROPOSAL-DURATION u1008)

;; Max reputation score
(define-constant MAX-REPUTATION u1000)

;; ============================================================
;; Data Maps and Variables
;; ============================================================

;; Fungible token representing governance stake
(define-fungible-token basin-token)

;; Proposal counter
(define-data-var proposal-nonce uint u0)

;; Proposals
(define-map proposals
  { proposal-id: uint }
  {
    proposer: principal,
    title: (string-ascii 128),
    description: (string-ascii 512),
    start-block: uint,
    end-block: uint,
    yes-votes: uint,          ;; weighted vote totals
    no-votes: uint,
    executed: bool,
    passed: bool
  }
)

;; Per-member vote record to prevent double voting
(define-map member-votes
  { proposal-id: uint, voter: principal }
  { votes-cast: uint, support: bool }
)

;; Member profile: stake, reputation, participation count
(define-map member-profiles
  { member: principal }
  {
    staked-amount: uint,
    reputation: uint,         ;; 0 - MAX-REPUTATION
    proposals-participated: uint,
    proposals-submitted: uint,
    last-participation-block: uint
  }
)

;; ============================================================
;; Private Helpers
;; ============================================================

;; Integer square root (Babylonian method approximation for uint)
(define-private (isqrt (n uint))
  (if (is-eq n u0)
    u0
    (let
      (
        (x0 (+ (/ n u2) u1))
        (x1 (/ (+ (/ n x0) x0) u2))
      )
      ;; Two Newton steps -- sufficient for governance-scale numbers
      (let
        (
          (x2 (/ (+ (/ n x1) x1) u2))
        )
        (if (<= x2 x1) x2 x1)
      )
    )
  )
)

;; Compute quadratic voting cost: cost = votes^2
(define-private (quadratic-cost (votes uint))
  (* votes votes)
)

;; Compute dynamic stake weight.
;; Weight = sqrt(staked-amount) to dampen pure plutocracy.
(define-private (stake-weight (staked uint))
  (isqrt staked)
)

;; Compute reputation multiplier (scaled by 100 for fixed-point math).
;; Range: 50 (min, 0 rep) to 150 (max, MAX-REPUTATION rep).
(define-private (reputation-multiplier (reputation uint))
  (+ u50 (/ (* reputation u100) MAX-REPUTATION))
)

;; Compute participation bonus multiplier (scaled by 100).
;; Each 10 participations adds 5 points, capped at +50.
(define-private (participation-bonus (count uint))
  (let ((bonus (/ (* count u5) u10)))
    (if (> bonus u50) u50 bonus)
  )
)

;; Compute total weighted influence for a voter.
;; influence = stake-weight * (rep-multiplier + part-bonus) / 100
(define-private (compute-influence (member principal))
  (match (map-get? member-profiles { member: member })
    profile
      (let
        (
          (sw (stake-weight (get staked-amount profile)))
          (rm (reputation-multiplier (get reputation profile)))
          (pb (participation-bonus (get proposals-participated profile)))
        )
        (/ (* sw (+ rm pb)) u100)
      )
    u0
  )
)

;; Get or create a default member profile
(define-private (get-or-create-profile (member principal))
  (match (map-get? member-profiles { member: member })
    profile profile
    {
      staked-amount: u0,
      reputation: u0,
      proposals-participated: u0,
      proposals-submitted: u0,
      last-participation-block: u0
    }
  )
)

;; ============================================================
;; Public: Token Management
;; ============================================================

;; Mint tokens (owner only, for bootstrapping / distribution)
(define-public (mint (amount uint) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (ft-mint? basin-token amount recipient)
  )
)

;; Stake tokens into the governance system
(define-public (stake (amount uint))
  (let
    (
      (profile (get-or-create-profile tx-sender))
      (new-stake (+ (get staked-amount profile) amount))
    )
    (try! (ft-transfer? basin-token amount tx-sender (as-contract tx-sender)))
    (map-set member-profiles
      { member: tx-sender }
      (merge profile { staked-amount: new-stake })
    )
    (ok new-stake)
  )
)

;; Unstake tokens from the governance system
(define-public (unstake (amount uint))
  (let
    (
      (profile (get-or-create-profile tx-sender))
      (current-stake (get staked-amount profile))
    )
    (asserts! (>= current-stake amount) ERR-INSUFFICIENT-STAKE)
    (try! (as-contract (ft-transfer? basin-token amount tx-sender tx-sender)))
    (map-set member-profiles
      { member: tx-sender }
      (merge profile { staked-amount: (- current-stake amount) })
    )
    (ok (- current-stake amount))
  )
)

;; ============================================================
;; Public: Reputation Management (owner-controlled)
;; ============================================================

;; Set reputation score for a member (0-MAX-REPUTATION)
(define-public (set-reputation (member principal) (score uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= score MAX-REPUTATION) ERR-INVALID-VOTES)
    (let ((profile (get-or-create-profile member)))
      (map-set member-profiles
        { member: member }
        (merge profile { reputation: score })
      )
    )
    (ok score)
  )
)

;; ============================================================
;; Public: Proposal Lifecycle
;; ============================================================

;; Submit a new proposal
(define-public (submit-proposal
    (title (string-ascii 128))
    (description (string-ascii 512)))
  (let
    (
      (profile (get-or-create-profile tx-sender))
      (proposal-id (+ (var-get proposal-nonce) u1))
      (start block-height)
      (end (+ block-height PROPOSAL-DURATION))
    )
    (asserts!
      (>= (get staked-amount profile) MIN-PROPOSAL-STAKE)
      ERR-INSUFFICIENT-STAKE
    )
    (var-set proposal-nonce proposal-id)
    (map-set proposals
      { proposal-id: proposal-id }
      {
        proposer: tx-sender,
        title: title,
        description: description,
        start-block: start,
        end-block: end,
        yes-votes: u0,
        no-votes: u0,
        executed: false,
        passed: false
      }
    )
    (map-set member-profiles
      { member: tx-sender }
      (merge profile {
        proposals-submitted: (+ (get proposals-submitted profile) u1)
      })
    )
    (ok proposal-id)
  )
)

;; Cast a quadratic vote on a proposal.
;; `votes` is the number of vote units desired (cost = votes^2 influence units).
;; `support` = true for yes, false for no.
(define-public (cast-vote
    (proposal-id uint)
    (votes uint)
    (support bool))
  (let
    (
      (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id })
                         ERR-PROPOSAL-NOT-FOUND))
      (profile (get-or-create-profile tx-sender))
    )
    ;; Proposal must be active
    (asserts! (<= block-height (get end-block proposal)) ERR-PROPOSAL-EXPIRED)
    (asserts! (>= block-height (get start-block proposal)) ERR-PROPOSAL-NOT-FOUND)
    ;; No double voting
    (asserts!
      (is-none (map-get? member-votes { proposal-id: proposal-id, voter: tx-sender }))
      ERR-ALREADY-VOTED
    )
    ;; Must request at least 1 vote unit
    (asserts! (> votes u0) ERR-INVALID-VOTES)

    ;; Quadratic cost must not exceed voter's influence
    (let
      (
        (influence (compute-influence tx-sender))
        (cost (quadratic-cost votes))
      )
      (asserts! (<= cost influence) ERR-INSUFFICIENT-STAKE)

      ;; Record vote
      (map-set member-votes
        { proposal-id: proposal-id, voter: tx-sender }
        { votes-cast: votes, support: support }
      )

      ;; Update proposal tallies
      (if support
        (map-set proposals
          { proposal-id: proposal-id }
          (merge proposal { yes-votes: (+ (get yes-votes proposal) votes) })
        )
        (map-set proposals
          { proposal-id: proposal-id }
          (merge proposal { no-votes: (+ (get no-votes proposal) votes) })
        )
      )

      ;; Update participation record
      (map-set member-profiles
        { member: tx-sender }
        (merge profile {
          proposals-participated: (+ (get proposals-participated profile) u1),
          last-participation-block: block-height
        })
      )

      (ok votes)
    )
  )
)

;; Finalize a proposal after voting ends
(define-public (finalize-proposal (proposal-id uint))
  (let
    (
      (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id })
                         ERR-PROPOSAL-NOT-FOUND))
    )
    (asserts! (> block-height (get end-block proposal)) ERR-PROPOSAL-NOT-ENDED)
    (asserts! (not (get executed proposal)) ERR-ALREADY-EXECUTED)

    (let
      (
        (yes (get yes-votes proposal))
        (no (get no-votes proposal))
        (passed (> yes no))
      )
      (map-set proposals
        { proposal-id: proposal-id }
        (merge proposal { executed: true, passed: passed })
      )
      (ok passed)
    )
  )
)

;; ============================================================
;; Read-Only: Getters
;; ============================================================

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

(define-read-only (get-member-profile (member principal))
  (map-get? member-profiles { member: member })
)

(define-read-only (get-member-vote (proposal-id uint) (voter principal))
  (map-get? member-votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-member-influence (member principal))
  (ok (compute-influence member))
)

(define-read-only (get-proposal-count)
  (var-get proposal-nonce)
)

(define-read-only (get-vote-cost (votes uint))
  (ok (quadratic-cost votes))
)
