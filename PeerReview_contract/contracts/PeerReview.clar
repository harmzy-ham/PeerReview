;; title: PeerReview
;; version: 1.0.0
;; summary: Peer-review governance contract for decentralized academic validation
;; description: Enables token-staked reviewer participation and paper acceptance voting with oracle verification

;; traits
;;

;; token definitions
;;

;; constants
;;
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-PAPER-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-SUBMITTED (err u102))
(define-constant ERR-INSUFFICIENT-STAKE (err u103))
(define-constant ERR-ALREADY-STAKED (err u104))
(define-constant ERR-NOT-REVIEWER (err u105))
(define-constant ERR-ALREADY-VOTED (err u106))
(define-constant ERR-VOTING-ENDED (err u107))
(define-constant ERR-VOTING-ACTIVE (err u108))
(define-constant ERR-NOT-ORACLE (err u109))
(define-constant ERR-INVALID-STAKE (err u110))

;; Minimum stake required to become a reviewer (in microSTX)
(define-constant MIN-REVIEWER-STAKE u1000000)

;; Voting period in blocks
(define-constant VOTING-PERIOD u1440) ;; ~10 days at 10 min/block

;; data vars
;;
(define-data-var paper-id-nonce uint u0)
(define-data-var oracle-address (optional principal) none)

;; data maps
;;

;; Store paper submissions
(define-map papers
  { paper-id: uint }
  {
    author: principal,
    title: (string-ascii 256),
    ipfs-hash: (string-ascii 64),
    submitted-at: uint,
    voting-ends-at: uint,
    votes-for: uint,
    votes-against: uint,
    total-voting-power: uint,
    status: (string-ascii 20), ;; "pending", "accepted", "rejected", "verified"
    oracle-verified: bool
  }
)

;; Store reviewer stakes
(define-map reviewers
  { reviewer: principal }
  {
    stake-amount: uint,
    staked-at: uint,
    reputation: uint,
    papers-reviewed: uint
  }
)

;; Track votes per paper per reviewer
(define-map votes
  { paper-id: uint, reviewer: principal }
  {
    vote: bool, ;; true = accept, false = reject
    voting-power: uint,
    voted-at: uint
  }
)

;; Store reviewer stakes locked per paper
(define-map paper-reviewer-stakes
  { paper-id: uint, reviewer: principal }
  { stake-locked: uint }
)

;; public functions
;;

;; Submit a new paper for review
(define-public (submit-paper (title (string-ascii 256)) (ipfs-hash (string-ascii 64)))
  (let
    (
      (new-paper-id (+ (var-get paper-id-nonce) u1))
    )
    ;; Increment paper ID
    (var-set paper-id-nonce new-paper-id)

    ;; Store paper data
    (map-set papers
      { paper-id: new-paper-id }
      {
        author: tx-sender,
        title: title,
        ipfs-hash: ipfs-hash,
        submitted-at: stacks-block-height,
        voting-ends-at: (+ stacks-block-height VOTING-PERIOD),
        votes-for: u0,
        votes-against: u0,
        total-voting-power: u0,
        status: "pending",
        oracle-verified: false
      }
    )

    (ok new-paper-id)
  )
)

;; Stake tokens to become a reviewer
(define-public (stake-as-reviewer (amount uint))
  (let
    (
      (existing-reviewer (map-get? reviewers { reviewer: tx-sender }))
    )
    ;; Check minimum stake
    (asserts! (>= amount MIN-REVIEWER-STAKE) ERR-INSUFFICIENT-STAKE)

    ;; Check if already staked
    (asserts! (is-none existing-reviewer) ERR-ALREADY-STAKED)

    ;; Transfer stake to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))

    ;; Record reviewer
    (map-set reviewers
      { reviewer: tx-sender }
      {
        stake-amount: amount,
        staked-at: stacks-block-height,
        reputation: u100, ;; Start with base reputation
        papers-reviewed: u0
      }
    )

    (ok true)
  )
)

;; Add additional stake
(define-public (add-stake (amount uint))
  (let
    (
      (reviewer-data (unwrap! (map-get? reviewers { reviewer: tx-sender }) ERR-NOT-REVIEWER))
    )
    ;; Check valid amount
    (asserts! (> amount u0) ERR-INVALID-STAKE)

    ;; Transfer additional stake
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))

    ;; Update stake amount
    (map-set reviewers
      { reviewer: tx-sender }
      (merge reviewer-data { stake-amount: (+ (get stake-amount reviewer-data) amount) })
    )

    (ok true)
  )
)

;; Vote on a paper (true = accept, false = reject)
(define-public (vote-on-paper (paper-id uint) (accept bool))
  (let
    (
      (paper (unwrap! (map-get? papers { paper-id: paper-id }) ERR-PAPER-NOT-FOUND))
      (reviewer-data (unwrap! (map-get? reviewers { reviewer: tx-sender }) ERR-NOT-REVIEWER))
      (existing-vote (map-get? votes { paper-id: paper-id, reviewer: tx-sender }))
      (voting-power (calculate-voting-power (get stake-amount reviewer-data) (get reputation reviewer-data)))
    )
    ;; Check if already voted
    (asserts! (is-none existing-vote) ERR-ALREADY-VOTED)

    ;; Check if voting period is still active
    (asserts! (<= stacks-block-height (get voting-ends-at paper)) ERR-VOTING-ENDED)

    ;; Record vote
    (map-set votes
      { paper-id: paper-id, reviewer: tx-sender }
      {
        vote: accept,
        voting-power: voting-power,
        voted-at: stacks-block-height
      }
    )

    ;; Update paper vote counts
    (map-set papers
      { paper-id: paper-id }
      (merge paper {
        votes-for: (if accept (+ (get votes-for paper) voting-power) (get votes-for paper)),
        votes-against: (if accept (get votes-against paper) (+ (get votes-against paper) voting-power)),
        total-voting-power: (+ (get total-voting-power paper) voting-power)
      })
    )

    ;; Update reviewer stats
    (map-set reviewers
      { reviewer: tx-sender }
      (merge reviewer-data {
        papers-reviewed: (+ (get papers-reviewed reviewer-data) u1)
      })
    )

    (ok true)
  )
)

;; Finalize paper status after voting period
(define-public (finalize-paper (paper-id uint))
  (let
    (
      (paper (unwrap! (map-get? papers { paper-id: paper-id }) ERR-PAPER-NOT-FOUND))
      (acceptance-threshold (/ (get total-voting-power paper) u2)) ;; 50% threshold
    )
    ;; Check if voting period has ended
    (asserts! (> stacks-block-height (get voting-ends-at paper)) ERR-VOTING-ACTIVE)

    ;; Determine outcome
    (let
      (
        (new-status (if (> (get votes-for paper) acceptance-threshold) "accepted" "rejected"))
      )
      ;; Update paper status
      (map-set papers
        { paper-id: paper-id }
        (merge paper { status: new-status })
      )

      (ok new-status)
    )
  )
)

;; Oracle verification (only callable by designated oracle)
(define-public (oracle-verify-paper (paper-id uint) (verified bool))
  (let
    (
      (paper (unwrap! (map-get? papers { paper-id: paper-id }) ERR-PAPER-NOT-FOUND))
      (oracle (var-get oracle-address))
    )
    ;; Check if caller is the oracle
    (asserts! (is-eq (some tx-sender) oracle) ERR-NOT-ORACLE)

    ;; Update oracle verification status
    (map-set papers
      { paper-id: paper-id }
      (merge paper {
        oracle-verified: verified,
        status: (if verified "verified" (get status paper))
      })
    )

    (ok true)
  )
)

;; Unstake and withdraw (simplified - doesn't handle slashing)
(define-public (unstake)
  (let
    (
      (reviewer-data (unwrap! (map-get? reviewers { reviewer: tx-sender }) ERR-NOT-REVIEWER))
      (stake-amount (get stake-amount reviewer-data))
    )
    ;; Transfer stake back to reviewer
    (try! (as-contract (stx-transfer? stake-amount tx-sender tx-sender)))

    ;; Remove reviewer record
    (map-delete reviewers { reviewer: tx-sender })

    (ok stake-amount)
  )
)

;; Set oracle address (only contract owner)
(define-public (set-oracle (new-oracle principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set oracle-address (some new-oracle))
    (ok true)
  )
)

;; read only functions
;;

;; Get paper details
(define-read-only (get-paper (paper-id uint))
  (map-get? papers { paper-id: paper-id })
)

;; Get reviewer details
(define-read-only (get-reviewer (reviewer principal))
  (map-get? reviewers { reviewer: reviewer })
)

;; Get vote details
(define-read-only (get-vote (paper-id uint) (reviewer principal))
  (map-get? votes { paper-id: paper-id, reviewer: reviewer })
)

;; Get current paper ID
(define-read-only (get-current-paper-id)
  (ok (var-get paper-id-nonce))
)

;; Get oracle address
(define-read-only (get-oracle)
  (ok (var-get oracle-address))
)

;; Check if voting is active for a paper
(define-read-only (is-voting-active (paper-id uint))
  (match (map-get? papers { paper-id: paper-id })
    paper (ok (<= stacks-block-height (get voting-ends-at paper)))
    (err ERR-PAPER-NOT-FOUND)
  )
)

;; Get paper voting results
(define-read-only (get-voting-results (paper-id uint))
  (match (map-get? papers { paper-id: paper-id })
    paper (ok {
      votes-for: (get votes-for paper),
      votes-against: (get votes-against paper),
      total-voting-power: (get total-voting-power paper),
      status: (get status paper)
    })
    (err ERR-PAPER-NOT-FOUND)
  )
)

;; private functions
;;

;; Calculate voting power based on stake and reputation
(define-private (calculate-voting-power (stake uint) (reputation uint))
  ;; Simple formula: (stake / 1000000) * (reputation / 100)
  ;; This normalizes stake to STX units and reputation to a multiplier
  (/ (* (/ stake u1000000) reputation) u100)
)
