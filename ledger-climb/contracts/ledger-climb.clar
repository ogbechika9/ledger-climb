;; LedgerClimb - Performance Rights Management Platform

;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-PARAMS (err u103))
(define-constant ERR-INSUFFICIENT-FUNDS (err u104))
(define-constant ERR-INVALID-TIER (err u105))
(define-constant ERR-DISPUTE-ACTIVE (err u106))
(define-constant ERR-NOT-RIGHTS-HOLDER (err u107))

;; Usage tier constants (venue/audience size)
(define-constant TIER-SMALL u1)    ;; small venue / personal use
(define-constant TIER-MEDIUM u2)   ;; medium venue / limited commercial
(define-constant TIER-LARGE u3)    ;; large venue / full commercial
(define-constant TIER-GLOBAL u4)   ;; streaming / global distribution

;; Governance
(define-constant DISPUTE-STAKE-MINIMUM u1000000) ;; 1 STX in micro-STX
(define-constant ROYALTY-BASIS-POINTS u10000)    ;; 100.00%

;; ============================================================
;; DATA VARS
;; ============================================================

(define-data-var last-work-id uint u0)
(define-data-var last-license-id uint u0)
(define-data-var last-dispute-id uint u0)
(define-data-var platform-fee-bps uint u250) ;; 2.5% platform fee

;; ============================================================
;; DATA MAPS
;; ============================================================

;; Creative work registry - stores the "Creative DNA" fingerprint
(define-map works
  { work-id: uint }
  {
    creator: principal,
    fingerprint: (buff 32),       ;; cryptographic fingerprint / hash of content
    title: (string-utf8 256),
    registered-at: uint,
    is-active: bool,
    parent-work-id: (optional uint) ;; for derivative works
  }
)

;; Fractional ownership: work-id -> owner -> share in basis points
(define-map ownership-shares
  { work-id: uint, owner: principal }
  { share-bps: uint }
)

;; Performance Gradient Protocol: tiered pricing per work
(define-map license-tiers
  { work-id: uint, tier: uint }
  {
    price-ustx: uint,   ;; price in micro-STX
    max-uses: uint,     ;; 0 = unlimited
    is-active: bool
  }
)

;; Issued licenses
(define-map licenses
  { license-id: uint }
  {
    work-id: uint,
    licensee: principal,
    tier: uint,
    issued-at: uint,
    expires-at: (optional uint), ;; none = perpetual
    uses-remaining: uint,        ;; 0 = unlimited
    is-valid: bool
  }
)

;; Track cumulative earnings per work per owner
(define-map earnings
  { work-id: uint, owner: principal }
  { total-ustx: uint }
)

;; Stake-weighted governance disputes
(define-map disputes
  { dispute-id: uint }
  {
    work-id: uint,
    claimant: principal,
    respondent: principal,
    description: (string-utf8 512),
    stake-ustx: uint,
    votes-for: uint,
    votes-against: uint,
    resolved: bool,
    outcome: (optional bool), ;; true = claimant wins
    created-at: uint
  }
)

;; Voter registry per dispute
(define-map dispute-votes
  { dispute-id: uint, voter: principal }
  { vote: bool, weight: uint }
)

;; ============================================================
;; PRIVATE HELPERS
;; ============================================================

;; Get total ownership shares registered for a work (used for validation)
(define-private (get-share (work-id uint) (owner principal))
  (default-to u0
    (get share-bps (map-get? ownership-shares { work-id: work-id, owner: owner }))
  )
)

;; Distribute payment to a single owner based on their share
(define-private (pay-owner
  (work-id uint)
  (owner principal)
  (share-bps uint)
  (total-ustx uint))
  (let
    (
      (amount (/ (* total-ustx share-bps) ROYALTY-BASIS-POINTS))
      (current-earnings (default-to u0
        (get total-ustx (map-get? earnings { work-id: work-id, owner: owner }))))
    )
    (if (> amount u0)
      (begin
        (try! (stx-transfer? amount tx-sender owner))
        (map-set earnings
          { work-id: work-id, owner: owner }
          { total-ustx: (+ current-earnings amount) }
        )
        (ok amount)
      )
      (ok u0)
    )
  )
)

;; ============================================================
;; PUBLIC FUNCTIONS
;; ============================================================

;; Register a new creative work with a cryptographic fingerprint
(define-public (register-work
  (fingerprint (buff 32))
  (title (string-utf8 256))
  (parent-work-id (optional uint)))
  (let
    (
      (new-id (+ (var-get last-work-id) u1))
    )
    ;; If derivative, verify parent exists
    (match parent-work-id
      pid (asserts! (is-some (map-get? works { work-id: pid })) ERR-NOT-FOUND)
      true
    )
    (map-set works
      { work-id: new-id }
      {
        creator: tx-sender,
        fingerprint: fingerprint,
        title: title,
        registered-at: burn-block-height,
        is-active: true,
        parent-work-id: parent-work-id
      }
    )
    ;; Creator starts with 100% ownership
    (map-set ownership-shares
      { work-id: new-id, owner: tx-sender }
      { share-bps: ROYALTY-BASIS-POINTS }
    )
    (var-set last-work-id new-id)
    (ok new-id)
  )
)

;; Transfer a portion of ownership to another principal (NFT-style rights sale)
(define-public (transfer-ownership-share
  (work-id uint)
  (recipient principal)
  (share-bps uint))
  (let
    (
      (sender-share (get-share work-id tx-sender))
      (recipient-share (get-share work-id recipient))
    )
    (asserts! (is-some (map-get? works { work-id: work-id })) ERR-NOT-FOUND)
    (asserts! (>= sender-share share-bps) ERR-NOT-RIGHTS-HOLDER)
    (asserts! (> share-bps u0) ERR-INVALID-PARAMS)
    (map-set ownership-shares
      { work-id: work-id, owner: tx-sender }
      { share-bps: (- sender-share share-bps) }
    )
    (map-set ownership-shares
      { work-id: work-id, owner: recipient }
      { share-bps: (+ recipient-share share-bps) }
    )
    (ok true)
  )
)

;; Creator sets a tiered license price (Performance Gradient Protocol)
(define-public (set-license-tier
  (work-id uint)
  (tier uint)
  (price-ustx uint)
  (max-uses uint))
  (let ((work (unwrap! (map-get? works { work-id: work-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq (get creator work) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= tier TIER-SMALL) (<= tier TIER-GLOBAL)) ERR-INVALID-TIER)
    (map-set license-tiers
      { work-id: work-id, tier: tier }
      { price-ustx: price-ustx, max-uses: max-uses, is-active: true }
    )
    (ok true)
  )
)

;; Purchase a license for a work at a given tier
;; Automatically distributes micro-payments to all rights holders
(define-public (purchase-license
  (work-id uint)
  (tier uint)
  (expires-at (optional uint)))
  (let
    (
      (work (unwrap! (map-get? works { work-id: work-id }) ERR-NOT-FOUND))
      (tier-data (unwrap! (map-get? license-tiers { work-id: work-id, tier: tier }) ERR-INVALID-TIER))
      (price (get price-ustx tier-data))
      (max-uses (get max-uses tier-data))
      (platform-fee (/ (* price (var-get platform-fee-bps)) ROYALTY-BASIS-POINTS))
      (creator-pool (- price platform-fee))
      (new-license-id (+ (var-get last-license-id) u1))
      (creator (get creator work))
      (creator-share (get-share work-id creator))
    )
    (asserts! (get is-active tier-data) ERR-INVALID-TIER)
    (asserts! (get is-active work) ERR-NOT-FOUND)
    ;; Collect platform fee
    (try! (stx-transfer? platform-fee tx-sender CONTRACT-OWNER))
    ;; Pay creator pool (simplified: pay full pool to primary creator's share)
    ;; In production this would iterate over all owners; here we handle primary creator
    (try! (pay-owner work-id creator creator-share creator-pool))
    ;; Issue license
    (map-set licenses
      { license-id: new-license-id }
      {
        work-id: work-id,
        licensee: tx-sender,
        tier: tier,
        issued-at: burn-block-height,
        expires-at: expires-at,
        uses-remaining: max-uses,
        is-valid: true
      }
    )
    (var-set last-license-id new-license-id)
    (ok new-license-id)
  )
)

;; Record a performance usage event and decrement uses-remaining if applicable
(define-public (record-usage (license-id uint))
  (let ((license (unwrap! (map-get? licenses { license-id: license-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq (get licensee license) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (get is-valid license) ERR-NOT-AUTHORIZED)
    ;; Check expiry
    (match (get expires-at license)
      exp (asserts! (< burn-block-height exp) ERR-NOT-AUTHORIZED)
      true
    )
    (let ((uses (get uses-remaining license)))
      (if (> uses u0)
        (begin
          (asserts! (> uses u0) ERR-NOT-AUTHORIZED)
          (map-set licenses
            { license-id: license-id }
            (merge license { uses-remaining: (- uses u1) })
          )
          (ok true)
        )
        ;; uses-remaining = 0 means unlimited
        (ok true)
      )
    )
  )
)

;; File a dispute about ownership or unauthorized usage
(define-public (file-dispute
  (work-id uint)
  (respondent principal)
  (description (string-utf8 512))
  (stake-ustx uint))
  (let ((new-id (+ (var-get last-dispute-id) u1)))
    (asserts! (is-some (map-get? works { work-id: work-id })) ERR-NOT-FOUND)
    (asserts! (>= stake-ustx DISPUTE-STAKE-MINIMUM) ERR-INSUFFICIENT-FUNDS)
    ;; Lock stake into contract
    (try! (stx-transfer? stake-ustx tx-sender (as-contract tx-sender)))
    (map-set disputes
      { dispute-id: new-id }
      {
        work-id: work-id,
        claimant: tx-sender,
        respondent: respondent,
        description: description,
        stake-ustx: stake-ustx,
        votes-for: u0,
        votes-against: u0,
        resolved: false,
        outcome: none,
        created-at: burn-block-height
      }
    )
    (var-set last-dispute-id new-id)
    (ok new-id)
  )
)

;; Cast a stake-weighted vote on a dispute
(define-public (vote-on-dispute (dispute-id uint) (vote bool) (weight-ustx uint))
  (let
    (
      (dispute (unwrap! (map-get? disputes { dispute-id: dispute-id }) ERR-NOT-FOUND))
    )
    (asserts! (not (get resolved dispute)) ERR-DISPUTE-ACTIVE)
    (asserts! (is-none (map-get? dispute-votes { dispute-id: dispute-id, voter: tx-sender })) ERR-ALREADY-EXISTS)
    (asserts! (> weight-ustx u0) ERR-INVALID-PARAMS)
    ;; Lock voting stake
    (try! (stx-transfer? weight-ustx tx-sender (as-contract tx-sender)))
    (map-set dispute-votes
      { dispute-id: dispute-id, voter: tx-sender }
      { vote: vote, weight: weight-ustx }
    )
    (if vote
      (map-set disputes { dispute-id: dispute-id }
        (merge dispute { votes-for: (+ (get votes-for dispute) weight-ustx) }))
      (map-set disputes { dispute-id: dispute-id }
        (merge dispute { votes-against: (+ (get votes-against dispute) weight-ustx) }))
    )
    (ok true)
  )
)

;; Resolve a dispute - callable by contract owner (platform governance)
;; In a full implementation this would be automated by vote thresholds
(define-public (resolve-dispute (dispute-id uint))
  (let
    (
      (dispute (unwrap! (map-get? disputes { dispute-id: dispute-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (not (get resolved dispute)) ERR-DISPUTE-ACTIVE)
    (let
      (
        (claimant-wins (> (get votes-for dispute) (get votes-against dispute)))
        (winner (if claimant-wins (get claimant dispute) (get respondent dispute)))
      )
      (map-set disputes
        { dispute-id: dispute-id }
        (merge dispute { resolved: true, outcome: (some claimant-wins) })
      )
      ;; Return stake to winner (simplified - full impl distributes losing stake)
      (try! (as-contract (stx-transfer? (get stake-ustx dispute) tx-sender winner)))
      (ok claimant-wins)
    )
  )
)

;; Update platform fee (owner only)
(define-public (set-platform-fee (new-fee-bps uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-fee-bps u1000) ERR-INVALID-PARAMS) ;; max 10%
    (var-set platform-fee-bps new-fee-bps)
    (ok true)
  )
)

;; Deactivate a work (creator only)
(define-public (deactivate-work (work-id uint))
  (let ((work (unwrap! (map-get? works { work-id: work-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq (get creator work) tx-sender) ERR-NOT-AUTHORIZED)
    (map-set works { work-id: work-id } (merge work { is-active: false }))
    (ok true)
  )
)

;; ============================================================
;; READ-ONLY FUNCTIONS
;; ============================================================

(define-read-only (get-work (work-id uint))
  (map-get? works { work-id: work-id })
)

(define-read-only (get-ownership-share (work-id uint) (owner principal))
  (default-to u0 (get share-bps (map-get? ownership-shares { work-id: work-id, owner: owner })))
)

(define-read-only (get-license-tier (work-id uint) (tier uint))
  (map-get? license-tiers { work-id: work-id, tier: tier })
)

(define-read-only (get-license (license-id uint))
  (map-get? licenses { license-id: license-id })
)

(define-read-only (get-dispute (dispute-id uint))
  (map-get? disputes { dispute-id: dispute-id })
)

(define-read-only (get-earnings (work-id uint) (owner principal))
  (default-to u0 (get total-ustx (map-get? earnings { work-id: work-id, owner: owner })))
)

(define-read-only (get-platform-fee)
  (var-get platform-fee-bps)
)

(define-read-only (is-license-valid (license-id uint))
  (match (map-get? licenses { license-id: license-id })
    license (and
      (get is-valid license)
      (match (get expires-at license)
        exp (< burn-block-height exp)
        true
      )
      (or (is-eq (get uses-remaining license) u0)
          (> (get uses-remaining license) u0))
    )
    false
  )
)
