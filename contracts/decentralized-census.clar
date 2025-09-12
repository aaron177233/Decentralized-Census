;; Decentralized Census Smart Contract
;; A blockchain-based census system with data validation and verification

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-data (err u103))
(define-constant err-census-not-active (err u104))
(define-constant err-already-submitted (err u105))
(define-constant err-invalid-age (err u106))
(define-constant err-invalid-location (err u107))
(define-constant err-insufficient-funds (err u108))
(define-constant err-reward-already-claimed (err u109))
(define-constant err-no-reward-available (err u110))
(define-constant err-invalid-reward-amount (err u111))
(define-constant err-insufficient-reputation (err u112))
(define-constant err-invalid-score (err u113))

(define-data-var census-active bool false)
(define-data-var total-participants uint u0)
(define-data-var census-round uint u1)
(define-data-var total-reward-pool uint u0)
(define-data-var base-reward-amount uint u1000000)
(define-data-var verification-bonus uint u500000)
(define-data-var reputation-threshold uint u75)
(define-data-var max-reputation-score uint u100)

(define-map participants
  { participant: principal }
  {
    age: uint,
    location: (string-ascii 50),
    occupation: (string-ascii 50),
    education-level: (string-ascii 30),
    household-size: uint,
    submission-height: uint,
    census-round: uint,
    verified: bool
  }
)

(define-map census-statistics
  { census-round: uint }
  {
    total-count: uint,
    avg-age: uint,
    avg-household-size: uint,
    most-common-location: (string-ascii 50),
    most-common-occupation: (string-ascii 50),
    completion-date: uint
  }
)

(define-map location-counts
  { location: (string-ascii 50), census-round: uint }
  { count: uint }
)

(define-map occupation-counts
  { occupation: (string-ascii 50), census-round: uint }
  { count: uint }
)

(define-map age-groups
  { age-group: (string-ascii 20), census-round: uint }
  { count: uint }
)

(define-map admin-list
  { admin: principal }
  { authorized: bool }
)

(define-map reward-claims
  { participant: principal, census-round: uint }
  { claimed: bool, amount: uint, claim-height: uint }
)

(define-map census-reward-pools
  { census-round: uint }
  { total-pool: uint, base-reward: uint, verification-bonus: uint, distributed: uint }
)

(define-map reputation-scores
  { participant: principal }
  { 
    total-score: uint, 
    submissions-count: uint, 
    verifications-count: uint,
    consistency-score: uint,
    last-updated: uint,
    trust-tier: (string-ascii 20)
  }
)

(define-map reputation-history
  { participant: principal, census-round: uint }
  { 
    submission-score: uint,
    verification-bonus-score: uint,
    consistency-bonus: uint,
    total-round-score: uint
  }
)

(define-map trust-tiers
  { tier-name: (string-ascii 20) }
  { min-score: uint, max-score: uint, reward-multiplier: uint }
)

(define-read-only (get-participant (participant principal))
  (map-get? participants { participant: participant })
)

(define-read-only (get-census-statistics (round uint))
  (map-get? census-statistics { census-round: round })
)

(define-read-only (get-location-count (location (string-ascii 50)) (round uint))
  (default-to u0 (get count (map-get? location-counts { location: location, census-round: round })))
)

(define-read-only (get-occupation-count (occupation (string-ascii 50)) (round uint))
  (default-to u0 (get count (map-get? occupation-counts { occupation: occupation, census-round: round })))
)

(define-read-only (get-age-group-count (age-group (string-ascii 20)) (round uint))
  (default-to u0 (get count (map-get? age-groups { age-group: age-group, census-round: round })))
)

(define-read-only (is-census-active)
  (var-get census-active)
)

(define-read-only (get-total-participants)
  (var-get total-participants)
)

(define-read-only (get-current-census-round)
  (var-get census-round)
)

(define-read-only (is-admin (user principal))
  (default-to false (get authorized (map-get? admin-list { admin: user })))
)

(define-read-only (has-participant-submitted (participant principal))
  (match (map-get? participants { participant: participant })
    entry (is-eq (get census-round entry) (var-get census-round))
    false
  )
)

(define-read-only (get-reward-pool-info (round uint))
  (map-get? census-reward-pools { census-round: round })
)

(define-read-only (get-reward-claim (participant principal) (round uint))
  (map-get? reward-claims { participant: participant, census-round: round })
)

(define-read-only (get-total-reward-pool)
  (var-get total-reward-pool)
)

(define-read-only (get-base-reward-amount)
  (var-get base-reward-amount)
)

(define-read-only (get-verification-bonus)
  (var-get verification-bonus)
)

(define-read-only (has-claimed-reward (participant principal) (round uint))
  (default-to false (get claimed (map-get? reward-claims { participant: participant, census-round: round })))
)

(define-read-only (get-reputation-score (participant principal))
  (map-get? reputation-scores { participant: participant })
)

(define-read-only (get-reputation-history (participant principal) (round uint))
  (map-get? reputation-history { participant: participant, census-round: round })
)

(define-read-only (get-trust-tier-info (tier-name (string-ascii 20)))
  (map-get? trust-tiers { tier-name: tier-name })
)

(define-read-only (get-participant-trust-tier (participant principal))
  (match (map-get? reputation-scores { participant: participant })
    rep-data (get trust-tier rep-data)
    "newcomer"
  )
)

(define-read-only (get-reputation-threshold)
  (var-get reputation-threshold)
)

(define-read-only (is-trusted-participant (participant principal))
  (let (
    (rep-data (map-get? reputation-scores { participant: participant }))
  )
    (match rep-data
      data (>= (get total-score data) (var-get reputation-threshold))
      false
    )
  )
)

(define-private (validate-age (age uint))
  (and (>= age u0) (<= age u150))
)

(define-private (validate-location (location (string-ascii 50)))
  (> (len location) u0)
)

(define-private (validate-household-size (size uint))
  (and (>= size u1) (<= size u20))
)

(define-private (get-age-group (age uint))
  (if (<= age u18)
    "0-18"
    (if (<= age u30)
      "19-30"
      (if (<= age u45)
        "31-45"
        (if (<= age u60)
          "46-60"
          "60+"
        )
      )
    )
  )
)

(define-private (increment-location-count (location (string-ascii 50)))
  (let (
    (current-round (var-get census-round))
    (current-count (get-location-count location current-round))
  )
    (map-set location-counts
      { location: location, census-round: current-round }
      { count: (+ current-count u1) }
    )
  )
)

(define-private (increment-occupation-count (occupation (string-ascii 50)))
  (let (
    (current-round (var-get census-round))
    (current-count (get-occupation-count occupation current-round))
  )
    (map-set occupation-counts
      { occupation: occupation, census-round: current-round }
      { count: (+ current-count u1) }
    )
  )
)

(define-private (increment-age-group-count (age uint))
  (let (
    (age-group (get-age-group age))
    (current-round (var-get census-round))
    (current-count (get-age-group-count age-group current-round))
  )
    (map-set age-groups
      { age-group: age-group, census-round: current-round }
      { count: (+ current-count u1) }
    )
  )
)

(define-private (calculate-participant-reward (participant principal))
  (let (
    (participant-data (unwrap! (map-get? participants { participant: participant }) u0))
    (is-verified (get verified participant-data))
    (base-reward (var-get base-reward-amount))
    (bonus (var-get verification-bonus))
    (rep-multiplier (get-reputation-reward-multiplier participant))
  )
    (let (
      (basic-reward (if is-verified (+ base-reward bonus) base-reward))
    )
      (/ (* basic-reward rep-multiplier) u100)
    )
  )
)

(define-private (get-reputation-reward-multiplier (participant principal))
  (let (
    (trust-tier (get-participant-trust-tier participant))
  )
    (match (map-get? trust-tiers { tier-name: trust-tier })
      tier-data (get reward-multiplier tier-data)
      u100
    )
  )
)

(define-private (calculate-submission-score (age uint) (household-size uint))
  (let (
    (age-score (if (and (>= age u18) (<= age u80)) u15 u10))
    (household-score (if (and (>= household-size u1) (<= household-size u8)) u10 u5))
  )
    (+ age-score household-score)
  )
)

(define-private (determine-trust-tier (total-score uint))
  (if (>= total-score u90)
    "champion"
    (if (>= total-score u75)
      "veteran"
      (if (>= total-score u50)
        "trusted"
        (if (>= total-score u25)
          "regular"
          "newcomer"
        )
      )
    )
  )
)

(define-private (update-participant-reputation (participant principal))
  (let (
    (current-round (var-get census-round))
    (participant-data (unwrap! (map-get? participants { participant: participant }) false))
    (is-verified (get verified participant-data))
    (age (get age participant-data))
    (household-size (get household-size participant-data))
    (base-score (calculate-submission-score age household-size))
    (verification-bonus-score (if is-verified u15 u0))
    (total-round-score (+ base-score verification-bonus-score))
  )
    (let (
      (current-rep (default-to 
        { total-score: u0, submissions-count: u0, verifications-count: u0, 
          consistency-score: u0, last-updated: u0, trust-tier: "newcomer" }
        (map-get? reputation-scores { participant: participant })
      ))
      (new-total-score (+ (get total-score current-rep) total-round-score))
      (new-submissions (+ (get submissions-count current-rep) u1))
      (new-verifications (if is-verified (+ (get verifications-count current-rep) u1) (get verifications-count current-rep)))
      (consistency-bonus (calculate-consistency-bonus participant current-round))
      (final-score (+ new-total-score consistency-bonus))
      (new-tier (determine-trust-tier final-score))
    )
      (map-set reputation-scores
        { participant: participant }
        {
          total-score: final-score,
          submissions-count: new-submissions,
          verifications-count: new-verifications,
          consistency-score: consistency-bonus,
          last-updated: stacks-block-height,
          trust-tier: new-tier
        }
      )
      (map-set reputation-history
        { participant: participant, census-round: current-round }
        {
          submission-score: base-score,
          verification-bonus-score: verification-bonus-score,
          consistency-bonus: consistency-bonus,
          total-round-score: (+ total-round-score consistency-bonus)
        }
      )
      true
    )
  )
)

(define-private (calculate-consistency-bonus (participant principal) (current-round uint))
  (if (> current-round u1)
    (let (
      (previous-round (- current-round u1))
      (previous-history (map-get? reputation-history { participant: participant, census-round: previous-round }))
    )
      (match previous-history
        history u5
        u0
      )
    )
    u0
  )
)

(define-public (start-census)
  (begin
    (asserts! (or (is-eq tx-sender contract-owner) (is-admin tx-sender)) err-owner-only)
    (var-set census-active true)
    (map-set census-reward-pools
      { census-round: (var-get census-round) }
      {
        total-pool: (var-get total-reward-pool),
        base-reward: (var-get base-reward-amount),
        verification-bonus: (var-get verification-bonus),
        distributed: u0
      }
    )
    (unwrap-panic (initialize-trust-tiers))
    (ok true)
  )
)

(define-public (end-census)
  (begin
    (asserts! (or (is-eq tx-sender contract-owner) (is-admin tx-sender)) err-owner-only)
    (var-set census-active false)
    (unwrap-panic (finalize-census-statistics))
    (var-set census-round (+ (var-get census-round) u1))
    (var-set total-participants u0)
    (ok true)
  )
)

(define-public (add-admin (new-admin principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set admin-list { admin: new-admin } { authorized: true })
    (ok true)
  )
)

(define-public (remove-admin (admin principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set admin-list { admin: admin } { authorized: false })
    (ok true)
  )
)

(define-public (submit-census-data 
  (age uint)
  (location (string-ascii 50))
  (occupation (string-ascii 50))
  (education-level (string-ascii 30))
  (household-size uint)
)
  (begin
    (asserts! (var-get census-active) err-census-not-active)
    (asserts! (not (has-participant-submitted tx-sender)) err-already-submitted)
    (asserts! (validate-age age) err-invalid-age)
    (asserts! (validate-location location) err-invalid-location)
    (asserts! (validate-household-size household-size) err-invalid-data)
    
    (map-set participants
      { participant: tx-sender }
      {
        age: age,
        location: location,
        occupation: occupation,
        education-level: education-level,
        household-size: household-size,
        submission-height: stacks-block-height,
        census-round: (var-get census-round),
        verified: false
      }
    )
    
    (increment-location-count location)
    (increment-occupation-count occupation)
    (increment-age-group-count age)
    (var-set total-participants (+ (var-get total-participants) u1))
    (update-participant-reputation tx-sender)
    
    (ok true)
  )
)

(define-public (verify-participant (participant principal))
  (begin
    (asserts! (or (is-eq tx-sender contract-owner) (is-admin tx-sender)) err-owner-only)
    (match (map-get? participants { participant: participant })
      entry (begin
        (map-set participants
          { participant: participant }
          (merge entry { verified: true })
        )
        (ok true)
      )
      err-not-found
    )
  )
)

(define-public (update-census-data 
  (age uint)
  (location (string-ascii 50))
  (occupation (string-ascii 50))
  (education-level (string-ascii 30))
  (household-size uint)
)
  (begin
    (asserts! (var-get census-active) err-census-not-active)
    (asserts! (has-participant-submitted tx-sender) err-not-found)
    (asserts! (validate-age age) err-invalid-age)
    (asserts! (validate-location location) err-invalid-location)
    (asserts! (validate-household-size household-size) err-invalid-data)
    
    (map-set participants
      { participant: tx-sender }
      {
        age: age,
        location: location,
        occupation: occupation,
        education-level: education-level,
        household-size: household-size,
        submission-height: stacks-block-height,
        census-round: (var-get census-round),
        verified: false
      }
    )
    
    (ok true)
  )
)

(define-private (finalize-census-statistics)
  (let (
    (total-count (var-get total-participants))
  )
    (map-set census-statistics
      { census-round: (var-get census-round) }
      {
        total-count: total-count,
        avg-age: u0,
        avg-household-size: u0,
        most-common-location: "",
        most-common-occupation: "",
        completion-date: stacks-block-height
      }
    )
    (ok true)
  )
)

(define-public (get-participant-verification-status (participant principal))
  (match (map-get? participants { participant: participant })
    entry (ok (get verified entry))
    err-not-found
  )
)

(define-read-only (get-contract-info)
  {
    owner: contract-owner,
    census-active: (var-get census-active),
    total-participants: (var-get total-participants),
    current-round: (var-get census-round)
  }
)

(define-public (set-reward-amounts (base-reward uint) (bonus uint))
  (begin
    (asserts! (or (is-eq tx-sender contract-owner) (is-admin tx-sender)) err-owner-only)
    (asserts! (> base-reward u0) err-invalid-reward-amount)
    (var-set base-reward-amount base-reward)
    (var-set verification-bonus bonus)
    (ok true)
  )
)

(define-public (fund-reward-pool (amount uint))
  (begin
    (asserts! (or (is-eq tx-sender contract-owner) (is-admin tx-sender)) err-owner-only)
    (asserts! (> amount u0) err-invalid-reward-amount)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set total-reward-pool (+ (var-get total-reward-pool) amount))
    (ok true)
  )
)

(define-public (claim-reward (census-round-to-claim uint))
  (let (
    (participant tx-sender)
    (current-round (var-get census-round))
    (participant-data (unwrap! (map-get? participants { participant: participant }) err-not-found))
    (reward-amount (calculate-participant-reward participant))
    (already-claimed (has-claimed-reward participant census-round-to-claim))
  )
    (asserts! (< census-round-to-claim current-round) err-census-not-active)
    (asserts! (is-eq (get census-round participant-data) census-round-to-claim) err-not-found)
    (asserts! (not already-claimed) err-reward-already-claimed)
    (asserts! (>= (var-get total-reward-pool) reward-amount) err-insufficient-funds)
    
    (try! (as-contract (stx-transfer? reward-amount tx-sender participant)))
    (var-set total-reward-pool (- (var-get total-reward-pool) reward-amount))
    
    (map-set reward-claims
      { participant: participant, census-round: census-round-to-claim }
      { claimed: true, amount: reward-amount, claim-height: stacks-block-height }
    )
    
    (ok reward-amount)
  )
)

(define-public (withdraw-unused-funds (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (>= (var-get total-reward-pool) amount) err-insufficient-funds)
    (try! (as-contract (stx-transfer? amount tx-sender contract-owner)))
    (var-set total-reward-pool (- (var-get total-reward-pool) amount))
    (ok true)
  )
)

(define-public (batch-verify-participants (participants-list (list 50 principal)))
  (begin
    (asserts! (or (is-eq tx-sender contract-owner) (is-admin tx-sender)) err-owner-only)
    (ok (map verify-single-participant participants-list))
  )
)

(define-private (verify-single-participant (participant principal))
  (match (map-get? participants { participant: participant })
    entry (begin
      (map-set participants
        { participant: participant }
        (merge entry { verified: true })
      )
      true
    )
    false
  )
)

(define-private (initialize-trust-tiers)
  (begin
    (map-set trust-tiers { tier-name: "newcomer" } { min-score: u0, max-score: u24, reward-multiplier: u100 })
    (map-set trust-tiers { tier-name: "regular" } { min-score: u25, max-score: u49, reward-multiplier: u110 })
    (map-set trust-tiers { tier-name: "trusted" } { min-score: u50, max-score: u74, reward-multiplier: u125 })
    (map-set trust-tiers { tier-name: "veteran" } { min-score: u75, max-score: u89, reward-multiplier: u150 })
    (map-set trust-tiers { tier-name: "champion" } { min-score: u90, max-score: u100, reward-multiplier: u200 })
    (ok true)
  )
)

(define-public (set-reputation-threshold (new-threshold uint))
  (begin
    (asserts! (or (is-eq tx-sender contract-owner) (is-admin tx-sender)) err-owner-only)
    (asserts! (and (>= new-threshold u0) (<= new-threshold u100)) err-invalid-score)
    (var-set reputation-threshold new-threshold)
    (ok true)
  )
)

(define-public (adjust-trust-tier (tier-name (string-ascii 20)) (min-score uint) (max-score uint) (multiplier uint))
  (begin
    (asserts! (or (is-eq tx-sender contract-owner) (is-admin tx-sender)) err-owner-only)
    (asserts! (> multiplier u0) err-invalid-score)
    (asserts! (<= min-score max-score) err-invalid-score)
    (map-set trust-tiers 
      { tier-name: tier-name }
      { min-score: min-score, max-score: max-score, reward-multiplier: multiplier }
    )
    (ok true)
  )
)

(define-public (recalculate-participant-tier (participant principal))
  (begin
    (asserts! (or (is-eq tx-sender contract-owner) (is-admin tx-sender)) err-owner-only)
    (match (map-get? reputation-scores { participant: participant })
      rep-data (let (
        (total-score (get total-score rep-data))
        (new-tier (determine-trust-tier total-score))
      )
        (map-set reputation-scores
          { participant: participant }
          (merge rep-data { trust-tier: new-tier })
        )
        (ok new-tier)
      )
      err-not-found
    )
  )
)

(define-public (get-top-participants (limit uint))
  (begin
    (asserts! (<= limit u100) err-invalid-data)
    (ok "Use reputation queries to access participant data")
  )
)

(define-public (reset-participant-reputation (participant principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-delete reputation-scores { participant: participant })
    (ok true)
  )
)

(define-read-only (get-weighted-location-count (location (string-ascii 50)) (round uint))
  (let (
    (base-count (get-location-count location round))
  )
    base-count
  )
)

(define-read-only (calculate-trust-score (participant principal))
  (match (map-get? reputation-scores { participant: participant })
    rep-data (let (
      (submissions (get submissions-count rep-data))
      (verifications (get verifications-count rep-data))
      (base-score (get total-score rep-data))
    )
      (if (> submissions u0)
        (let (
          (verification-rate (/ (* verifications u100) submissions))
          (bonus (if (>= verification-rate u80) u5 u0))
        )
          (+ base-score bonus)
        )
        base-score
      )
    )
    u0
  )
)