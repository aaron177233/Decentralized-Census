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

(define-data-var census-active bool false)
(define-data-var total-participants uint u0)
(define-data-var census-round uint u1)
(define-data-var total-reward-pool uint u0)
(define-data-var base-reward-amount uint u1000000)
(define-data-var verification-bonus uint u500000)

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
  )
    (if is-verified
      (+ base-reward bonus)
      base-reward
    )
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