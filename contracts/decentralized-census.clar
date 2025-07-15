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

(define-data-var census-active bool false)
(define-data-var total-participants uint u0)
(define-data-var census-round uint u1)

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

(define-public (start-census)
  (begin
    (asserts! (or (is-eq tx-sender contract-owner) (is-admin tx-sender)) err-owner-only)
    (var-set census-active true)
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
