;; title: cycling_club_race_registration
;; version: 1.0.0
;; summary: Smart contract for Cycling Club Race Registration

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-RACE-NOT-FOUND u404)
(define-constant ERR-ALREADY-REGISTERED u409)
(define-constant ERR-RACE-FULL u410)
(define-constant ERR-INVALID-REGISTRATION u422)

(define-data-var race-counter uint u0)
(define-data-var total-races uint u0)

(define-map races
  {race-id: uint}
  {
    name: (string-ascii 100),
    date: uint,
    max-participants: uint,
    current-participants: uint,
    registration-fee: uint,
    organizer: principal,
    created-at: uint
  }
)

(define-map registrations
  {race-id: uint, participant: principal}
  {
    registration-time: uint,
    bib-number: uint,
    paid: bool
  }
)

(define-map participant-count
  {race-id: uint}
  {count: uint}
)

(define-public (create-race (name (string-ascii 100)) (date uint) (max-participants uint) (fee uint))
  (let (
    (race-id (var-get race-counter))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (asserts! (> max-participants u0) (err ERR-INVALID-REGISTRATION))
    (map-set races
      {race-id: race-id}
      {
        name: name,
        date: date,
        max-participants: max-participants,
        current-participants: u0,
        registration-fee: fee,
        organizer: tx-sender,
        created-at: burn-block-height
      }
    )
    (map-set participant-count {race-id: race-id} {count: u0})
    (var-set race-counter (+ race-id u1))
    (var-set total-races (+ (var-get total-races) u1))
    (ok race-id)
  )
)

(define-public (register-participant (race-id uint) (bib-number uint))
  (let (
    (race (map-get? races {race-id: race-id}))
    (existing (map-get? registrations {race-id: race-id, participant: tx-sender}))
    (current-count (map-get? participant-count {race-id: race-id}))
  )
    (asserts! (is-some race) (err ERR-RACE-NOT-FOUND))
    (asserts! (is-none existing) (err ERR-ALREADY-REGISTERED))
    (let (
      (race-data (unwrap! race (err ERR-RACE-NOT-FOUND)))
      (count-data (unwrap! current-count (err ERR-INVALID-REGISTRATION)))
    )
      (asserts! (< (get count count-data) (get max-participants race-data)) (err ERR-RACE-FULL))
      (map-set registrations
        {race-id: race-id, participant: tx-sender}
        {
          registration-time: burn-block-height,
          bib-number: bib-number,
          paid: false
        }
      )
      (map-set participant-count
        {race-id: race-id}
        {count: (+ (get count count-data) u1)}
      )
      (ok true)
    )
  )
)

(define-public (confirm-payment (race-id uint) (participant principal))
  (let (
    (reg (map-get? registrations {race-id: race-id, participant: participant}))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (asserts! (is-some reg) (err ERR-RACE-NOT-FOUND))
    (let (
      (reg-data (unwrap! reg (err ERR-RACE-NOT-FOUND)))
    )
      (map-set registrations
        {race-id: race-id, participant: participant}
        {
          registration-time: (get registration-time reg-data),
          bib-number: (get bib-number reg-data),
          paid: true
        }
      )
      (ok true)
    )
  )
)

(define-read-only (get-race (race-id uint))
  (map-get? races {race-id: race-id})
)

(define-read-only (get-registration (race-id uint) (participant principal))
  (map-get? registrations {race-id: race-id, participant: participant})
)

(define-read-only (get-race-participants-count (race-id uint))
  (map-get? participant-count {race-id: race-id})
)
