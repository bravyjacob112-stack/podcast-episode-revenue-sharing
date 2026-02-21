;; title: podcast_episode_revenue_sharing
;; version: 1.0.0
;; summary: Smart contract for Podcast Episode Revenue Sharing

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-SHARE (err u402))
(define-constant ERR-INSUFFICIENT-BALANCE (err u403))
(define-constant ERR-EPISODE-NOT-FOUND (err u405))
(define-constant ERR-ALREADY-CLAIMED (err u406))

(define-data-var next-episode-id uint u0)
(define-data-var platform-fee-percentage uint u5)

(define-map episodes
  { episode-id: uint }
  {
    title: (string-ascii 256),
    creator: principal,
    total-revenue: uint,
    released-at: uint,
    active: bool
  }
)

(define-map contributors
  { episode-id: uint, contributor: principal }
  {
    share-percentage: uint,
    amount-claimed: uint,
    is-guest: bool
  }
)

(define-map episode-revenue
  { episode-id: uint }
  {
    total-distributed: uint,
    remaining-balance: uint,
    last-updated: uint
  }
)

(define-map contributor-claims
  { episode-id: uint, contributor: principal }
  {
    claimed-at: uint,
    amount-claimed: uint
  }
)

(define-read-only (get-episode (episode-id uint))
  (map-get? episodes { episode-id: episode-id })
)

(define-read-only (get-contributor-share (episode-id uint) (contributor principal))
  (map-get? contributors { episode-id: episode-id, contributor: contributor })
)

(define-read-only (get-episode-revenue-status (episode-id uint))
  (map-get? episode-revenue { episode-id: episode-id })
)

(define-read-only (get-next-episode-id)
  (var-get next-episode-id)
)

(define-public (create-episode (title (string-ascii 256)))
  (let
    (
      (episode-id (var-get next-episode-id))
    )
    (map-set episodes
      { episode-id: episode-id }
      {
        title: title,
        creator: tx-sender,
        total-revenue: u0,
        released-at: burn-block-height,
        active: true
      }
    )
    (map-set episode-revenue
      { episode-id: episode-id }
      {
        total-distributed: u0,
        remaining-balance: u0,
        last-updated: burn-block-height
      }
    )
    (var-set next-episode-id (+ episode-id u1))
    (ok episode-id)
  )
)

(define-public (add-contributor (episode-id uint) (contributor principal) (share-percentage uint) (is-guest bool))
  (let
    (
      (episode (unwrap! (map-get? episodes { episode-id: episode-id }) ERR-EPISODE-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get creator episode)) ERR-UNAUTHORIZED)
    (asserts! (and (>= share-percentage u0) (<= share-percentage u100)) ERR-INVALID-SHARE)
    (map-set contributors
      { episode-id: episode-id, contributor: contributor }
      {
        share-percentage: share-percentage,
        amount-claimed: u0,
        is-guest: is-guest
      }
    )
    (ok true)
  )
)

(define-public (deposit-revenue (episode-id uint) (amount uint))
  (let
    (
      (episode (unwrap! (map-get? episodes { episode-id: episode-id }) ERR-EPISODE-NOT-FOUND))
      (current-revenue (unwrap! (map-get? episode-revenue { episode-id: episode-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get creator episode)) ERR-UNAUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-SHARE)
    (map-set episodes
      { episode-id: episode-id }
      (merge episode { total-revenue: (+ (get total-revenue episode) amount) })
    )
    (map-set episode-revenue
      { episode-id: episode-id }
      (merge current-revenue
        {
          remaining-balance: (+ (get remaining-balance current-revenue) amount),
          last-updated: burn-block-height
        }
      )
    )
    (ok true)
  )
)

(define-public (claim-share (episode-id uint))
  (let
    (
      (contributor-data (unwrap! (map-get? contributors { episode-id: episode-id, contributor: tx-sender }) ERR-NOT-FOUND))
      (episode (unwrap! (map-get? episodes { episode-id: episode-id }) ERR-EPISODE-NOT-FOUND))
      (revenue-data (unwrap! (map-get? episode-revenue { episode-id: episode-id }) ERR-NOT-FOUND))
      (share-percentage (get share-percentage contributor-data))
      (remaining-balance (get remaining-balance revenue-data))
      (platform-fee (/ (* remaining-balance (var-get platform-fee-percentage)) u100))
      (available-for-distribution (- remaining-balance platform-fee))
      (claimable-amount (/ (* available-for-distribution share-percentage) u100))
    )
    (asserts! (get active episode) ERR-EPISODE-NOT-FOUND)
    (asserts! (> claimable-amount u0) ERR-INSUFFICIENT-BALANCE)
    (asserts! (is-eq (map-get? contributor-claims { episode-id: episode-id, contributor: tx-sender }) none) ERR-ALREADY-CLAIMED)
    (map-set contributor-claims
      { episode-id: episode-id, contributor: tx-sender }
      {
        claimed-at: burn-block-height,
        amount-claimed: claimable-amount
      }
    )
    (map-set contributors
      { episode-id: episode-id, contributor: tx-sender }
      (merge contributor-data { amount-claimed: (+ (get amount-claimed contributor-data) claimable-amount) })
    )
    (map-set episode-revenue
      { episode-id: episode-id }
      (merge revenue-data
        {
          total-distributed: (+ (get total-distributed revenue-data) claimable-amount),
          remaining-balance: (- (get remaining-balance revenue-data) claimable-amount)
        }
      )
    )
    (ok claimable-amount)
  )
)

(define-public (deactivate-episode (episode-id uint))
  (let
    (
      (episode (unwrap! (map-get? episodes { episode-id: episode-id }) ERR-EPISODE-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get creator episode)) ERR-UNAUTHORIZED)
    (map-set episodes
      { episode-id: episode-id }
      (merge episode { active: false })
    )
    (ok true)
  )
)

(define-public (update-platform-fee (new-fee-percentage uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (and (>= new-fee-percentage u0) (<= new-fee-percentage u50)) ERR-INVALID-SHARE)
    (var-set platform-fee-percentage new-fee-percentage)
    (ok true)
  )
)
