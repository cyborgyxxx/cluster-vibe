;; ClusterVibe - Decentralized Creative Economy Platform
;; Implements: Creative Clusters, fractional ownership, programmable licensing,
;;             dynamic contribution tracking, and creator reputation system.

;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)

(define-constant ERR-NOT-AUTHORIZED       (err u100))
(define-constant ERR-NOT-FOUND            (err u101))
(define-constant ERR-ALREADY-EXISTS       (err u102))
(define-constant ERR-INVALID-PARAMS       (err u103))
(define-constant ERR-INSUFFICIENT-FUNDS   (err u104))
(define-constant ERR-LICENSE-EXPIRED      (err u105))
(define-constant ERR-CLUSTER-FULL         (err u106))
(define-constant ERR-TRANSFER-FAILED      (err u107))

(define-constant MAX-CLUSTER-SIZE    u50)
(define-constant MAX-COLLABORATORS   u10)
(define-constant ROYALTY-DENOMINATOR u1000)   ;; basis: per-mille
(define-constant PLATFORM-FEE-RATE   u25)     ;; 2.5 % of sale price

;; ============================================================
;; DATA MAPS & VARS
;; ============================================================

;; --- Counters ---
(define-data-var next-artwork-id   uint u1)
(define-data-var next-cluster-id   uint u1)
(define-data-var next-license-id   uint u1)

;; --- Artworks ---
;; content-hash : SHA-256 / IPFS CID stored as a buff-32
(define-map artworks
  { artwork-id : uint }
  {
    creator      : principal,
    content-hash : (buff 32),
    title        : (string-utf8 128),
    cluster-id   : (optional uint),
    price        : uint,            ;; in micro-STX
    is-listed    : bool,
    created-at   : uint,            ;; block height
    royalty-rate : uint             ;; per-mille, e.g. 100 = 10 %
  }
)

;; --- Ownership (supports fractional shares) ---
;; shares are out of 1000 (per-mille)
(define-map ownership
  { artwork-id : uint, owner : principal }
  { shares : uint }
)

;; --- Creative Clusters ---
(define-map clusters
  { cluster-id : uint }
  {
    name        : (string-utf8 128),
    creator     : principal,
    artwork-ids : (list 50 uint),
    created-at  : uint
  }
)

;; --- Collaborators & Contribution Weights ---
(define-map collaborators
  { artwork-id : uint, collaborator : principal }
  { weight : uint }   ;; per-mille share of proceeds for this contributor
)

(define-map artwork-collaborator-list
  { artwork-id : uint }
  { collaborators : (list 10 principal) }
)

;; --- Programmable Licenses ---
(define-map licenses
  { license-id : uint }
  {
    artwork-id      : uint,
    licensee        : principal,
    usage-type      : (string-utf8 64),   ;; e.g. "commercial", "game", "metaverse"
    fee-paid        : uint,
    expires-at      : uint,               ;; block height; 0 = perpetual
    auto-renew      : bool,
    renewal-fee     : uint,
    is-active       : bool
  }
)

;; index: artwork licenses
(define-map artwork-licenses
  { artwork-id : uint }
  { license-ids : (list 50 uint) }
)

;; --- Creator Reputation ---
(define-map creator-reputation
  { creator : principal }
  {
    total-sales        : uint,
    total-volume       : uint,   ;; micro-STX
    successful-collabs : uint,
    reputation-score   : uint    ;; 0-1000
  }
)

;; --- Time-Weighted Price History (Fair Value Discovery) ---
(define-map price-history
  { artwork-id : uint }
  { prices : (list 10 uint), last-updated : uint }
)

;; ============================================================
;; PRIVATE HELPERS
;; ============================================================

(define-private (is-artwork-owner (artwork-id uint) (caller principal))
  (let ((rec (map-get? artworks { artwork-id: artwork-id })))
    (match rec
      art (is-eq (get creator art) caller)
      false
    )
  )
)

(define-private (update-reputation (creator principal) (sale-amount uint) (is-collab bool))
  (let (
    (current (default-to
      { total-sales: u0, total-volume: u0, successful-collabs: u0, reputation-score: u0 }
      (map-get? creator-reputation { creator: creator })
    ))
    (new-sales  (+ (get total-sales current) u1))
    (new-volume (+ (get total-volume current) sale-amount))
    (new-collabs (if is-collab (+ (get successful-collabs current) u1) (get successful-collabs current)))
    ;; simple scoring: volume weight 60 %, sales count 30 %, collabs 10 %
    (raw-score (+ (* (/ new-volume u1000000) u6)
                  (* new-sales u3)
                  (* new-collabs u10)))
    (capped-score (if (> raw-score u1000) u1000 raw-score))
  )
    (map-set creator-reputation
      { creator: creator }
      { total-sales: new-sales,
        total-volume: new-volume,
        successful-collabs: new-collabs,
        reputation-score: capped-score })
  )
)

(define-private (update-price-history (artwork-id uint) (new-price uint))
  (let (
    (existing (default-to { prices: (list), last-updated: u0 }
                (map-get? price-history { artwork-id: artwork-id })))
    (old-list (get prices existing))
  )
    (map-set price-history
      { artwork-id: artwork-id }
      { prices: (unwrap-panic (as-max-len? (append old-list new-price) u10)),
        last-updated: block-height })
  )
)

;; TWAP: simple mean of stored prices
(define-private (calc-twap (artwork-id uint))
  (let (
    (hist (default-to { prices: (list), last-updated: u0 }
            (map-get? price-history { artwork-id: artwork-id })))
    (prices (get prices hist))
    (count  (len prices))
  )
    (if (is-eq count u0)
      u0
      (/ (fold + prices u0) count)
    )
  )
)

;; ============================================================
;; PUBLIC FUNCTIONS
;; ============================================================

;; --- Register Artwork ---
(define-public (register-artwork
    (content-hash (buff 32))
    (title        (string-utf8 128))
    (price        uint)
    (royalty-rate uint))
  (let ((id (var-get next-artwork-id)))
    (asserts! (<= royalty-rate u300) ERR-INVALID-PARAMS)  ;; max 30 % royalty
    (map-set artworks
      { artwork-id: id }
      { creator:      tx-sender,
        content-hash: content-hash,
        title:        title,
        cluster-id:   none,
        price:        price,
        is-listed:    false,
        created-at:   block-height,
        royalty-rate: royalty-rate })
    (map-set ownership
      { artwork-id: id, owner: tx-sender }
      { shares: u1000 })
    (var-set next-artwork-id (+ id u1))
    (ok id)
  )
)

;; --- List / Delist Artwork ---
(define-public (list-artwork (artwork-id uint) (price uint))
  (let ((art (unwrap! (map-get? artworks { artwork-id: artwork-id }) ERR-NOT-FOUND)))
    (asserts! (is-artwork-owner artwork-id tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (> price u0) ERR-INVALID-PARAMS)
    (map-set artworks
      { artwork-id: artwork-id }
      (merge art { price: price, is-listed: true }))
    (update-price-history artwork-id price)
    (ok true)
  )
)

(define-public (delist-artwork (artwork-id uint))
  (let ((art (unwrap! (map-get? artworks { artwork-id: artwork-id }) ERR-NOT-FOUND)))
    (asserts! (is-artwork-owner artwork-id tx-sender) ERR-NOT-AUTHORIZED)
    (map-set artworks
      { artwork-id: artwork-id }
      (merge art { is-listed: false }))
    (ok true)
  )
)

;; --- Buy Artwork (full ownership transfer) ---
(define-public (buy-artwork (artwork-id uint))
  (let (
    (art      (unwrap! (map-get? artworks { artwork-id: artwork-id }) ERR-NOT-FOUND))
    (seller   (get creator art))
    (price    (get price art))
    (royalty  (get royalty-rate art))
  )
    (asserts! (get is-listed art) ERR-NOT-AUTHORIZED)
    (asserts! (not (is-eq tx-sender seller)) ERR-INVALID-PARAMS)

    ;; platform fee contract owner
    (let (
      (platform-cut (/ (* price PLATFORM-FEE-RATE) ROYALTY-DENOMINATOR))
      (seller-cut   (- price platform-cut))
    )
      (try! (stx-transfer? platform-cut tx-sender CONTRACT-OWNER))
      (try! (stx-transfer? seller-cut   tx-sender seller))

      ;; transfer full ownership
      (map-delete ownership { artwork-id: artwork-id, owner: seller })
      (map-set    ownership { artwork-id: artwork-id, owner: tx-sender } { shares: u1000 })

      ;; update artwork record
      (map-set artworks
        { artwork-id: artwork-id }
        (merge art { creator: tx-sender, is-listed: false }))

      (update-reputation seller price false)
      (update-price-history artwork-id price)
      (ok true)
    )
  )
)

;; --- Transfer Fractional Shares ---
(define-public (transfer-shares
    (artwork-id uint)
    (recipient  principal)
    (shares     uint))
  (let (
    (sender-rec (unwrap! (map-get? ownership { artwork-id: artwork-id, owner: tx-sender }) ERR-NOT-FOUND))
    (sender-shares (get shares sender-rec))
  )
    (asserts! (>= sender-shares shares) ERR-INSUFFICIENT-FUNDS)
    (asserts! (> shares u0) ERR-INVALID-PARAMS)

    (map-set ownership
      { artwork-id: artwork-id, owner: tx-sender }
      { shares: (- sender-shares shares) })

    (let ((recipient-rec (default-to { shares: u0 }
            (map-get? ownership { artwork-id: artwork-id, owner: recipient }))))
      (map-set ownership
        { artwork-id: artwork-id, owner: recipient }
        { shares: (+ (get shares recipient-rec) shares) })
    )
    (ok true)
  )
)

;; --- Add Collaborator ---
(define-public (add-collaborator
    (artwork-id   uint)
    (collaborator principal)
    (weight       uint))
  (let (
    (art (unwrap! (map-get? artworks { artwork-id: artwork-id }) ERR-NOT-FOUND))
    (collab-list (default-to { collaborators: (list) }
                   (map-get? artwork-collaborator-list { artwork-id: artwork-id })))
    (existing-list (get collaborators collab-list))
  )
    (asserts! (is-eq (get creator art) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (<= (len existing-list) (- MAX-COLLABORATORS u1)) ERR-CLUSTER-FULL)
    (asserts! (<= weight u1000) ERR-INVALID-PARAMS)

    (map-set collaborators
      { artwork-id: artwork-id, collaborator: collaborator }
      { weight: weight })
    (map-set artwork-collaborator-list
      { artwork-id: artwork-id }
      { collaborators: (unwrap-panic
          (as-max-len? (append existing-list collaborator) u10)) })
    (ok true)
  )
)

;; --- Create Creative Cluster ---
(define-public (create-cluster (name (string-utf8 128)))
  (let ((id (var-get next-cluster-id)))
    (map-set clusters
      { cluster-id: id }
      { name:        name,
        creator:     tx-sender,
        artwork-ids: (list),
        created-at:  block-height })
    (var-set next-cluster-id (+ id u1))
    (ok id)
  )
)

;; --- Add Artwork to Cluster ---
(define-public (add-to-cluster (artwork-id uint) (cluster-id uint))
  (let (
    (art     (unwrap! (map-get? artworks { artwork-id: artwork-id }) ERR-NOT-FOUND))
    (cluster (unwrap! (map-get? clusters { cluster-id: cluster-id }) ERR-NOT-FOUND))
    (ids     (get artwork-ids cluster))
  )
    (asserts! (is-eq (get creator art) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get creator cluster) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-none (get cluster-id art)) ERR-ALREADY-EXISTS)
    (asserts! (<= (len ids) (- MAX-CLUSTER-SIZE u1)) ERR-CLUSTER-FULL)

    (map-set artworks
      { artwork-id: artwork-id }
      (merge art { cluster-id: (some cluster-id) }))
    (map-set clusters
      { cluster-id: cluster-id }
      (merge cluster
        { artwork-ids: (unwrap-panic (as-max-len? (append ids artwork-id) u50)) }))
    (ok true)
  )
)

;; --- Issue License ---
(define-public (issue-license
    (artwork-id   uint)
    (licensee     principal)
    (usage-type   (string-utf8 64))
    (duration     uint)      ;; blocks; 0 = perpetual
    (fee          uint)
    (auto-renew   bool)
    (renewal-fee  uint))
  (let (
    (art (unwrap! (map-get? artworks { artwork-id: artwork-id }) ERR-NOT-FOUND))
    (id  (var-get next-license-id))
    (expires (if (is-eq duration u0) u0 (+ block-height duration)))
  )
    (asserts! (is-eq (get creator art) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (> fee u0) ERR-INVALID-PARAMS)

    (try! (stx-transfer? fee licensee tx-sender))

    (map-set licenses
      { license-id: id }
      { artwork-id:   artwork-id,
        licensee:     licensee,
        usage-type:   usage-type,
        fee-paid:     fee,
        expires-at:   expires,
        auto-renew:   auto-renew,
        renewal-fee:  renewal-fee,
        is-active:    true })

    (let ((existing (default-to { license-ids: (list) }
            (map-get? artwork-licenses { artwork-id: artwork-id }))))
      (map-set artwork-licenses
        { artwork-id: artwork-id }
        { license-ids: (unwrap-panic
            (as-max-len? (append (get license-ids existing) id) u50)) })
    )
    (var-set next-license-id (+ id u1))
    (ok id)
  )
)

;; --- Renew License ---
(define-public (renew-license (license-id uint))
  (let (
    (lic (unwrap! (map-get? licenses { license-id: license-id }) ERR-NOT-FOUND))
    (art (unwrap! (map-get? artworks { artwork-id: (get artwork-id lic) }) ERR-NOT-FOUND))
  )
    (asserts! (get auto-renew lic) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq tx-sender (get licensee lic)) ERR-NOT-AUTHORIZED)
    (asserts! (get is-active lic) ERR-LICENSE-EXPIRED)

    (try! (stx-transfer? (get renewal-fee lic) tx-sender (get creator art)))

    ;; extend by original duration (fee-paid used as proxy for blocks here;
    ;; production contracts should store duration explicitly)
    (map-set licenses
      { license-id: license-id }
      (merge lic
        { expires-at: (+ (get expires-at lic) u1440),   ;; extend ~10 days
          fee-paid:   (+ (get fee-paid lic) (get renewal-fee lic)) }))
    (ok true)
  )
)

;; --- Revoke License ---
(define-public (revoke-license (license-id uint))
  (let (
    (lic (unwrap! (map-get? licenses { license-id: license-id }) ERR-NOT-FOUND))
    (art (unwrap! (map-get? artworks { artwork-id: (get artwork-id lic) }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get creator art)) ERR-NOT-AUTHORIZED)
    (map-set licenses
      { license-id: license-id }
      (merge lic { is-active: false }))
    (ok true)
  )
)

;; ============================================================
;; READ-ONLY FUNCTIONS
;; ============================================================

(define-read-only (get-artwork (artwork-id uint))
  (map-get? artworks { artwork-id: artwork-id })
)

(define-read-only (get-ownership (artwork-id uint) (owner principal))
  (map-get? ownership { artwork-id: artwork-id, owner: owner })
)

(define-read-only (get-cluster (cluster-id uint))
  (map-get? clusters { cluster-id: cluster-id })
)

(define-read-only (get-license (license-id uint))
  (map-get? licenses { license-id: license-id })
)

(define-read-only (get-reputation (creator principal))
  (default-to
    { total-sales: u0, total-volume: u0, successful-collabs: u0, reputation-score: u0 }
    (map-get? creator-reputation { creator: creator })
  )
)

(define-read-only (get-twap (artwork-id uint))
  (ok (calc-twap artwork-id))
)

(define-read-only (is-license-valid (license-id uint))
  (match (map-get? licenses { license-id: license-id })
    lic (and
          (get is-active lic)
          (or (is-eq (get expires-at lic) u0)
              (< block-height (get expires-at lic))))
    false
  )
)

(define-read-only (get-collaborators (artwork-id uint))
  (map-get? artwork-collaborator-list { artwork-id: artwork-id })
)

(define-read-only (get-collaborator-weight (artwork-id uint) (collaborator principal))
  (map-get? collaborators { artwork-id: artwork-id, collaborator: collaborator })
)
