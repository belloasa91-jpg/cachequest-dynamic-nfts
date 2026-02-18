;; CacheQuest Dynamic NFTs
;; Clarity Version 2, Epoch 2.1
;;
;; Implements:
;;   - QUEST SIP-010 fungible token (governance + premium narrative unlocks)
;;   - CACHE SIP-010 fungible token (gameplay rewards)
;;   - cNFT SIP-009 non-fungible token (cached character states)
;;   - Neural Cache system (records gameplay decisions per character)
;;   - Cross-game achievement validation
;;   - Character rental market
;;   - Narrative contribution rewards

;; ============================================================
;; Constants
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)

(define-constant ERR-NOT-AUTHORIZED        (err u100))
(define-constant ERR-NFT-NOT-FOUND        (err u101))
(define-constant ERR-ALREADY-MINTED       (err u102))
(define-constant ERR-INVALID-GAME         (err u103))
(define-constant ERR-RENTAL-ACTIVE        (err u104))
(define-constant ERR-RENTAL-NOT-ACTIVE    (err u105))
(define-constant ERR-INSUFFICIENT-BALANCE (err u106))
(define-constant ERR-INVALID-AMOUNT       (err u107))
(define-constant ERR-SELF-RENTAL          (err u108))

;; Token supply caps
(define-constant QUEST-MAX-SUPPLY u1000000000000) ;; 1 billion micro-QUEST
(define-constant CACHE-MAX-SUPPLY u10000000000000) ;; 10 billion micro-CACHE

;; Reward amounts (in micro-CACHE)
(define-constant ACHIEVEMENT-REWARD      u500000)
(define-constant NARRATIVE-CONTRIB-REWARD u250000)
(define-constant CROSS-GAME-BONUS        u1000000)

;; ============================================================
;; Fungible Tokens
;; ============================================================

(define-fungible-token quest-token QUEST-MAX-SUPPLY)
(define-fungible-token cache-token CACHE-MAX-SUPPLY)

;; ============================================================
;; Non-Fungible Token (cNFT)
;; ============================================================

(define-non-fungible-token cnft uint)

;; ============================================================
;; Data Variables
;; ============================================================

(define-data-var last-token-id uint u0)
(define-data-var total-supply-quest uint u0)
(define-data-var total-supply-cache uint u0)

;; ============================================================
;; Data Maps
;; ============================================================

;; Character core metadata
(define-map character-metadata
  { token-id: uint }
  {
    owner:          principal,
    name:           (string-ascii 64),
    level:          uint,
    experience:     uint,
    visual-tier:    uint,       ;; 0-4: evolves with gameplay milestones
    narrative-path: uint,       ;; chosen narrative branch id
    minted-at:      uint        ;; block height
  }
)

;; Neural Cache: records of gameplay decisions per character
(define-map neural-cache
  { token-id: uint, record-id: uint }
  {
    game-id:        uint,
    action-type:    (string-ascii 32),
    timestamp:      uint,
    impact-score:   uint        ;; 0-100 influence on character evolution
  }
)

(define-map neural-cache-count
  { token-id: uint }
  { count: uint }
)

;; Registered partner games
(define-map partner-games
  { game-id: uint }
  {
    name:    (string-ascii 64),
    active:  bool,
    admin:   principal
  }
)

(define-data-var last-game-id uint u0)

;; Cross-game achievements
(define-map achievements
  { token-id: uint, achievement-id: uint }
  {
    game-id:    uint,
    name:       (string-ascii 64),
    rarity:     uint,           ;; 0=common 1=rare 2=epic 3=legendary
    earned-at:  uint,
    rewarded:   bool
  }
)

(define-map achievement-count
  { token-id: uint }
  { count: uint }
)

;; Character rental market
(define-map rentals
  { token-id: uint }
  {
    owner:       principal,
    renter:      principal,
    price-per-block: uint,      ;; micro-CACHE per block
    start-block: uint,
    end-block:   uint,
    active:      bool
  }
)

;; Narrative contributions (community story branches)
(define-map narrative-contributions
  { token-id: uint, contrib-id: uint }
  {
    author:    principal,
    game-id:   uint,
    content-hash: (buff 32),    ;; keccak256 of contribution text
    votes:     uint,
    rewarded:  bool
  }
)

(define-map narrative-contrib-count
  { token-id: uint }
  { count: uint }
)

;; ============================================================
;; SIP-009 NFT Interface
;; ============================================================

(define-read-only (get-last-token-id)
  (ok (var-get last-token-id))
)

(define-read-only (get-token-uri (token-id uint))
  ;; Static base URI; off-chain resolver appends the token-id
  (ok (some "https://api.cachequest.io/nft/"))
)

(define-read-only (get-owner (token-id uint))
  (ok (nft-get-owner? cnft token-id))
)

(define-public (transfer (token-id uint) (sender principal) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-none (get-active-rental token-id)) ERR-RENTAL-ACTIVE)
    (try! (nft-transfer? cnft token-id sender recipient))
    (map-set character-metadata
      { token-id: token-id }
      (merge (unwrap! (map-get? character-metadata { token-id: token-id }) ERR-NFT-NOT-FOUND)
             { owner: recipient })
    )
    (ok true)
  )
)

;; ============================================================
;; SIP-010 QUEST Token Interface
;; ============================================================

(define-public (transfer-quest (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
  (begin
    (asserts! (is-eq tx-sender sender) ERR-NOT-AUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (try! (ft-transfer? quest-token amount sender recipient))
    (match memo m (begin (print m) true) true)
    (ok true)
  )
)

(define-read-only (get-quest-balance (who principal))
  (ok (ft-get-balance quest-token who))
)

(define-read-only (get-quest-total-supply)
  (ok (ft-get-supply quest-token))
)

(define-read-only (get-quest-name)   (ok "CacheQuest Governance Token"))
(define-read-only (get-quest-symbol) (ok "QUEST"))
(define-read-only (get-quest-decimals) (ok u6))
(define-read-only (get-quest-token-uri) (ok (some "https://api.cachequest.io/tokens/quest")))

;; ============================================================
;; SIP-010 CACHE Token Interface
;; ============================================================

(define-public (transfer-cache (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
  (begin
    (asserts! (is-eq tx-sender sender) ERR-NOT-AUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (try! (ft-transfer? cache-token amount sender recipient))
    (match memo m (begin (print m) true) true)
    (ok true)
  )
)

(define-read-only (get-cache-balance (who principal))
  (ok (ft-get-balance cache-token who))
)

(define-read-only (get-cache-total-supply)
  (ok (ft-get-supply cache-token))
)

(define-read-only (get-cache-name)   (ok "CacheQuest Gameplay Token"))
(define-read-only (get-cache-symbol) (ok "CACHE"))
(define-read-only (get-cache-decimals) (ok u6))
(define-read-only (get-cache-token-uri) (ok (some "https://api.cachequest.io/tokens/cache")))

;; ============================================================
;; Admin: Mint Tokens
;; ============================================================

(define-public (mint-quest (amount uint) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (try! (ft-mint? quest-token amount recipient))
    (ok true)
  )
)

(define-public (mint-cache (amount uint) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (try! (ft-mint? cache-token amount recipient))
    (ok true)
  )
)

;; ============================================================
;; Admin: Partner Game Registry
;; ============================================================

(define-public (register-game (name (string-ascii 64)) (admin principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (let ((game-id (+ (var-get last-game-id) u1)))
      (var-set last-game-id game-id)
      (map-set partner-games
        { game-id: game-id }
        { name: name, active: true, admin: admin }
      )
      (ok game-id)
    )
  )
)

(define-public (set-game-active (game-id uint) (active bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (let ((game (unwrap! (map-get? partner-games { game-id: game-id }) ERR-INVALID-GAME)))
      (map-set partner-games
        { game-id: game-id }
        (merge game { active: active })
      )
      (ok true)
    )
  )
)

(define-read-only (get-game (game-id uint))
  (map-get? partner-games { game-id: game-id })
)

;; ============================================================
;; Mint Character NFT
;; ============================================================

(define-public (mint-character (name (string-ascii 64)) (recipient principal))
  (let ((token-id (+ (var-get last-token-id) u1)))
    (try! (nft-mint? cnft token-id recipient))
    (var-set last-token-id token-id)
    (map-set character-metadata
      { token-id: token-id }
      {
        owner:          recipient,
        name:           name,
        level:          u1,
        experience:     u0,
        visual-tier:    u0,
        narrative-path: u0,
        minted-at:      block-height
      }
    )
    (map-set neural-cache-count    { token-id: token-id } { count: u0 })
    (map-set achievement-count     { token-id: token-id } { count: u0 })
    (map-set narrative-contrib-count { token-id: token-id } { count: u0 })
    (ok token-id)
  )
)

;; ============================================================
;; Neural Cache: Record Gameplay Decisions
;; ============================================================

;; Called by registered game admins to record player actions
(define-public (record-gameplay-action
    (token-id uint)
    (game-id uint)
    (action-type (string-ascii 32))
    (impact-score uint))
  (let (
    (game (unwrap! (map-get? partner-games { game-id: game-id }) ERR-INVALID-GAME))
    (cache-data (unwrap! (map-get? neural-cache-count { token-id: token-id }) ERR-NFT-NOT-FOUND))
    (record-id (+ (get count cache-data) u1))
    (char (unwrap! (map-get? character-metadata { token-id: token-id }) ERR-NFT-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get admin game)) ERR-NOT-AUTHORIZED)
    (asserts! (get active game) ERR-INVALID-GAME)
    (asserts! (<= impact-score u100) ERR-INVALID-AMOUNT)

    (map-set neural-cache
      { token-id: token-id, record-id: record-id }
      {
        game-id:      game-id,
        action-type:  action-type,
        timestamp:    block-height,
        impact-score: impact-score
      }
    )
    (map-set neural-cache-count { token-id: token-id } { count: record-id })

    ;; Award CACHE tokens to character owner for gameplay contribution
    (try! (ft-mint? cache-token (/ (* CACHE-MAX-SUPPLY u1) u100000) (get owner char)))

    ;; Evolve character: accumulate experience and potentially level up
    (try! (update-character-progression token-id impact-score))
    (ok record-id)
  )
)

;; Internal: update experience and level, evolve visual tier
(define-private (update-character-progression (token-id uint) (xp-gain uint))
  (let ((char (unwrap! (map-get? character-metadata { token-id: token-id }) ERR-NFT-NOT-FOUND)))
    (let ((new-xp (+ (get experience char) xp-gain)))
      (let ((new-level (compute-level new-xp)))
        (let ((new-tier (compute-visual-tier new-level)))
          (map-set character-metadata
            { token-id: token-id }
            (merge char {
              experience:  new-xp,
              level:       new-level,
              visual-tier: new-tier
            })
          )
          (ok true)
        )
      )
    )
  )
)

;; Level = floor(sqrt(xp / 100)), capped at 100
(define-private (compute-level (xp uint))
  (let ((raw (/ xp u100)))
    (if (>= raw u10000) u100
      (if (>= raw u8100)  u90
        (if (>= raw u6400) u80
          (if (>= raw u4900) u70
            (if (>= raw u3600) u60
              (if (>= raw u2500) u50
                (if (>= raw u1600) u40
                  (if (>= raw u900)  u30
                    (if (>= raw u400)  u20
                      (if (>= raw u100)  u10
                        (+ u1 (/ raw u1)))))))))))))
)

;; Visual tier (0-4) based on level milestones
(define-private (compute-visual-tier (level uint))
  (if (>= level u80) u4
    (if (>= level u60) u3
      (if (>= level u40) u2
        (if (>= level u20) u1
          u0))))
)

;; ============================================================
;; Cross-Game Achievements
;; ============================================================

(define-public (record-achievement
    (token-id uint)
    (game-id uint)
    (achievement-name (string-ascii 64))
    (rarity uint))
  (let (
    (game (unwrap! (map-get? partner-games { game-id: game-id }) ERR-INVALID-GAME))
    (ach-data (unwrap! (map-get? achievement-count { token-id: token-id }) ERR-NFT-NOT-FOUND))
    (char (unwrap! (map-get? character-metadata { token-id: token-id }) ERR-NFT-NOT-FOUND))
    (ach-id (+ (get count ach-data) u1))
  )
    (asserts! (is-eq tx-sender (get admin game)) ERR-NOT-AUTHORIZED)
    (asserts! (get active game) ERR-INVALID-GAME)
    (asserts! (<= rarity u3) ERR-INVALID-AMOUNT)

    (map-set achievements
      { token-id: token-id, achievement-id: ach-id }
      {
        game-id:   game-id,
        name:      achievement-name,
        rarity:    rarity,
        earned-at: block-height,
        rewarded:  false
      }
    )
    (map-set achievement-count { token-id: token-id } { count: ach-id })
    (ok ach-id)
  )
)

;; Claim CACHE reward for an achievement (callable by character owner)
(define-public (claim-achievement-reward (token-id uint) (achievement-id uint))
  (let (
    (char (unwrap! (map-get? character-metadata { token-id: token-id }) ERR-NFT-NOT-FOUND))
    (ach  (unwrap! (map-get? achievements { token-id: token-id, achievement-id: achievement-id }) ERR-NFT-NOT-FOUND))
    (reward (compute-achievement-reward (get rarity ach)))
  )
    (asserts! (is-eq tx-sender (get owner char)) ERR-NOT-AUTHORIZED)
    (asserts! (not (get rewarded ach)) ERR-ALREADY-MINTED)

    (map-set achievements
      { token-id: token-id, achievement-id: achievement-id }
      (merge ach { rewarded: true })
    )
    (try! (ft-mint? cache-token reward (get owner char)))
    (ok reward)
  )
)

(define-private (compute-achievement-reward (rarity uint))
  (if (is-eq rarity u3) (* ACHIEVEMENT-REWARD u10)   ;; legendary
    (if (is-eq rarity u2) (* ACHIEVEMENT-REWARD u4)   ;; epic
      (if (is-eq rarity u1) (* ACHIEVEMENT-REWARD u2)  ;; rare
        ACHIEVEMENT-REWARD)))                           ;; common
)

;; ============================================================
;; Character Rental Market
;; ============================================================

;; Owner lists character for rent
(define-public (list-for-rent (token-id uint) (price-per-block uint) (duration uint))
  (let ((char (unwrap! (map-get? character-metadata { token-id: token-id }) ERR-NFT-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get owner char)) ERR-NOT-AUTHORIZED)
    (asserts! (is-none (get-active-rental token-id)) ERR-RENTAL-ACTIVE)
    (asserts! (> price-per-block u0) ERR-INVALID-AMOUNT)
    (asserts! (> duration u0) ERR-INVALID-AMOUNT)

    (map-set rentals
      { token-id: token-id }
      {
        owner:           (get owner char),
        renter:          (get owner char), ;; placeholder until rented
        price-per-block: price-per-block,
        start-block:     u0,
        end-block:       duration,         ;; stores requested duration until rented
        active:          false
      }
    )
    (ok true)
  )
)

;; Renter pays CACHE upfront to rent a character
(define-public (rent-character (token-id uint))
  (let ((rental (unwrap! (map-get? rentals { token-id: token-id }) ERR-RENTAL-NOT-ACTIVE)))
    (let ((char (unwrap! (map-get? character-metadata { token-id: token-id }) ERR-NFT-NOT-FOUND)))
      (let ((duration (get end-block rental)))
        (let ((total-cost (* (get price-per-block rental) duration)))
    (asserts! (not (get active rental)) ERR-RENTAL-ACTIVE)
    (asserts! (not (is-eq tx-sender (get owner rental))) ERR-SELF-RENTAL)
    (asserts! (>= (ft-get-balance cache-token tx-sender) total-cost) ERR-INSUFFICIENT-BALANCE)

    (try! (ft-transfer? cache-token total-cost tx-sender (get owner char)))

    (map-set rentals
      { token-id: token-id }
      (merge rental {
        renter:      tx-sender,
        start-block: block-height,
        end-block:   (+ block-height duration),
        active:      true
      })
    )
    (ok true)
  ))))
)

;; End rental (callable by owner or after expiry by anyone)
(define-public (end-rental (token-id uint))
  (let (
    (rental (unwrap! (map-get? rentals { token-id: token-id }) ERR-RENTAL-NOT-ACTIVE))
    (char   (unwrap! (map-get? character-metadata { token-id: token-id }) ERR-NFT-NOT-FOUND))
  )
    (asserts! (get active rental) ERR-RENTAL-NOT-ACTIVE)
    (asserts!
      (or
        (is-eq tx-sender (get owner char))
        (>= block-height (get end-block rental))
      )
      ERR-NOT-AUTHORIZED
    )
    (map-set rentals
      { token-id: token-id }
      (merge rental { active: false })
    )
    (ok true)
  )
)

(define-read-only (get-active-rental (token-id uint))
  (match (map-get? rentals { token-id: token-id })
    rental (if (and (get active rental) (< block-height (get end-block rental)))
               (some rental)
               none)
    none
  )
)

;; ============================================================
;; Narrative Contributions
;; ============================================================

(define-public (submit-narrative-contribution
    (token-id uint)
    (game-id uint)
    (content-hash (buff 32)))
  (let (
    (char (unwrap! (map-get? character-metadata { token-id: token-id }) ERR-NFT-NOT-FOUND))
    (game (unwrap! (map-get? partner-games { game-id: game-id }) ERR-INVALID-GAME))
    (nc   (unwrap! (map-get? narrative-contrib-count { token-id: token-id }) ERR-NFT-NOT-FOUND))
    (contrib-id (+ (get count nc) u1))
  )
    (asserts! (is-eq tx-sender (get owner char)) ERR-NOT-AUTHORIZED)
    (asserts! (get active game) ERR-INVALID-GAME)

    (map-set narrative-contributions
      { token-id: token-id, contrib-id: contrib-id }
      {
        author:       tx-sender,
        game-id:      game-id,
        content-hash: content-hash,
        votes:        u0,
        rewarded:     false
      }
    )
    (map-set narrative-contrib-count { token-id: token-id } { count: contrib-id })
    (ok contrib-id)
  )
)

;; Game admin votes on (approves) a narrative contribution and triggers reward
(define-public (approve-narrative-contribution (token-id uint) (contrib-id uint))
  (let (
    (nc   (unwrap! (map-get? narrative-contributions { token-id: token-id, contrib-id: contrib-id }) ERR-NFT-NOT-FOUND))
    (game (unwrap! (map-get? partner-games { game-id: (get game-id nc) }) ERR-INVALID-GAME))
  )
    (asserts! (is-eq tx-sender (get admin game)) ERR-NOT-AUTHORIZED)
    (asserts! (not (get rewarded nc)) ERR-ALREADY-MINTED)

    (map-set narrative-contributions
      { token-id: token-id, contrib-id: contrib-id }
      (merge nc { votes: (+ (get votes nc) u1), rewarded: true })
    )
    (try! (ft-mint? cache-token NARRATIVE-CONTRIB-REWARD (get author nc)))
    (ok true)
  )
)

;; ============================================================
;; Governance: Spend QUEST to unlock narrative branches
;; ============================================================

(define-public (unlock-narrative-branch (token-id uint) (branch-id uint) (quest-cost uint))
  (let ((char (unwrap! (map-get? character-metadata { token-id: token-id }) ERR-NFT-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get owner char)) ERR-NOT-AUTHORIZED)
    (asserts! (> quest-cost u0) ERR-INVALID-AMOUNT)
    (asserts! (>= (ft-get-balance quest-token tx-sender) quest-cost) ERR-INSUFFICIENT-BALANCE)

    ;; Burn QUEST tokens (send to contract address as sink)
    (try! (ft-transfer? quest-token quest-cost tx-sender (as-contract tx-sender)))

    (map-set character-metadata
      { token-id: token-id }
      (merge char { narrative-path: branch-id })
    )
    (ok true)
  )
)

;; ============================================================
;; Read-Only Helpers
;; ============================================================

(define-read-only (get-character (token-id uint))
  (map-get? character-metadata { token-id: token-id })
)

(define-read-only (get-neural-record (token-id uint) (record-id uint))
  (map-get? neural-cache { token-id: token-id, record-id: record-id })
)

(define-read-only (get-neural-cache-count (token-id uint))
  (map-get? neural-cache-count { token-id: token-id })
)

(define-read-only (get-achievement (token-id uint) (achievement-id uint))
  (map-get? achievements { token-id: token-id, achievement-id: achievement-id })
)

(define-read-only (get-achievement-count (token-id uint))
  (map-get? achievement-count { token-id: token-id })
)

(define-read-only (get-rental (token-id uint))
  (map-get? rentals { token-id: token-id })
)

(define-read-only (get-narrative-contribution (token-id uint) (contrib-id uint))
  (map-get? narrative-contributions { token-id: token-id, contrib-id: contrib-id })
)

(define-read-only (get-narrative-contrib-count (token-id uint))
  (map-get? narrative-contrib-count { token-id: token-id })
)


