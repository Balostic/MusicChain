;; MusicChain: Decentralized Music Streaming and Artist Reward Platform
;; Version: 1.0.0

;; Constants
(define-constant PLATFORM_CAPACITY u2000000)
(define-constant BASE_STREAMING_REWARD u26)
(define-constant ARTIST_BONUS u10)
(define-constant MAX_ARTIST_LEVEL u14)
(define-constant ERR_INVALID_STREAMING_ACTIVITY u1)
(define-constant ERR_NO_MUSIC_TOKENS u2)
(define-constant ERR_PLATFORM_CAPACITY_EXCEEDED u3)
(define-constant BLOCKS_PER_ALBUM_CYCLE u1872)
(define-constant ROYALTY_PRESERVATION_MULTIPLIER u5)
(define-constant MIN_PRESERVATION_PERIOD u936)
(define-constant EARLY_WITHDRAWAL_PENALTY u16)

;; Data Variables
(define-data-var total-music-tokens-distributed uint u0)
(define-data-var total-streaming-sessions uint u0)
(define-data-var platform-manager principal tx-sender)

;; Data Maps
(define-map artist-streams principal uint)
(define-map artist-music-tokens principal uint)
(define-map streaming-session-start-time principal uint)
(define-map artist-reputation-level principal uint)
(define-map artist-last-activity principal uint)
(define-map artist-preserved-royalties principal uint)
(define-map artist-preservation-start-block principal uint)
(define-map music-genre-specialty principal uint)
(define-map artist-album-count principal uint)
(define-map production-mastery principal uint)

;; Public Functions
(define-public (start-streaming-session (session-duration uint) (genre-type uint))
  (let
    (
      (artist tx-sender)
    )
    (asserts! (and (> session-duration u0) (> genre-type u0) (<= genre-type u15)) (err ERR_INVALID_STREAMING_ACTIVITY))
    (map-set streaming-session-start-time artist burn-block-height)
    (map-set music-genre-specialty artist genre-type)
    (ok true)
  ))

(define-public (complete-streaming-session (session-duration uint) (listener-engagement uint))
  (let
    (
      (artist tx-sender)
      (start-block (default-to u0 (map-get? streaming-session-start-time artist)))
      (blocks-streaming (- burn-block-height start-block))
      (last-activity-block (default-to u0 (map-get? artist-last-activity artist)))
      (reputation-level (default-to u0 (map-get? artist-reputation-level artist)))
      (capped-reputation (if (<= reputation-level MAX_ARTIST_LEVEL) reputation-level MAX_ARTIST_LEVEL))
      (production-bonus (default-to u0 (map-get? production-mastery artist)))
      (engagement-bonus (/ (* listener-engagement u8) u100))
      (streaming-reward (+ BASE_STREAMING_REWARD (* capped-reputation ARTIST_BONUS) production-bonus engagement-bonus))
    )
    (asserts! (and (> start-block u0) (>= blocks-streaming session-duration) (<= listener-engagement u100)) (err ERR_INVALID_STREAMING_ACTIVITY))
    
    (map-set artist-streams artist (+ (default-to u0 (map-get? artist-streams artist)) u1))
    (map-set artist-music-tokens artist (+ (default-to u0 (map-get? artist-music-tokens artist)) streaming-reward))
    
    (if (< (- burn-block-height last-activity-block) BLOCKS_PER_ALBUM_CYCLE)
      (map-set artist-reputation-level artist (+ reputation-level u1))
      (map-set artist-reputation-level artist u1)
    )
    
    (if (>= listener-engagement u80)
      (begin
        (map-set artist-album-count artist (+ (default-to u0 (map-get? artist-album-count artist)) u1))
        (map-set production-mastery artist (+ production-bonus u4))
      )
      true
    )
    
    (map-set artist-last-activity artist burn-block-height)
    (var-set total-streaming-sessions (+ (var-get total-streaming-sessions) u1))
    (var-set total-music-tokens-distributed (+ (var-get total-music-tokens-distributed) streaming-reward))
    
    (asserts! (<= (var-get total-music-tokens-distributed) PLATFORM_CAPACITY) (err ERR_PLATFORM_CAPACITY_EXCEEDED))
    (ok streaming-reward)
  ))

(define-public (claim-music-rewards)
  (let
    (
      (artist tx-sender)
      (token-balance (default-to u0 (map-get? artist-music-tokens artist)))
    )
    (asserts! (> token-balance u0) (err ERR_NO_MUSIC_TOKENS))
    (map-set artist-music-tokens artist u0)
    (ok token-balance)
  ))

(define-public (preserve-royalties (amount uint))
  (let
    (
      (artist tx-sender)
    )
    (asserts! (> amount u0) (err ERR_INVALID_STREAMING_ACTIVITY))
    (asserts! (>= (var-get total-music-tokens-distributed) amount) (err ERR_PLATFORM_CAPACITY_EXCEEDED))
    
    (map-set artist-preserved-royalties artist amount)
    (map-set artist-preservation-start-block artist burn-block-height)
    (var-set total-music-tokens-distributed (- (var-get total-music-tokens-distributed) amount))
    (ok amount)
  ))

(define-public (release-preserved-royalties)
  (let
    (
      (artist tx-sender)
      (preserved-amount (default-to u0 (map-get? artist-preserved-royalties artist)))
      (preservation-start-block (default-to u0 (map-get? artist-preservation-start-block artist)))
      (blocks-preserved (- burn-block-height preservation-start-block))
      (penalty (if (< blocks-preserved MIN_PRESERVATION_PERIOD) (/ (* preserved-amount EARLY_WITHDRAWAL_PENALTY) u100) u0))
      (preservation-bonus (if (>= blocks-preserved MIN_PRESERVATION_PERIOD) (/ (* preserved-amount ROYALTY_PRESERVATION_MULTIPLIER) u100) u0))
      (final-amount (+ (- preserved-amount penalty) preservation-bonus))
    )
    (asserts! (> preserved-amount u0) (err ERR_NO_MUSIC_TOKENS))
    
    (map-set artist-preserved-royalties artist u0)
    (map-set artist-preservation-start-block artist u0)
    (var-set total-music-tokens-distributed (+ (var-get total-music-tokens-distributed) final-amount))
    (ok final-amount)
  ))

(define-public (create-record-label (label-name (string-utf8 64)) (artist-count uint))
  (let
    (
      (artist tx-sender)
      (reputation-level (default-to u0 (map-get? artist-reputation-level artist)))
      (album-count (default-to u0 (map-get? artist-album-count artist)))
      (label-bonus (+ (* artist-count u20) (* album-count u12) BASE_STREAMING_REWARD))
    )
    (asserts! (and (> (len label-name) u0) (>= reputation-level u8) (> artist-count u0)) (err ERR_INVALID_STREAMING_ACTIVITY))
    
    (map-set artist-music-tokens artist (+ (default-to u0 (map-get? artist-music-tokens artist)) label-bonus))
    (var-set total-music-tokens-distributed (+ (var-get total-music-tokens-distributed) label-bonus))
    
    (ok label-bonus)
  ))

(define-public (host-music-masterclass (student-count uint) (class-hours uint))
  (let
    (
      (artist tx-sender)
      (reputation-level (default-to u0 (map-get? artist-reputation-level artist)))
      (production-mastery-level (default-to u0 (map-get? production-mastery artist)))
      (teaching-bonus (+ (* student-count u18) (* class-hours u7) (* production-mastery-level u2)))
    )
    (asserts! (and (> student-count u0) (> class-hours u0) (>= reputation-level u10)) (err ERR_INVALID_STREAMING_ACTIVITY))
    
    (map-set artist-music-tokens artist (+ (default-to u0 (map-get? artist-music-tokens artist)) teaching-bonus))
    (var-set total-music-tokens-distributed (+ (var-get total-music-tokens-distributed) teaching-bonus))
    
    (ok teaching-bonus)
  ))

;; Read-Only Functions
(define-read-only (get-streaming-count (user principal))
  (default-to u0 (map-get? artist-streams user)))

(define-read-only (get-music-token-balance (user principal))
  (default-to u0 (map-get? artist-music-tokens user)))

(define-read-only (get-reputation-level (user principal))
  (default-to u0 (map-get? artist-reputation-level user)))

(define-read-only (get-album-count (user principal))
  (default-to u0 (map-get? artist-album-count user)))

(define-read-only (get-preserved-royalties (user principal))
  (default-to u0 (map-get? artist-preserved-royalties user)))

(define-read-only (get-production-mastery (user principal))
  (default-to u0 (map-get? production-mastery user)))

(define-read-only (get-platform-stats)
  {
    total-streaming-sessions: (var-get total-streaming-sessions),
    total-music-tokens-distributed: (var-get total-music-tokens-distributed),
    platform-capacity: PLATFORM_CAPACITY
  })

(define-read-only (calculate-streaming-reward (reputation-level uint) (listener-engagement uint) (production-bonus uint))
  (let
    (
      (capped-reputation (if (<= reputation-level MAX_ARTIST_LEVEL) reputation-level MAX_ARTIST_LEVEL))
      (engagement-bonus (/ (* listener-engagement u8) u100))
    )
    (+ BASE_STREAMING_REWARD (* capped-reputation ARTIST_BONUS) production-bonus engagement-bonus)
  ))

;; Private Functions
(define-private (is-platform-manager)
  (is-eq tx-sender (var-get platform-manager)))

(define-private (validate-streaming-parameters (session-duration uint) (listener-engagement uint))
  (and (> session-duration u0) (<= listener-engagement u100)))