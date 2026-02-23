;; PadRep - Launchpad Operator Reputation Protocol
;; Tracks launchpad operator performance across token launch events and issues
;; a composable SIP-010 reputation token as an objective, on-chain benchmark.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; SIP-010 Fungible Token Trait
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-trait sip010-trait
  (
    (transfer (uint principal principal (optional (buff 34))) (response bool uint))
    (get-name () (response (string-ascii 32) uint))
    (get-symbol () (response (string-ascii 10) uint))
    (get-decimals () (response uint uint))
    (get-balance (principal) (response uint uint))
    (get-total-supply () (response uint uint))
    (get-token-uri () (response (optional (string-utf8 256)) uint))
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Fungible Reputation Token
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-fungible-token pad-rep-token)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-constant CONTRACT-OWNER tx-sender)

;; Error codes
(define-constant ERR-NOT-AUTHORIZED         (err u100))
(define-constant ERR-ALREADY-REGISTERED     (err u101))
(define-constant ERR-NOT-REGISTERED         (err u102))
(define-constant ERR-EVENT-EXISTS           (err u103))
(define-constant ERR-EVENT-NOT-FOUND        (err u104))
(define-constant ERR-INVALID-SCORE          (err u105))
(define-constant ERR-INVALID-PARAMS         (err u106))
(define-constant ERR-OPERATOR-SUSPENDED     (err u107))
(define-constant ERR-ALREADY-FINALIZED      (err u108))
(define-constant ERR-EVENT-NOT-FINALIZED    (err u109))
(define-constant ERR-ALREADY-REWARDED       (err u110))
(define-constant ERR-TRANSFER-FAILED        (err u111))

;; Launch outcome codes
(define-constant OUTCOME-SUCCESS     u1)   ;; Launch completed, all targets met
(define-constant OUTCOME-PARTIAL     u2)   ;; Launch completed with partial targets
(define-constant OUTCOME-FAILED      u3)   ;; Launch failed / rug / refunded
(define-constant OUTCOME-CANCELLED   u4)   ;; Launch cancelled before it began

;; Reputation scoring weights (out of 100 basis points each)
(define-constant WEIGHT-SUCCESS-RATE    u40)   ;; 40% of score
(define-constant WEIGHT-PARTICIPANT     u20)   ;; 20% of score
(define-constant WEIGHT-RAISE-VOLUME    u20)   ;; 20% of score
(define-constant WEIGHT-LONGEVITY       u10)   ;; 10% of score
(define-constant WEIGHT-COMMUNITY       u10)   ;; 10% of score

;; Token rewards per outcome (micro-REP, 6 decimals)
(define-constant REWARD-SUCCESS    u1000000)   ;; 1.000000 REP
(define-constant REWARD-PARTIAL    u400000)    ;; 0.400000 REP
(define-constant REWARD-FAILED     u0)         ;; 0 REP (penalty handled separately)
(define-constant REWARD-CANCELLED  u100000)    ;; 0.100000 REP (no fault cancel)

;; Maximum penalty burn on failure (micro-REP)
(define-constant PENALTY-FAILED    u500000)    ;; 0.500000 REP burned

;; Reputation score bounds
(define-constant MAX-REP-SCORE     u1000)      ;; 1000 points max
(define-constant MIN-LAUNCHES-FOR-TIER u3)     ;; Launches required for tier upgrade

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data Maps & Variables
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Global counters
(define-data-var total-operators   uint u0)
(define-data-var total-events      uint u0)
(define-data-var total-rep-minted  uint u0)
(define-data-var total-rep-burned  uint u0)

;; Approved recorders: addresses allowed to submit event outcomes
(define-map approved-recorders principal bool)

;; Operator profile
(define-map operators
  principal
  {
    name:              (string-ascii 64),
    registered-at:     uint,               ;; block height
    is-suspended:      bool,
    total-launches:    uint,
    successful:        uint,
    partial:           uint,
    failed:            uint,
    cancelled:         uint,
    total-raised-stx:  uint,               ;; aggregate STX raised across all events
    total-participants:uint,               ;; aggregate unique participant count
    community-score:   uint,               ;; 0-100, set by governance / admin
    rep-score:         uint,               ;; computed 0-1000
    tier:              uint,               ;; 0 Unranked / 1 Bronze / 2 Silver / 3 Gold / 4 Platinum
    rep-balance:       uint,               ;; mirrors ft balance for quick reads
    metadata-uri:      (string-utf8 256)
  }
)

;; Individual launch event
(define-map launch-events
  uint   ;; event-id
  {
    operator:          principal,
    token-name:        (string-ascii 64),
    token-symbol:      (string-ascii 16),
    started-at:        uint,               ;; block height
    finalized-at:      uint,               ;; block height (0 = pending)
    target-raise-stx:  uint,
    actual-raise-stx:  uint,
    participant-count: uint,
    outcome:           uint,               ;; OUTCOME-* constants
    is-finalized:      bool,
    reward-claimed:    bool,
    recorder:          principal,
    notes:             (string-utf8 256)
  }
)

;; Operator -> list of event IDs (stored as sequential index)
(define-map operator-event-count principal uint)

;; operator + local-index -> event-id
(define-map operator-event-index
  { operator: principal, index: uint }
  uint
)

;; Delegation: operator authorises a delegate to act on their behalf
(define-map operator-delegates
  principal   ;; operator
  principal   ;; delegate
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Private Helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-private (is-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

(define-private (is-recorder)
  (default-to false (map-get? approved-recorders tx-sender))
)

(define-private (is-operator-or-delegate (operator principal))
  (or
    (is-eq tx-sender operator)
    (is-eq (some tx-sender) (map-get? operator-delegates operator))
  )
)

;; Safe arithmetic: min of two uints
(define-private (uint-min (a uint) (b uint))
  (if (<= a b) a b)
)

;; Compute tier from score and total-launches
(define-private (compute-tier (score uint) (launches uint))
  (if (< launches MIN-LAUNCHES-FOR-TIER)
    u0
    (if (>= score u900) u4
      (if (>= score u700) u3
        (if (>= score u500) u2
          (if (>= score u300) u1
            u0
          )
        )
      )
    )
  )
)

;; Compute reputation score (0-1000) from operator stats
(define-private (compute-rep-score
    (successful    uint)
    (partial       uint)
    (failed        uint)
    (cancelled     uint)
    (total-raised  uint)
    (participants  uint)
    (community     uint)
    (registered-at uint)
  )
  (let (
    ;; total relevant launches (exclude cancelled for success rate)
    (graded-launches (+ successful partial failed))

    ;; success-rate component: (successful * 100 + partial * 50) / graded-launches
    (success-component
      (if (> graded-launches u0)
        (uint-min u100
          (/ (+ (* successful u100) (* partial u50)) graded-launches))
        u0
      )
    )

    ;; participant component: log-ish scale, capped at 100
    ;; >=10000 participants = 100, >=1000 = 70, >=100 = 40, else proportional
    (participant-component
      (if (>= participants u10000) u100
        (if (>= participants u1000) u70
          (if (>= participants u100) u40
            (if (> participants u0)
              (uint-min u39 (/ (* participants u39) u100))
              u0
            )
          )
        )
      )
    )

    ;; raise-volume component (STX, in micros): cap at 100 at 10M STX
    ;; 10_000_000_000_000 microSTX = 10M STX
    (raise-component
      (if (>= total-raised u10000000000000) u100
        (if (> total-raised u0)
          (uint-min u99 (/ (* total-raised u100) u10000000000000))
          u0
        )
      )
    )

    ;; longevity component: blocks since registration / 52560 (~1 yr on Stacks)
    (blocks-active (- stacks-block-height registered-at))
    (longevity-component
      (uint-min u100 (/ (* blocks-active u100) u52560))
    )

    ;; community score already 0-100
    (community-component (uint-min u100 community))
  )
    (uint-min MAX-REP-SCORE
      (+
        (* success-component     WEIGHT-SUCCESS-RATE)
        (* participant-component WEIGHT-PARTICIPANT)
        (* raise-component       WEIGHT-RAISE-VOLUME)
        (* longevity-component   WEIGHT-LONGEVITY)
        (* community-component   WEIGHT-COMMUNITY)
      )
    )
  )
)

;; Internal: refresh an operator's rep-score and tier in the map
(define-private (refresh-operator-score (operator principal))
  (match (map-get? operators operator)
    profile
      (let (
        (new-score
          (compute-rep-score
            (get successful       profile)
            (get partial          profile)
            (get failed           profile)
            (get cancelled        profile)
            (get total-raised-stx profile)
            (get total-participants profile)
            (get community-score  profile)
            (get registered-at    profile)
          )
        )
        (new-tier (compute-tier new-score (get total-launches profile)))
      )
        (map-set operators operator
          (merge profile { rep-score: new-score, tier: new-tier })
        )
        new-score
      )
    u0
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; SIP-010 Implementation
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
  (begin
    (asserts! (is-eq tx-sender sender) ERR-NOT-AUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-PARAMS)
    (try! (ft-transfer? pad-rep-token amount sender recipient))
    ;; Update rep-balance mirrors
    (match (map-get? operators sender)
      s (map-set operators sender (merge s { rep-balance: (ft-get-balance pad-rep-token sender) }))
      true
    )
    (match (map-get? operators recipient)
      r (map-set operators recipient (merge r { rep-balance: (ft-get-balance pad-rep-token recipient) }))
      true
    )
    (match memo m (begin (print m) true) true)
    (ok true)
  )
)

(define-read-only (get-name)         (ok "PadRep Token"))
(define-read-only (get-symbol)       (ok "REP"))
(define-read-only (get-decimals)     (ok u6))
(define-read-only (get-token-uri)    (ok (some u"https://padrep.xyz/token-metadata.json")))
(define-read-only (get-total-supply) (ok (ft-get-supply pad-rep-token)))
(define-read-only (get-balance (account principal))
  (ok (ft-get-balance pad-rep-token account))
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Admin Functions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Add or remove an approved recorder
(define-public (set-recorder (recorder principal) (approved bool))
  (begin
    (asserts! (is-owner) ERR-NOT-AUTHORIZED)
    (map-set approved-recorders recorder approved)
    (print { event: "recorder-updated", recorder: recorder, approved: approved })
    (ok true)
  )
)

;; Suspend or reinstate an operator
(define-public (set-operator-suspended (operator principal) (suspended bool))
  (begin
    (asserts! (is-owner) ERR-NOT-AUTHORIZED)
    (match (map-get? operators operator)
      profile
        (begin
          (map-set operators operator (merge profile { is-suspended: suspended }))
          (print { event: "operator-suspension-changed", operator: operator, suspended: suspended })
          (ok true)
        )
      ERR-NOT-REGISTERED
    )
  )
)

;; Owner can update the community score (0-100) for an operator
(define-public (set-community-score (operator principal) (score uint))
  (begin
    (asserts! (is-owner) ERR-NOT-AUTHORIZED)
    (asserts! (<= score u100) ERR-INVALID-SCORE)
    (match (map-get? operators operator)
      profile
        (begin
          (map-set operators operator (merge profile { community-score: score }))
          (refresh-operator-score operator)
          (print { event: "community-score-updated", operator: operator, score: score })
          (ok true)
        )
      ERR-NOT-REGISTERED
    )
  )
)

;; Update an operator's metadata URI (self-service)
(define-public (set-metadata-uri (uri (string-utf8 256)))
  (begin
    (match (map-get? operators tx-sender)
      profile
        (begin
          (map-set operators tx-sender (merge profile { metadata-uri: uri }))
          (print { event: "metadata-updated", operator: tx-sender, uri: uri })
          (ok true)
        )
      ERR-NOT-REGISTERED
    )
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Operator Registration
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (register-operator (name (string-ascii 64)) (metadata-uri (string-utf8 256)))
  (begin
    (asserts! (is-none (map-get? operators tx-sender)) ERR-ALREADY-REGISTERED)
    (asserts! (> (len name) u0) ERR-INVALID-PARAMS)
    (map-set operators tx-sender
      {
        name:               name,
        registered-at:      stacks-block-height,
        is-suspended:       false,
        total-launches:     u0,
        successful:         u0,
        partial:            u0,
        failed:             u0,
        cancelled:          u0,
        total-raised-stx:   u0,
        total-participants: u0,
        community-score:    u50,           ;; neutral starting community score
        rep-score:          u0,
        tier:               u0,
        rep-balance:        u0,
        metadata-uri:       metadata-uri
      }
    )
    (map-set operator-event-count tx-sender u0)
    (var-set total-operators (+ (var-get total-operators) u1))
    (print { event: "operator-registered", operator: tx-sender, name: name, block: stacks-block-height })
    (ok true)
  )
)

;; Set a delegate address that can call certain operator-level functions
(define-public (set-delegate (delegate principal))
  (begin
    (asserts! (is-some (map-get? operators tx-sender)) ERR-NOT-REGISTERED)
    (map-set operator-delegates tx-sender delegate)
    (print { event: "delegate-set", operator: tx-sender, delegate: delegate })
    (ok true)
  )
)

(define-public (remove-delegate)
  (begin
    (asserts! (is-some (map-get? operators tx-sender)) ERR-NOT-REGISTERED)
    (map-delete operator-delegates tx-sender)
    (print { event: "delegate-removed", operator: tx-sender })
    (ok true)
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Launch Event Lifecycle
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Create a pending launch event (called by operator or their delegate)
(define-public (create-launch-event
    (operator      principal)
    (token-name    (string-ascii 64))
    (token-symbol  (string-ascii 16))
    (target-raise  uint)
  )
  (let (
    (event-id (+ (var-get total-events) u1))
  )
    (asserts! (is-operator-or-delegate operator) ERR-NOT-AUTHORIZED)
    (match (map-get? operators operator)
      profile
        (begin
          (asserts! (not (get is-suspended profile)) ERR-OPERATOR-SUSPENDED)
          (asserts! (> (len token-name) u0)   ERR-INVALID-PARAMS)
          (asserts! (> (len token-symbol) u0) ERR-INVALID-PARAMS)
          (map-set launch-events event-id
            {
              operator:          operator,
              token-name:        token-name,
              token-symbol:      token-symbol,
              started-at:        stacks-block-height,
              finalized-at:      u0,
              target-raise-stx:  target-raise,
              actual-raise-stx:  u0,
              participant-count: u0,
              outcome:           u0,
              is-finalized:      false,
              reward-claimed:    false,
              recorder:          tx-sender,
              notes:             u""
            }
          )
          ;; Index event under operator
          (let ((idx (default-to u0 (map-get? operator-event-count operator))))
            (map-set operator-event-index { operator: operator, index: idx } event-id)
            (map-set operator-event-count operator (+ idx u1))
          )
          (var-set total-events event-id)
          (print {
            event:        "launch-event-created",
            event-id:     event-id,
            operator:     operator,
            token-name:   token-name,
            token-symbol: token-symbol,
            target-raise: target-raise,
            block:        stacks-block-height
          })
          (ok event-id)
        )
      ERR-NOT-REGISTERED
    )
  )
)

;; Finalize a launch event with outcome data (called by an approved recorder)
(define-public (finalize-launch-event
    (event-id          uint)
    (outcome           uint)
    (actual-raise-stx  uint)
    (participant-count uint)
    (notes             (string-utf8 256))
  )
  (begin
    (asserts! (is-recorder) ERR-NOT-AUTHORIZED)
    (asserts!
      (or (is-eq outcome OUTCOME-SUCCESS)
        (or (is-eq outcome OUTCOME-PARTIAL)
          (or (is-eq outcome OUTCOME-FAILED)
              (is-eq outcome OUTCOME-CANCELLED))))
      ERR-INVALID-PARAMS
    )
    (match (map-get? launch-events event-id)
      ev
        (begin
          (asserts! (not (get is-finalized ev)) ERR-ALREADY-FINALIZED)
          (let ((operator (get operator ev)))
            (match (map-get? operators operator)
              profile
                (begin
                  ;; Update event record
                  (map-set launch-events event-id
                    (merge ev
                      {
                        finalized-at:      stacks-block-height,
                        actual-raise-stx:  actual-raise-stx,
                        participant-count: participant-count,
                        outcome:           outcome,
                        is-finalized:      true,
                        recorder:          tx-sender,
                        notes:             notes
                      }
                    )
                  )
                  ;; Update operator aggregate stats
                  (let (
                    (new-successful
                      (+ (get successful profile) (if (is-eq outcome OUTCOME-SUCCESS) u1 u0)))
                    (new-partial
                      (+ (get partial profile)    (if (is-eq outcome OUTCOME-PARTIAL) u1 u0)))
                    (new-failed
                      (+ (get failed profile)     (if (is-eq outcome OUTCOME-FAILED) u1 u0)))
                    (new-cancelled
                      (+ (get cancelled profile)  (if (is-eq outcome OUTCOME-CANCELLED) u1 u0)))
                    (new-total        (+ (get total-launches profile) u1))
                    (new-raised       (+ (get total-raised-stx profile) actual-raise-stx))
                    (new-participants (+ (get total-participants profile) participant-count))
                  )
                    (map-set operators operator
                      (merge profile
                        {
                          total-launches:     new-total,
                          successful:         new-successful,
                          partial:            new-partial,
                          failed:             new-failed,
                          cancelled:          new-cancelled,
                          total-raised-stx:   new-raised,
                          total-participants: new-participants
                        }
                      )
                    )
                    (refresh-operator-score operator)
                    (print {
                      event:        "launch-event-finalized",
                      event-id:     event-id,
                      operator:     operator,
                      outcome:      outcome,
                      actual-raise: actual-raise-stx,
                      participants: participant-count,
                      block:        stacks-block-height
                    })
                    (ok true)
                  )
                )
              ERR-NOT-REGISTERED
            )
          )
        )
      ERR-EVENT-NOT-FOUND
    )
  )
)

;; Claim reputation token reward after a finalized event
(define-public (claim-event-reward (event-id uint))
  (match (map-get? launch-events event-id)
    ev
      (begin
        (asserts! (get is-finalized ev)       ERR-EVENT-NOT-FINALIZED)
        (asserts! (not (get reward-claimed ev)) ERR-ALREADY-REWARDED)
        (let (
          (operator (get operator ev))
          (outcome  (get outcome  ev))
        )
          (asserts! (is-operator-or-delegate operator) ERR-NOT-AUTHORIZED)
          (match (map-get? operators operator)
            profile
              (begin
                (asserts! (not (get is-suspended profile)) ERR-OPERATOR-SUSPENDED)
                ;; Mark reward claimed before any minting/burning
                (map-set launch-events event-id (merge ev { reward-claimed: true }))
                (let (
                  (reward-amount
                    (if (is-eq outcome OUTCOME-SUCCESS)   REWARD-SUCCESS
                      (if (is-eq outcome OUTCOME-PARTIAL)   REWARD-PARTIAL
                        (if (is-eq outcome OUTCOME-CANCELLED) REWARD-CANCELLED
                          REWARD-FAILED))))
                )
                  ;; Mint reward if any
                  (if (> reward-amount u0)
                    (begin
                      (try! (ft-mint? pad-rep-token reward-amount operator))
                      (var-set total-rep-minted (+ (var-get total-rep-minted) reward-amount))
                      (map-set operators operator
                        (merge profile { rep-balance: (ft-get-balance pad-rep-token operator) })
                      )
                    )
                    true
                  )
                  ;; Apply penalty burn on failure
                  (if (is-eq outcome OUTCOME-FAILED)
                    (let (
                      (balance     (ft-get-balance pad-rep-token operator))
                      (burn-amount (uint-min PENALTY-FAILED balance))
                    )
                      (if (> burn-amount u0)
                        (begin
                          (try! (ft-burn? pad-rep-token burn-amount operator))
                          (var-set total-rep-burned (+ (var-get total-rep-burned) burn-amount))
                          (map-set operators operator
                            (merge profile { rep-balance: (ft-get-balance pad-rep-token operator) })
                          )
                        )
                        true
                      )
                    )
                    true
                  )
                  (print {
                    event:          "reward-claimed",
                    event-id:       event-id,
                    operator:       operator,
                    outcome:        outcome,
                    reward-minted:  reward-amount
                  })
                  (ok reward-amount)
                )
              )
            ERR-NOT-REGISTERED
          )
        )
      )
    ERR-EVENT-NOT-FOUND
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Read-Only Views
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (get-operator (operator principal))
  (map-get? operators operator)
)

(define-read-only (get-launch-event (event-id uint))
  (map-get? launch-events event-id)
)

(define-read-only (get-operator-event-count (operator principal))
  (default-to u0 (map-get? operator-event-count operator))
)

(define-read-only (get-operator-event-id (operator principal) (index uint))
  (map-get? operator-event-index { operator: operator, index: index })
)

(define-read-only (get-rep-score (operator principal))
  (match (map-get? operators operator)
    profile (some (get rep-score profile))
    none
  )
)

(define-read-only (get-tier (operator principal))
  (match (map-get? operators operator)
    profile (some (get tier profile))
    none
  )
)

(define-read-only (get-tier-name (tier uint))
  (if (is-eq tier u4) (ok "Platinum")
    (if (is-eq tier u3) (ok "Gold")
      (if (is-eq tier u2) (ok "Silver")
        (if (is-eq tier u1) (ok "Bronze")
          (ok "Unranked")
        )
      )
    )
  )
)

(define-read-only (get-delegate (operator principal))
  (map-get? operator-delegates operator)
)

(define-read-only (is-approved-recorder (recorder principal))
  (default-to false (map-get? approved-recorders recorder))
)

(define-read-only (get-protocol-stats)
  {
    total-operators:  (var-get total-operators),
    total-events:     (var-get total-events),
    total-rep-minted: (var-get total-rep-minted),
    total-rep-burned: (var-get total-rep-burned),
    circulating-rep:  (ft-get-supply pad-rep-token)
  }
)

;; Preview the current computed score for an operator without writing state
(define-read-only (preview-rep-score (operator principal))
  (match (map-get? operators operator)
    profile
      (some
        (compute-rep-score
          (get successful        profile)
          (get partial           profile)
          (get failed            profile)
          (get cancelled         profile)
          (get total-raised-stx  profile)
          (get total-participants profile)
          (get community-score   profile)
          (get registered-at     profile)
        )
      )
    none
  )
)

;; Return a performance summary with ratios in basis points (1 bp = 0.01%)
(define-read-only (get-performance-summary (operator principal))
  (match (map-get? operators operator)
    profile
      (let (
        (total  (get total-launches profile))
        (graded (+ (get successful profile) (+ (get partial profile) (get failed profile))))
      )
        (some {
          total-launches:      total,
          success-rate-bp:     (if (> graded u0) (/ (* (get successful profile) u10000) graded) u0),
          partial-rate-bp:     (if (> graded u0) (/ (* (get partial    profile) u10000) graded) u0),
          failure-rate-bp:     (if (> graded u0) (/ (* (get failed     profile) u10000) graded) u0),
          cancel-rate-bp:      (if (> total u0)  (/ (* (get cancelled  profile) u10000) total)  u0),
          avg-raise-per-event: (if (> total u0) (/ (get total-raised-stx   profile) total) u0),
          avg-participants:    (if (> total u0) (/ (get total-participants  profile) total) u0),
          rep-score:           (get rep-score profile),
          tier:                (get tier     profile)
        })
      )
    none
  )
)
