;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; SunCoop - Solar Power Co-op (single-contract implementation)
;;
;; Concept:
;; - Tokenized ownership of rural solar farms using a simple fungible share token.
;; - Members mint shares by contributing to farm offerings, subject to per-farm caps.
;; - Transferable shares; read APIs for balances, farms, holdings.
;; - Minimal governance: proposals with token-weighted voting.
;;
;; Constraints:
;; - No cross-contract calls or trait usage.
;; - Clean, simple implementation focused on core features.
;; - Clarity v3 compatible syntax.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants and error codes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-constant TOKEN-NAME "SunCoop Share")
(define-constant TOKEN-SYMBOL "SUN")
(define-constant DECIMALS u6)

;; Generic error codes
(define-constant ERR-NOT-ALLOWED u100)
(define-constant ERR-INVALID-INPUT u101)
(define-constant ERR-OVERFLOW u102)
(define-constant ERR-UNDERFLOW u103)
(define-constant ERR-NOT-FOUND u104)

;; Token errors
(define-constant ERR-AMOUNT-ZERO u200)
(define-constant ERR-INSUFFICIENT-BALANCE u201)

;; Farm errors
(define-constant ERR-UNKNOWN-FARM u300)
(define-constant ERR-FARM-INACTIVE u301)
(define-constant ERR-FARM-AMOUNT-ZERO u302)
(define-constant ERR-FARM-CAP-EXCEEDED u303)

;; Governance errors
(define-constant ERR-PROPOSAL-NOT-FOUND u400)
(define-constant ERR-VOTING-NOT-STARTED u401)
(define-constant ERR-VOTING-ENDED u402)
(define-constant ERR-ALREADY-VOTED u403)
(define-constant ERR-EXECUTION-NOT-READY u404)
(define-constant ERR-ALREADY-EXECUTED u405)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; State: Token ledger
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-data-var total-supply uint u0)
(define-map balances principal uint)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; State: Farms and holdings
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Farm meta: per-farm capped share issuance
;; fields:
;; - name: ascii up to 64 chars
;; - capacity-kw: installed capacity (kW) metadata
;; - total-shares: cap for shares that may be minted for this farm
;; - issued-shares: number of shares already minted for this farm
;; - active: whether farm is open for contributions
(define-map farms uint
  {
    name: (string-ascii 64),
    capacity-kw: uint,
    total-shares: uint,
    issued-shares: uint,
    active: bool
  }
)

(define-data-var next-farm-id uint u0)

;; Holdings per farm per owner (for informational accounting)
(define-map farm-holdings { farm-id: uint, owner: principal } uint)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; State: Governance
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Emulated governance clock (monotonic). In production, use native block height.
(define-data-var current-block uint u0)

;; Simple proposals with a voting window
(define-map proposals uint
  {
    title: (string-ascii 64),
    description: (string-ascii 256),
    start-block: uint,
    end-block: uint,
    for-votes: uint,
    against-votes: uint,
    executed: bool
  }
)

(define-data-var next-proposal-id uint u0)

;; Track per-voter choice and weight at vote time
(define-map votes { proposal-id: uint, voter: principal }
  { voted: bool, support: bool, weight: uint })

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Unwrap an optional uint to a default
(define-private (or-uint (maybe (optional uint)) (def uint))
  (match maybe v v def))

(define-read-only (get-name) (ok TOKEN-NAME))
(define-read-only (get-symbol) (ok TOKEN-SYMBOL))
(define-read-only (get-decimals) (ok DECIMALS))

(define-read-only (get-total-supply) (ok (var-get total-supply)))

(define-read-only (get-balance (who principal))
  (ok (or-uint (map-get? balances who) u0)))

(define-read-only (get-farm-count)
  (ok (var-get next-farm-id)))

(define-read-only (get-proposal-count)
  (ok (var-get next-proposal-id)))

(define-read-only (get-current-block)
  (ok (var-get current-block)))

(define-read-only (get-farm (farm-id uint))
  (map-get? farms farm-id))

(define-read-only (get-farm-holdings (farm-id uint) (who principal))
  (ok (or-uint (map-get? farm-holdings {farm-id: farm-id, owner: who}) u0)))

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id))

(define-read-only (get-vote (proposal-id uint) (who principal))
  (map-get? votes {proposal-id: proposal-id, voter: who}))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Token: transfer between principals
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (transfer (amount uint) (recipient principal))
  (begin
    (asserts! (> amount u0) (err ERR-AMOUNT-ZERO))
    (let
      (
        (sender tx-sender)
        (from-bal (or-uint (map-get? balances tx-sender) u0))
      )
      (asserts! (>= from-bal amount) (err ERR-INSUFFICIENT-BALANCE))
      (let
        (
          (to-bal (or-uint (map-get? balances recipient) u0))
          (new-from (- from-bal amount))
          (new-to (+ to-bal amount))
        )
        (map-set balances sender new-from)
        (map-set balances recipient new-to)
        (ok true)
      )
    )
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Farms: creation and contribution (share mint)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (create-farm (name (string-ascii 64)) (capacity-kw uint) (total-shares uint))
  (begin
    (asserts! (> total-shares u0) (err ERR-INVALID-INPUT))
    (let
      (
        (fid (+ (var-get next-farm-id) u1))
      )
      (var-set next-farm-id fid)
      (map-set farms fid {
        name: name,
        capacity-kw: capacity-kw,
        total-shares: total-shares,
        issued-shares: u0,
        active: true
      })
      (ok fid)
    )
  )
)

(define-public (deactivate-farm (farm-id uint))
  (match (map-get? farms farm-id)
    farm
      (begin
        (if (get active farm)
          (map-set farms farm-id { name: (get name farm), capacity-kw: (get capacity-kw farm), total-shares: (get total-shares farm), issued-shares: (get issued-shares farm), active: false })
          (map-set farms farm-id farm)
        )
        (ok true)
      )
    (err ERR-UNKNOWN-FARM)
  )
)

(define-public (activate-farm (farm-id uint))
  (match (map-get? farms farm-id)
    farm
      (begin
        (if (not (get active farm))
          (map-set farms farm-id { name: (get name farm), capacity-kw: (get capacity-kw farm), total-shares: (get total-shares farm), issued-shares: (get issued-shares farm), active: true })
          (map-set farms farm-id farm)
        )
        (ok true)
      )
    (err ERR-UNKNOWN-FARM)
  )
)

;; Contribute to a farm and mint shares to tx-sender up to the farm cap
(define-public (contribute (farm-id uint) (amount uint))
  (begin
    (asserts! (> amount u0) (err ERR-FARM-AMOUNT-ZERO))
    (match (map-get? farms farm-id)
      farm
        (begin
          (asserts! (get active farm) (err ERR-FARM-INACTIVE))
          (let
            (
              (remaining (- (get total-shares farm) (get issued-shares farm)))
            )
            (asserts! (<= amount remaining) (err ERR-FARM-CAP-EXCEEDED))
            ;; Update farm issued-shares
            (map-set farms farm-id {
              name: (get name farm),
              capacity-kw: (get capacity-kw farm),
              total-shares: (get total-shares farm),
              issued-shares: (+ (get issued-shares farm) amount),
              active: (get active farm)
            })
            ;; Mint to sender
(let
              (
                (sender tx-sender)
                (prev (or-uint (map-get? balances tx-sender) u0))
                (prev-holding (or-uint (map-get? farm-holdings {farm-id: farm-id, owner: tx-sender}) u0))
                (supply (var-get total-supply))
              )
              (map-set balances sender (+ prev amount))
              (map-set farm-holdings {farm-id: farm-id, owner: sender} (+ prev-holding amount))
              (var-set total-supply (+ supply amount))
              (ok true)
            )
          )
        )
      (err ERR-UNKNOWN-FARM)
    )
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Governance: proposals and voting
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (propose (title (string-ascii 64)) (description (string-ascii 256)) (start-block uint) (end-block uint))
  (begin
    (asserts! (> end-block start-block) (err ERR-INVALID-INPUT))
    (let ((pid (+ (var-get next-proposal-id) u1)))
      (var-set next-proposal-id pid)
      (map-set proposals pid {
        title: title,
        description: description,
        start-block: start-block,
        end-block: end-block,
        for-votes: u0,
        against-votes: u0,
        executed: false
      })
      (ok pid)
    )
  )
)

;; Advance the emulated governance clock (monotonic)
(define-public (tick (new-block uint))
  (begin
    (asserts! (>= new-block (var-get current-block)) (err ERR-INVALID-INPUT))
    (var-set current-block new-block)
    (ok (var-get current-block))
  )
)

(define-public (vote (proposal-id uint) (support bool))
  (match (map-get? proposals proposal-id)
    prop
(let
        (
          (bh (var-get current-block))
          (start (get start-block prop))
          (end (get end-block prop))
          (vkey {proposal-id: proposal-id, voter: tx-sender})
        )
        (asserts! (>= bh start) (err ERR-VOTING-NOT-STARTED))
        (asserts! (<= bh end) (err ERR-VOTING-ENDED))
        (match (map-get? votes vkey)
          vrec (err ERR-ALREADY-VOTED)
(let
            (
              (weight (or-uint (map-get? balances tx-sender) u0))
            )
            (map-set votes vkey { voted: true, support: support, weight: weight })
            (if support
              (map-set proposals proposal-id { title: (get title prop), description: (get description prop), start-block: start, end-block: end, for-votes: (+ (get for-votes prop) weight), against-votes: (get against-votes prop), executed: (get executed prop) })
              (map-set proposals proposal-id { title: (get title prop), description: (get description prop), start-block: start, end-block: end, for-votes: (get for-votes prop), against-votes: (+ (get against-votes prop) weight), executed: (get executed prop) })
            )
            (ok true)
          )
        )
      )
    (err ERR-PROPOSAL-NOT-FOUND)
  )
)

(define-public (execute (proposal-id uint))
  (match (map-get? proposals proposal-id)
    prop
(let
        ((bh (var-get current-block)))
        (asserts! (> bh (get end-block prop)) (err ERR-EXECUTION-NOT-READY))
        (asserts! (not (get executed prop)) (err ERR-ALREADY-EXECUTED))
        (map-set proposals proposal-id {
          title: (get title prop),
          description: (get description prop),
          start-block: (get start-block prop),
          end-block: (get end-block prop),
          for-votes: (get for-votes prop),
          against-votes: (get against-votes prop),
          executed: true
        })
        (ok true)
      )
    (err ERR-PROPOSAL-NOT-FOUND)
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Additional read-only helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (has-voted (proposal-id uint) (who principal))
  (match (map-get? votes {proposal-id: proposal-id, voter: who})
    vrec (ok (get voted vrec))
    (ok false)
  )
)

(define-read-only (voting-power (who principal))
  (ok (or-uint (map-get? balances who) u0)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; End of contract
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
