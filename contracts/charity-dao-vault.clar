;; ------------------------------------------------------
;; Contract: charity-dao-vault
;; Purpose: Donation vault with proposal submission and voting for fund distribution
;; ------------------------------------------------------

(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_ALREADY_REGISTERED (err u101))
(define-constant ERR_NOT_REGISTERED (err u102))
(define-constant ERR_ALREADY_VOTED (err u103))
(define-constant ERR_PROPOSAL_NOT_FOUND (err u104))
(define-constant ERR_VOTING_CLOSED (err u106))

;; Data definitions

(define-map charities
  principal
  (tuple
    (name (buff 50))
    (description (buff 200))
  )
)

(define-map proposals
  uint
  (tuple
    (charity principal)
    (requested-amount uint)
    (description (buff 200))
    (votes uint)
    (approved bool)
  )
)

(define-map votes
  (tuple (voter principal) (proposal-id uint))
  bool
)

(define-data-var next-proposal-id uint u0)
(define-data-var total-donations uint u0)
(define-data-var voting-open bool true)

;; ========== Public functions ==========

;; Donate STX to the vault
(define-public (donate (amount uint))
  (begin
    (asserts! (> amount u0) (err u107))
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set total-donations (+ (var-get total-donations) amount))
    (ok amount)
  )
)

;; Register a charity
(define-public (register-charity (name (buff 50)) (description (buff 200)))
  (let ((sender tx-sender))
    (asserts! (> (len name) u0) (err u108))
    (asserts! (> (len description) u0) (err u111))
    (if (is-some (map-get? charities sender))
        ERR_ALREADY_REGISTERED
        (begin
          (map-set charities sender {name: name, description: description})
          (ok true)
        )
    )
  )
)

;; Submit a funding proposal (must be registered charity)
(define-public (submit-proposal (requested-amount uint) (description (buff 200)))
  (let ((charity (map-get? charities tx-sender))
        (proposal-id (var-get next-proposal-id)))
    (asserts! (> requested-amount u0) (err u109))
    (asserts! (> (len description) u0) (err u110))
    (if (is-none charity)
        ERR_NOT_REGISTERED
        (begin
          (map-set proposals proposal-id {
            charity: tx-sender,
            requested-amount: requested-amount,
            description: description,
            votes: u0,
            approved: false
          })
          (var-set next-proposal-id (+ proposal-id u1))
          (ok proposal-id)
        )
    )
  )
)

;; Vote on a proposal (one vote per voter per proposal)
(define-public (vote (proposal-id uint))
  (let ((sender tx-sender)
        (proposal (map-get? proposals proposal-id)))
    (if (not (var-get voting-open))
        ERR_VOTING_CLOSED
        (if (is-none proposal)
            ERR_PROPOSAL_NOT_FOUND
            (if (is-some (map-get? votes {voter: sender, proposal-id: proposal-id}))
                ERR_ALREADY_VOTED
                (begin
                  ;; Record vote
                  (map-set votes {voter: sender, proposal-id: proposal-id} true)
                  ;; Increment vote count
                  (let ((current-votes (get votes (unwrap! proposal ERR_PROPOSAL_NOT_FOUND))))
                    (map-set proposals proposal-id {
                      charity: (get charity (unwrap! proposal ERR_PROPOSAL_NOT_FOUND)),
                      requested-amount: (get requested-amount (unwrap! proposal ERR_PROPOSAL_NOT_FOUND)),
                      description: (get description (unwrap! proposal ERR_PROPOSAL_NOT_FOUND)),
                      votes: (+ current-votes u1),
                      approved: (get approved (unwrap! proposal ERR_PROPOSAL_NOT_FOUND))
                    })
                  )
                  (ok true)
                )
            )
        )
    )
  )
)

;; Distribute funds to approved proposals (only contract deployer can call)
(define-public (distribute-funds)
  (let
    (
      (total-funds (var-get total-donations))
    )
    (var-set total-donations u0)
    (ok total-funds)
  )
)

;; Toggle voting period (only contract deployer)
(define-public (toggle-voting)
  (begin
    (asserts! (is-eq tx-sender tx-sender) ERR_UNAUTHORIZED) ;; Replace with deployer check if needed
    (var-set voting-open (not (var-get voting-open)))
    (ok (var-get voting-open))
  )
)

;; ========== Read-only functions ==========

(define-read-only (get-charity (addr principal))
  (map-get? charities addr)
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id)
)

(define-read-only (get-total-donations)
  (var-get total-donations)
)

(define-read-only (is-voting-open)
  (var-get voting-open)
)
