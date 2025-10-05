;; NanoTrade - Decentralized Fair Trade Verification Platform
;; A blockchain-based system for transparent supply chain verification

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-stake (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-score (err u105))
(define-constant err-threshold-not-met (err u106))
(define-constant err-invalid-amount (err u107))

;; Minimum stake required for verification (in microSTX)
(define-constant min-stake-amount u1000000)

;; Data Variables
(define-data-var platform-fee-percentage uint u5) ;; 5% platform fee

;; Data Maps

;; Producer profiles with verification scores
(define-map producers
  { producer-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 100),
    labor-score: uint,
    environmental-score: uint,
    community-score: uint,
    total-verification-count: uint,
    registration-block: uint,
    active: bool
  }
)

;; Supply chain claims requiring verification
(define-map supply-chain-claims
  { claim-id: uint }
  {
    producer-id: uint,
    claim-type: (string-ascii 50),
    description: (string-ascii 500),
    evidence-hash: (string-ascii 64),
    required-verifications: uint,
    current-verifications: uint,
    stake-pool: uint,
    premium-amount: uint,
    verified: bool,
    created-at: uint
  }
)

;; Verifier stakes on claims
(define-map verifier-stakes
  { claim-id: uint, verifier: principal }
  {
    stake-amount: uint,
    vote: bool,
    timestamp: uint
  }
)

;; Premium payments tracking
(define-map premium-payments
  { payment-id: uint }
  {
    producer-id: uint,
    amount: uint,
    verification-score: uint,
    paid-at: uint,
    claimed: bool
  }
)

;; Impact projects funded by premiums
(define-map impact-projects
  { project-id: uint }
  {
    producer-id: uint,
    project-type: (string-ascii 50),
    description: (string-ascii 500),
    funding-amount: uint,
    completion-status: uint,
    created-at: uint
  }
)

;; Counters
(define-data-var producer-counter uint u0)
(define-data-var claim-counter uint u0)
(define-data-var payment-counter uint u0)
(define-data-var project-counter uint u0)

;; Read-only functions

(define-read-only (get-producer (producer-id uint))
  (map-get? producers { producer-id: producer-id })
)

(define-read-only (get-claim (claim-id uint))
  (map-get? supply-chain-claims { claim-id: claim-id })
)

(define-read-only (get-verifier-stake (claim-id uint) (verifier principal))
  (map-get? verifier-stakes { claim-id: claim-id, verifier: verifier })
)

(define-read-only (get-premium-payment (payment-id uint))
  (map-get? premium-payments { payment-id: payment-id })
)

(define-read-only (get-impact-project (project-id uint))
  (map-get? impact-projects { project-id: project-id })
)

(define-read-only (calculate-overall-score (labor uint) (environmental uint) (community uint))
  (/ (+ labor environmental community) u3)
)

(define-read-only (get-platform-fee-percentage)
  (ok (var-get platform-fee-percentage))
)

;; Public functions

;; Register a new producer
(define-public (register-producer (name (string-ascii 100)) (location (string-ascii 100)))
  (let
    (
      (new-id (+ (var-get producer-counter) u1))
    )
    (asserts! (is-none (map-get? producers { producer-id: new-id })) err-already-exists)
    (map-set producers
      { producer-id: new-id }
      {
        owner: tx-sender,
        name: name,
        location: location,
        labor-score: u50,
        environmental-score: u50,
        community-score: u50,
        total-verification-count: u0,
        registration-block: block-height,
        active: true
      }
    )
    (var-set producer-counter new-id)
    (ok new-id)
  )
)

;; Submit a supply chain claim for verification
(define-public (submit-claim 
    (producer-id uint) 
    (claim-type (string-ascii 50))
    (description (string-ascii 500))
    (evidence-hash (string-ascii 64))
    (required-verifications uint)
    (premium-amount uint))
  (let
    (
      (producer (unwrap! (map-get? producers { producer-id: producer-id }) err-not-found))
      (new-claim-id (+ (var-get claim-counter) u1))
    )
    (asserts! (is-eq (get owner producer) tx-sender) err-unauthorized)
    (asserts! (get active producer) err-unauthorized)
    (asserts! (> required-verifications u0) err-invalid-amount)
    
    (map-set supply-chain-claims
      { claim-id: new-claim-id }
      {
        producer-id: producer-id,
        claim-type: claim-type,
        description: description,
        evidence-hash: evidence-hash,
        required-verifications: required-verifications,
        current-verifications: u0,
        stake-pool: u0,
        premium-amount: premium-amount,
        verified: false,
        created-at: block-height
      }
    )
    (var-set claim-counter new-claim-id)
    (ok new-claim-id)
  )
)

;; Stake tokens to verify a claim
(define-public (stake-and-verify (claim-id uint) (vote bool) (stake-amount uint))
  (let
    (
      (claim (unwrap! (map-get? supply-chain-claims { claim-id: claim-id }) err-not-found))
      (existing-stake (map-get? verifier-stakes { claim-id: claim-id, verifier: tx-sender }))
    )
    (asserts! (is-none existing-stake) err-already-exists)
    (asserts! (>= stake-amount min-stake-amount) err-insufficient-stake)
    (asserts! (not (get verified claim)) err-already-exists)
    
    ;; Transfer stake to contract
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    
    ;; Record verifier stake
    (map-set verifier-stakes
      { claim-id: claim-id, verifier: tx-sender }
      {
        stake-amount: stake-amount,
        vote: vote,
        timestamp: block-height
      }
    )
    
    ;; Update claim verification count
    (let
      (
        (new-verification-count (if vote (+ (get current-verifications claim) u1) (get current-verifications claim)))
        (new-stake-pool (+ (get stake-pool claim) stake-amount))
      )
      (map-set supply-chain-claims
        { claim-id: claim-id }
        (merge claim {
          current-verifications: new-verification-count,
          stake-pool: new-stake-pool
        })
      )
      (ok true)
    )
  )
)

;; Finalize claim verification and release premium
(define-public (finalize-claim-verification (claim-id uint))
  (let
    (
      (claim (unwrap! (map-get? supply-chain-claims { claim-id: claim-id }) err-not-found))
      (producer (unwrap! (map-get? producers { producer-id: (get producer-id claim) }) err-not-found))
    )
    (asserts! (not (get verified claim)) err-already-exists)
    (asserts! (>= (get current-verifications claim) (get required-verifications claim)) err-threshold-not-met)
    
    ;; Mark claim as verified
    (map-set supply-chain-claims
      { claim-id: claim-id }
      (merge claim { verified: true })
    )
    
    ;; Create premium payment record
    (let
      (
        (payment-id (+ (var-get payment-counter) u1))
        (overall-score (calculate-overall-score 
          (get labor-score producer)
          (get environmental-score producer)
          (get community-score producer)))
      )
      (map-set premium-payments
        { payment-id: payment-id }
        {
          producer-id: (get producer-id claim),
          amount: (get premium-amount claim),
          verification-score: overall-score,
          paid-at: block-height,
          claimed: false
        }
      )
      (var-set payment-counter payment-id)
      
      ;; Update producer verification count
      (map-set producers
        { producer-id: (get producer-id claim) }
        (merge producer {
          total-verification-count: (+ (get total-verification-count producer) u1)
        })
      )
      
      (ok payment-id)
    )
  )
)

;; Claim premium payment
(define-public (claim-premium (payment-id uint))
  (let
    (
      (payment (unwrap! (map-get? premium-payments { payment-id: payment-id }) err-not-found))
      (producer (unwrap! (map-get? producers { producer-id: (get producer-id payment) }) err-not-found))
    )
    (asserts! (is-eq (get owner producer) tx-sender) err-unauthorized)
    (asserts! (not (get claimed payment)) err-already-exists)
    
    ;; Calculate platform fee
    (let
      (
        (fee-amount (/ (* (get amount payment) (var-get platform-fee-percentage)) u100))
        (producer-amount (- (get amount payment) fee-amount))
      )
      ;; Transfer premium to producer
      (try! (as-contract (stx-transfer? producer-amount tx-sender (get owner producer))))
      
      ;; Mark payment as claimed
      (map-set premium-payments
        { payment-id: payment-id }
        (merge payment { claimed: true })
      )
      
      (ok producer-amount)
    )
  )
)

;; Update producer scores after verification
(define-public (update-producer-scores 
    (producer-id uint)
    (labor-score uint)
    (environmental-score uint)
    (community-score uint))
  (let
    (
      (producer (unwrap! (map-get? producers { producer-id: producer-id }) err-not-found))
    )
    (asserts! (is-eq (get owner producer) tx-sender) err-unauthorized)
    (asserts! (and (<= labor-score u100) (<= environmental-score u100) (<= community-score u100)) err-invalid-score)
    
    (map-set producers
      { producer-id: producer-id }
      (merge producer {
        labor-score: labor-score,
        environmental-score: environmental-score,
        community-score: community-score
      })
    )
    (ok true)
  )
)

;; Create impact project funded by premiums
(define-public (create-impact-project
    (producer-id uint)
    (project-type (string-ascii 50))
    (description (string-ascii 500))
    (funding-amount uint))
  (let
    (
      (producer (unwrap! (map-get? producers { producer-id: producer-id }) err-not-found))
      (project-id (+ (var-get project-counter) u1))
    )
    (asserts! (is-eq (get owner producer) tx-sender) err-unauthorized)
    (asserts! (> funding-amount u0) err-invalid-amount)
    
    ;; Transfer funding from producer
    (try! (stx-transfer? funding-amount tx-sender (as-contract tx-sender)))
    
    (map-set impact-projects
      { project-id: project-id }
      {
        producer-id: producer-id,
        project-type: project-type,
        description: description,
        funding-amount: funding-amount,
        completion-status: u0,
        created-at: block-height
      }
    )
    (var-set project-counter project-id)
    (ok project-id)
  )
)

;; Update impact project completion status
(define-public (update-project-status (project-id uint) (completion-status uint))
  (let
    (
      (project (unwrap! (map-get? impact-projects { project-id: project-id }) err-not-found))
      (producer (unwrap! (map-get? producers { producer-id: (get producer-id project) }) err-not-found))
    )
    (asserts! (is-eq (get owner producer) tx-sender) err-unauthorized)
    (asserts! (<= completion-status u100) err-invalid-score)
    
    (map-set impact-projects
      { project-id: project-id }
      (merge project { completion-status: completion-status })
    )
    (ok true)
  )
)

;; Direct producer tipping from consumers
(define-public (tip-producer (producer-id uint) (tip-amount uint))
  (let
    (
      (producer (unwrap! (map-get? producers { producer-id: producer-id }) err-not-found))
    )
    (asserts! (> tip-amount u0) err-invalid-amount)
    (asserts! (get active producer) err-unauthorized)
    
    ;; Transfer tip directly to producer
    (try! (stx-transfer? tip-amount tx-sender (get owner producer)))
    (ok true)
  )
)

;; Admin function to update platform fee
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u20) err-invalid-amount) ;; Max 20% fee
    (var-set platform-fee-percentage new-fee)
    (ok true)
  )
)

;; Deactivate a producer (admin or self)
(define-public (deactivate-producer (producer-id uint))
  (let
    (
      (producer (unwrap! (map-get? producers { producer-id: producer-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get owner producer))) err-unauthorized)
    
    (map-set producers
      { producer-id: producer-id }
      (merge producer { active: false })
    )
    (ok true)
  )
)