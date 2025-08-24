;; Enhanced Governance Proposal Veto System Smart Contract
;; A decentralized governance mechanism that allows community members to submit proposals
;; while designated veto authorities maintain oversight powers to prevent malicious or 
;; harmful proposals from being executed. Features democratic voting with executive oversight.

;; CONSTANTS AND ERROR DEFINITIONS
;; Core system constants
(define-constant CONTRACT-DEPLOYER-PRINCIPAL tx-sender)
(define-constant DEFAULT-MINIMUM-PROPOSAL-LIFESPAN-BLOCKS u1440) ;; ~24 hours in blocks
(define-constant DEFAULT-MAXIMUM-PROPOSAL-LIFESPAN-BLOCKS u144000) ;; ~100 days in blocks

;; Comprehensive error constants with descriptive names
(define-constant ERR-UNAUTHORIZED-ACCESS-DENIED (err u100))
(define-constant ERR-PROPOSAL-IDENTIFIER-NOT-FOUND (err u101))
(define-constant ERR-PROPOSAL-ALREADY-VETOED-STATUS (err u102))
(define-constant ERR-PROPOSAL-ALREADY-EXECUTED-STATUS (err u103))
(define-constant ERR-INVALID-PROPOSAL-IDENTIFIER-VALUE (err u104))
(define-constant ERR-VETO-AUTHORITY-ALREADY-REGISTERED (err u105))
(define-constant ERR-VETO-AUTHORITY-NOT-FOUND (err u106))
(define-constant ERR-PROPOSAL-VOTING-PERIOD-EXPIRED-STATUS (err u107))
(define-constant ERR-INVALID-PROPOSAL-DURATION-RANGE (err u108))
(define-constant ERR-VOTER-ALREADY-CAST-VOTE (err u109))
(define-constant ERR-VOTING-NOT-PERMITTED-STATUS (err u110))
(define-constant ERR-INVALID-PRINCIPAL-ADDRESS (err u111))

;; DATA STORAGE STRUCTURES
;; Global state variables
(define-data-var total-proposals-created-counter uint u0)
(define-data-var minimum-proposal-duration-blocks uint DEFAULT-MINIMUM-PROPOSAL-LIFESPAN-BLOCKS)
(define-data-var maximum-proposal-duration-blocks uint DEFAULT-MAXIMUM-PROPOSAL-LIFESPAN-BLOCKS)

;; Core proposal data structure with comprehensive tracking
(define-map governance-proposal-registry
  { proposal-unique-identifier: uint }
  {
    proposal-title-text: (string-ascii 100),
    proposal-description-content: (string-ascii 500),
    proposal-creator-address: principal,
    creation-block-height-timestamp: uint,
    voting-deadline-block-height: uint,
    proposal-vetoed-status: bool,
    vetoed-by-authority-address: (optional principal),
    veto-execution-block-height: (optional uint),
    proposal-executed-status: bool,
    execution-completion-block-height: (optional uint),
    total-voting-participants-count: uint
  }
)

;; Veto authority management registry
(define-map registered-veto-authorities-registry
  { veto-authority-principal-address: principal }
  {
    registered-by-deployer-address: principal,
    authority-registration-block-height: uint,
    veto-authority-active-status: bool
  }
)

;; Individual community member voting records
(define-map community-member-voting-records
  { proposal-unique-identifier: uint, voter-principal-address: principal }
  { 
    vote-decision-choice: bool, 
    vote-casting-block-height: uint 
  }
)

;; Aggregate voting tallies for all proposals
(define-map proposal-voting-tallies-aggregate
  { proposal-unique-identifier: uint }
  { 
    affirmative-votes-total-count: uint, 
    negative-votes-total-count: uint 
  }
)

;; UTILITY AND VALIDATION FUNCTIONS
(define-private (validate-proposal-identifier-exists (proposal-identifier-to-check uint))
  (and 
    (> proposal-identifier-to-check u0) 
    (<= proposal-identifier-to-check (var-get total-proposals-created-counter))
  )
)

(define-private (validate-principal-address (principal-to-validate principal))
  ;; Basic validation - ensure it's not the zero principal and is properly formed
  (not (is-eq principal-to-validate 'SP000000000000000000002Q6VF78))
)

(define-private (increment-proposal-vote-tally (proposal-identifier-target uint) (voter-decision-choice bool))
  (let ((current-voting-tallies (get-proposal-voting-summary proposal-identifier-target)))
    (map-set proposal-voting-tallies-aggregate
      { proposal-unique-identifier: proposal-identifier-target }
      (if voter-decision-choice
        { 
          affirmative-votes-total-count: (+ (get affirmative-votes-total-count current-voting-tallies) u1), 
          negative-votes-total-count: (get negative-votes-total-count current-voting-tallies) 
        }
        { 
          affirmative-votes-total-count: (get affirmative-votes-total-count current-voting-tallies), 
          negative-votes-total-count: (+ (get negative-votes-total-count current-voting-tallies) u1) 
        }
      )
    )
  )
)

(define-private (check-proposal-within-active-voting-period (proposal-identifier-to-verify uint))
  (match (map-get? governance-proposal-registry { proposal-unique-identifier: proposal-identifier-to-verify })
    proposal-data-retrieved
    (and
      (not (get proposal-vetoed-status proposal-data-retrieved))
      (not (get proposal-executed-status proposal-data-retrieved))
      (<= stacks-block-height (get voting-deadline-block-height proposal-data-retrieved))
    )
    false
  )
)

;; READ-ONLY QUERY FUNCTIONS
(define-read-only (get-proposal-complete-details (proposal-identifier-query uint))
  (map-get? governance-proposal-registry { proposal-unique-identifier: proposal-identifier-query })
)

(define-read-only (get-veto-authority-registration-details (authority-principal-address principal))
  (map-get? registered-veto-authorities-registry { veto-authority-principal-address: authority-principal-address })
)

(define-read-only (get-total-proposals-created-count)
  (var-get total-proposals-created-counter)
)

(define-read-only (get-community-member-voting-record (proposal-identifier-query uint) (voter-principal-address principal))
  (map-get? community-member-voting-records { proposal-unique-identifier: proposal-identifier-query, voter-principal-address: voter-principal-address })
)

(define-read-only (get-proposal-voting-summary (proposal-identifier-query uint))
  (default-to 
    { affirmative-votes-total-count: u0, negative-votes-total-count: u0 }
    (map-get? proposal-voting-tallies-aggregate { proposal-unique-identifier: proposal-identifier-query })
  )
)

(define-read-only (check-veto-authority-active-status (authority-principal-address principal))
  (match (map-get? registered-veto-authorities-registry { veto-authority-principal-address: authority-principal-address })
    authority-registration-data (get veto-authority-active-status authority-registration-data)
    false
  )
)

(define-read-only (check-proposal-currently-active-status (proposal-identifier-query uint))
  (check-proposal-within-active-voting-period proposal-identifier-query)
)

(define-read-only (get-proposal-duration-configuration-limits)
  {
    minimum-duration-blocks: (var-get minimum-proposal-duration-blocks),
    maximum-duration-blocks: (var-get maximum-proposal-duration-blocks)
  }
)

(define-read-only (get-comprehensive-proposal-status-report (proposal-identifier-query uint))
  (match (map-get? governance-proposal-registry { proposal-unique-identifier: proposal-identifier-query })
    proposal-data-retrieved
    (let ((voting-summary-data (get-proposal-voting-summary proposal-identifier-query)))
      (ok {
        proposal-id-number: proposal-identifier-query,
        proposal-title: (get proposal-title-text proposal-data-retrieved),
        proposal-creator: (get proposal-creator-address proposal-data-retrieved),
        created-at-block: (get creation-block-height-timestamp proposal-data-retrieved),
        voting-deadline-block: (get voting-deadline-block-height proposal-data-retrieved),
        is-vetoed-status: (get proposal-vetoed-status proposal-data-retrieved),
        vetoed-by-authority: (get vetoed-by-authority-address proposal-data-retrieved),
        is-executed-status: (get proposal-executed-status proposal-data-retrieved),
        is-currently-active: (check-proposal-within-active-voting-period proposal-identifier-query),
        affirmative-votes-count: (get affirmative-votes-total-count voting-summary-data),
        negative-votes-count: (get negative-votes-total-count voting-summary-data),
        total-participants-count: (get total-voting-participants-count proposal-data-retrieved)
      })
    )
    ERR-PROPOSAL-IDENTIFIER-NOT-FOUND
  )
)

;; VETO AUTHORITY MANAGEMENT FUNCTIONS
(define-public (register-new-veto-authority-principal (new-authority-principal-address principal))
  (let ((validated-principal new-authority-principal-address))
    (asserts! (is-eq tx-sender CONTRACT-DEPLOYER-PRINCIPAL) ERR-UNAUTHORIZED-ACCESS-DENIED)
    (asserts! (validate-principal-address validated-principal) ERR-INVALID-PRINCIPAL-ADDRESS)
    (asserts! 
      (is-none (map-get? registered-veto-authorities-registry { veto-authority-principal-address: validated-principal })) 
      ERR-VETO-AUTHORITY-ALREADY-REGISTERED
    )
    (map-set registered-veto-authorities-registry
      { veto-authority-principal-address: validated-principal }
      {
        registered-by-deployer-address: tx-sender,
        authority-registration-block-height: stacks-block-height,
        veto-authority-active-status: true
      }
    )
    (ok true)
  )
)

(define-public (deactivate-veto-authority-access (authority-principal-address principal))
  (let ((validated-principal authority-principal-address))
    (asserts! (is-eq tx-sender CONTRACT-DEPLOYER-PRINCIPAL) ERR-UNAUTHORIZED-ACCESS-DENIED)
    (asserts! (validate-principal-address validated-principal) ERR-INVALID-PRINCIPAL-ADDRESS)
    (asserts! 
      (is-some (map-get? registered-veto-authorities-registry { veto-authority-principal-address: validated-principal })) 
      ERR-VETO-AUTHORITY-NOT-FOUND
    )
    (map-set registered-veto-authorities-registry
      { veto-authority-principal-address: validated-principal }
      {
        registered-by-deployer-address: CONTRACT-DEPLOYER-PRINCIPAL,
        authority-registration-block-height: stacks-block-height,
        veto-authority-active-status: false
      }
    )
    (ok true)
  )
)

;; PROPOSAL LIFECYCLE MANAGEMENT FUNCTIONS
(define-public (submit-new-governance-proposal 
  (proposal-title-input (string-ascii 100)) 
  (proposal-description-input (string-ascii 500)) 
  (voting-duration-blocks uint)
)
  (let (
    (new-proposal-identifier-number (+ (var-get total-proposals-created-counter) u1))
    (validated-proposal-title proposal-title-input)
    (validated-proposal-description proposal-description-input)
    (validated-voting-duration voting-duration-blocks)
  )
    (asserts! 
      (>= validated-voting-duration (var-get minimum-proposal-duration-blocks)) 
      ERR-INVALID-PROPOSAL-DURATION-RANGE
    )
    (asserts! 
      (<= validated-voting-duration (var-get maximum-proposal-duration-blocks)) 
      ERR-INVALID-PROPOSAL-DURATION-RANGE
    )
    (asserts! (> (len validated-proposal-title) u0) ERR-INVALID-PROPOSAL-IDENTIFIER-VALUE)
    (asserts! (> (len validated-proposal-description) u0) ERR-INVALID-PROPOSAL-IDENTIFIER-VALUE)
    (map-set governance-proposal-registry
      { proposal-unique-identifier: new-proposal-identifier-number }
      {
        proposal-title-text: validated-proposal-title,
        proposal-description-content: validated-proposal-description,
        proposal-creator-address: tx-sender,
        creation-block-height-timestamp: stacks-block-height,
        voting-deadline-block-height: (+ stacks-block-height validated-voting-duration),
        proposal-vetoed-status: false,
        vetoed-by-authority-address: none,
        veto-execution-block-height: none,
        proposal-executed-status: false,
        execution-completion-block-height: none,
        total-voting-participants-count: u0
      }
    )
    (map-set proposal-voting-tallies-aggregate
      { proposal-unique-identifier: new-proposal-identifier-number }
      { affirmative-votes-total-count: u0, negative-votes-total-count: u0 }
    )
    (var-set total-proposals-created-counter new-proposal-identifier-number)
    (ok new-proposal-identifier-number)
  )
)

(define-public (cast-community-member-vote (proposal-identifier-target uint) (vote-decision-choice bool))
  (let (
    (proposal-data-retrieved (unwrap! (map-get? governance-proposal-registry { proposal-unique-identifier: proposal-identifier-target }) ERR-PROPOSAL-IDENTIFIER-NOT-FOUND))
    (validated-proposal-identifier proposal-identifier-target)
    (validated-vote-decision vote-decision-choice)
  )
    (asserts! (validate-proposal-identifier-exists validated-proposal-identifier) ERR-INVALID-PROPOSAL-IDENTIFIER-VALUE)
    (asserts! (check-proposal-within-active-voting-period validated-proposal-identifier) ERR-PROPOSAL-VOTING-PERIOD-EXPIRED-STATUS)
    (asserts! 
      (is-none (map-get? community-member-voting-records { proposal-unique-identifier: validated-proposal-identifier, voter-principal-address: tx-sender })) 
      ERR-VOTER-ALREADY-CAST-VOTE
    )
    
    (map-set community-member-voting-records
      { proposal-unique-identifier: validated-proposal-identifier, voter-principal-address: tx-sender }
      { vote-decision-choice: validated-vote-decision, vote-casting-block-height: stacks-block-height }
    )
    (increment-proposal-vote-tally validated-proposal-identifier validated-vote-decision)
    (map-set governance-proposal-registry
      { proposal-unique-identifier: validated-proposal-identifier }
      (merge proposal-data-retrieved { total-voting-participants-count: (+ (get total-voting-participants-count proposal-data-retrieved) u1) })
    )
    (ok true)
  )
)

(define-public (execute-proposal-veto-action (proposal-identifier-target uint))
  (let (
    (proposal-data-retrieved (unwrap! (map-get? governance-proposal-registry { proposal-unique-identifier: proposal-identifier-target }) ERR-PROPOSAL-IDENTIFIER-NOT-FOUND))
    (validated-proposal-identifier proposal-identifier-target)
  )
    (asserts! (validate-proposal-identifier-exists validated-proposal-identifier) ERR-INVALID-PROPOSAL-IDENTIFIER-VALUE)
    (asserts! (check-veto-authority-active-status tx-sender) ERR-UNAUTHORIZED-ACCESS-DENIED)
    (asserts! (not (get proposal-vetoed-status proposal-data-retrieved)) ERR-PROPOSAL-ALREADY-VETOED-STATUS)
    (asserts! (not (get proposal-executed-status proposal-data-retrieved)) ERR-PROPOSAL-ALREADY-EXECUTED-STATUS)
    
    (map-set governance-proposal-registry
      { proposal-unique-identifier: validated-proposal-identifier }
      (merge proposal-data-retrieved
        {
          proposal-vetoed-status: true,
          vetoed-by-authority-address: (some tx-sender),
          veto-execution-block-height: (some stacks-block-height)
        }
      )
    )
    (ok true)
  )
)

(define-public (finalize-proposal-execution-process (proposal-identifier-target uint))
  (let (
    (proposal-data-retrieved (unwrap! (map-get? governance-proposal-registry { proposal-unique-identifier: proposal-identifier-target }) ERR-PROPOSAL-IDENTIFIER-NOT-FOUND))
    (validated-proposal-identifier proposal-identifier-target)
  )
    (asserts! (validate-proposal-identifier-exists validated-proposal-identifier) ERR-INVALID-PROPOSAL-IDENTIFIER-VALUE)
    (asserts! (is-eq tx-sender (get proposal-creator-address proposal-data-retrieved)) ERR-UNAUTHORIZED-ACCESS-DENIED)
    (asserts! (not (get proposal-vetoed-status proposal-data-retrieved)) ERR-PROPOSAL-ALREADY-VETOED-STATUS)
    (asserts! (not (get proposal-executed-status proposal-data-retrieved)) ERR-PROPOSAL-ALREADY-EXECUTED-STATUS)
    (asserts! (<= stacks-block-height (get voting-deadline-block-height proposal-data-retrieved)) ERR-PROPOSAL-VOTING-PERIOD-EXPIRED-STATUS)
    
    (map-set governance-proposal-registry
      { proposal-unique-identifier: validated-proposal-identifier }
      (merge proposal-data-retrieved
        {
          proposal-executed-status: true,
          execution-completion-block-height: (some stacks-block-height)
        }
      )
    )
    (ok true)
  )
)

;; SYSTEM ADMINISTRATION FUNCTIONS
(define-public (update-proposal-duration-constraints-configuration (new-minimum-duration-blocks uint) (new-maximum-duration-blocks uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-DEPLOYER-PRINCIPAL) ERR-UNAUTHORIZED-ACCESS-DENIED)
    (asserts! (< new-minimum-duration-blocks new-maximum-duration-blocks) ERR-INVALID-PROPOSAL-DURATION-RANGE)
    (var-set minimum-proposal-duration-blocks new-minimum-duration-blocks)
    (var-set maximum-proposal-duration-blocks new-maximum-duration-blocks)
    (ok true)
  )
)

;; CONTRACT INITIALIZATION
;; Initialize the contract with the deployer as the primary veto authority
(map-set registered-veto-authorities-registry
  { veto-authority-principal-address: CONTRACT-DEPLOYER-PRINCIPAL }
  {
    registered-by-deployer-address: CONTRACT-DEPLOYER-PRINCIPAL,
    authority-registration-block-height: stacks-block-height,
    veto-authority-active-status: true
  }
)