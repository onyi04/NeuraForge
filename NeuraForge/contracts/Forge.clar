;; NeuraForge: Decentralized Cognitive Research Funding Protocol
;; Advanced funding mechanism for breakthrough cognitive and neural research initiatives
;; Empowering researchers to secure decentralized funding for innovative projects

;; Define constants
(define-constant PROTOCOL_ADMINISTRATOR tx-sender)
(define-constant ERR_UNAUTHORIZED_ACCESS (err u200))
(define-constant ERR_INSUFFICIENT_ALLOCATION (err u201))
(define-constant ERR_INITIATIVE_NOT_FOUND (err u202))
(define-constant ERR_FUNDING_COMPLETED (err u203))
(define-constant ERR_WITHDRAWAL_RESTRICTED (err u204))

;; Define data structures
(define-map research-initiatives
  { initiative-id: uint }
  {
    principal-investigator: principal,
    project-title: (string-ascii 100),
    research-abstract: (string-ascii 1000),
    target-allocation: uint,
    accumulated-funding: uint,
    funding-status: bool,
    timestamp-created: uint
  }
)

(define-map funding-contributions
  { initiative-id: uint, contributor: principal }
  { 
    contribution-amount: uint,
    contribution-timestamp: uint
  }
)

(define-map investigator-profiles
  { researcher: principal }
  {
    total-initiatives: uint,
    successful-completions: uint,
    reputation-score: uint
  }
)

;; Define protocol variables
(define-data-var initiative-sequence uint u0)
(define-data-var total-protocol-funding uint u0)
(define-data-var active-initiatives-count uint u0)

;; Core public functions

;; Submit a new cognitive research initiative
(define-public (propose-research-initiative 
    (project-title (string-ascii 100)) 
    (research-abstract (string-ascii 1000)) 
    (target-allocation uint))
  (let
    (
      (new-initiative-id (+ (var-get initiative-sequence) u1))
      (current-block-height block-height)
    )
    (asserts! (> target-allocation u0) ERR_INSUFFICIENT_ALLOCATION)
    
    ;; Create new research initiative
    (map-set research-initiatives
      { initiative-id: new-initiative-id }
      {
        principal-investigator: tx-sender,
        project-title: project-title,
        research-abstract: research-abstract,
        target-allocation: target-allocation,
        accumulated-funding: u0,
        funding-status: true,
        timestamp-created: current-block-height
      }
    )
    
    ;; Update investigator profile
    (map-set investigator-profiles
      { researcher: tx-sender }
      (merge 
        (default-to 
          { total-initiatives: u0, successful-completions: u0, reputation-score: u0 }
          (map-get? investigator-profiles { researcher: tx-sender })
        )
        { total-initiatives: (+ u1 (default-to u0 (get total-initiatives (map-get? investigator-profiles { researcher: tx-sender })))) }
      )
    )
    
    ;; Update protocol counters
    (var-set initiative-sequence new-initiative-id)
    (var-set active-initiatives-count (+ (var-get active-initiatives-count) u1))
    
    (ok new-initiative-id)
  )
)

;; Contribute funding to a research initiative
(define-public (contribute-to-initiative (initiative-id uint) (contribution-amount uint))
  (let
    (
      (initiative-data (unwrap! (map-get? research-initiatives { initiative-id: initiative-id }) ERR_INITIATIVE_NOT_FOUND))
      (updated-funding (+ (get accumulated-funding initiative-data) contribution-amount))
      (funding-goal-reached (>= updated-funding (get target-allocation initiative-data)))
      (current-block-height block-height)
    )
    
    ;; Validation checks
    (asserts! (> contribution-amount u0) ERR_INSUFFICIENT_ALLOCATION)
    (asserts! (get funding-status initiative-data) ERR_FUNDING_COMPLETED)
    
    ;; Process STX transfer to contract
    (try! (stx-transfer? contribution-amount tx-sender (as-contract tx-sender)))
    
    ;; Update initiative funding data
    (map-set research-initiatives
      { initiative-id: initiative-id }
      (merge initiative-data { 
        accumulated-funding: updated-funding,
        funding-status: (not funding-goal-reached)
      })
    )
    
    ;; Record contributor information
    (map-set funding-contributions
      { initiative-id: initiative-id, contributor: tx-sender }
      { 
        contribution-amount: (+ contribution-amount 
          (default-to u0 (get contribution-amount 
            (map-get? funding-contributions { initiative-id: initiative-id, contributor: tx-sender })))),
        contribution-timestamp: current-block-height
      }
    )
    
    ;; Update protocol statistics
    (var-set total-protocol-funding (+ (var-get total-protocol-funding) contribution-amount))
    
    ;; Decrease active initiatives if funding completed
    (if funding-goal-reached
      (var-set active-initiatives-count (- (var-get active-initiatives-count) u1))
      true
    )
    
    (ok funding-goal-reached)
  )
)

;; Withdraw allocated funds (restricted to principal investigator)
(define-public (withdraw-research-funding (initiative-id uint))
  (let
    (
      (initiative-data (unwrap! (map-get? research-initiatives { initiative-id: initiative-id }) ERR_INITIATIVE_NOT_FOUND))
      (funding-amount (get accumulated-funding initiative-data))
    )
    
    ;; Authorization and validation
    (asserts! (is-eq (get principal-investigator initiative-data) tx-sender) ERR_UNAUTHORIZED_ACCESS)
    (asserts! (>= (get accumulated-funding initiative-data) (get target-allocation initiative-data)) ERR_WITHDRAWAL_RESTRICTED)
    (asserts! (not (get funding-status initiative-data)) ERR_FUNDING_COMPLETED)
    
    ;; Execute fund transfer
    (try! (as-contract (stx-transfer? funding-amount tx-sender (get principal-investigator initiative-data))))
    
    ;; Reset initiative funding status
    (map-set research-initiatives
      { initiative-id: initiative-id }
      (merge initiative-data { 
        accumulated-funding: u0,
        funding-status: false 
      })
    )
    
    ;; Update investigator success metrics
    (map-set investigator-profiles
      { researcher: tx-sender }
      (merge 
        (default-to 
          { total-initiatives: u0, successful-completions: u0, reputation-score: u0 }
          (map-get? investigator-profiles { researcher: tx-sender })
        )
        { 
          successful-completions: (+ u1 (default-to u0 (get successful-completions (map-get? investigator-profiles { researcher: tx-sender })))),
          reputation-score: (+ u10 (default-to u0 (get reputation-score (map-get? investigator-profiles { researcher: tx-sender }))))
        }
      )
    )
    
    (ok true)
  )
)

;; Read-only query functions

;; Retrieve comprehensive initiative details
(define-read-only (get-initiative-details (initiative-id uint))
  (map-get? research-initiatives { initiative-id: initiative-id })
)

;; Get total number of research initiatives
(define-read-only (get-total-initiatives-count)
  (var-get initiative-sequence)
)

;; Get active initiatives awaiting funding
(define-read-only (get-active-initiatives-count)
  (var-get active-initiatives-count)
)

;; Retrieve contribution information for specific contributor
(define-read-only (get-contribution-details (initiative-id uint) (contributor principal))
  (map-get? funding-contributions { initiative-id: initiative-id, contributor: contributor })
)

;; Get investigator profile and reputation metrics
(define-read-only (get-investigator-profile (researcher principal))
  (map-get? investigator-profiles { researcher: researcher })
)

;; Get total protocol funding statistics
(define-read-only (get-protocol-funding-stats)
  (var-get total-protocol-funding)
)

;; Calculate initiative funding progress percentage
(define-read-only (get-funding-progress (initiative-id uint))
  (match (map-get? research-initiatives { initiative-id: initiative-id })
    initiative-data 
      (let ((progress (/ (* (get accumulated-funding initiative-data) u100) (get target-allocation initiative-data))))
        (ok progress))
    ERR_INITIATIVE_NOT_FOUND
  )
)