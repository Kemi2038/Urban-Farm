;; Urban Farming Cooperative Smart Contract
;; This contract manages shared urban farming initiatives and handles profit distribution among members

;; Error constants
(define-constant ERR-UNAUTHORIZED-ACCESS (err u1))
(define-constant ERR-MEMBER-NOT-FOUND (err u2))
(define-constant ERR-MEMBER-ALREADY-EXISTS (err u3))
(define-constant ERR-INSUFFICIENT-FUNDS (err u4))
(define-constant ERR-INVALID-AMOUNT (err u5))
(define-constant ERR-PROJECT-NOT-FOUND (err u6))
(define-constant ERR-PROJECT-ALREADY-EXISTS (err u7))
(define-constant ERR-PROJECT-NOT-ACTIVE (err u8))
(define-constant ERR-INVALID-SHARE-PERCENTAGE (err u9))
(define-constant ERR-WITHDRAWAL-NOT-ALLOWED (err u10))
(define-constant ERR-VOTING-PERIOD-ENDED (err u11))
(define-constant ERR-ALREADY-VOTED (err u12))
(define-constant ERR-MINIMUM-MEMBERS-NOT-MET (err u13))
(define-constant ERR-INVALID-INPUT (err u14))
(define-constant ERR-INVALID-STRING-LENGTH (err u15))

;; Contract owner - the address that deployed the contract
(define-constant CONTRACT-OWNER tx-sender)

;; Minimum number of members required for cooperative operations
(define-constant MINIMUM-MEMBERS u3)

;; Maximum share percentage any single member can hold
(define-constant MAX-SHARE-PERCENTAGE u40)

;; Voting period duration in blocks (approximately 1 week)
(define-constant VOTING-PERIOD u1008)

;; Maximum duration for projects (in blocks, approximately 1 year)
(define-constant MAX-PROJECT-DURATION u52560)

;; Data structures

;; Member information structure
(define-map members
  principal
  {
    shares: uint,
    contribution: uint,
    join-date: uint,
    is-active: bool
  }
)

;; Farming project structure
(define-map projects
  uint
  {
    name: (string-ascii 50),
    description: (string-ascii 200),
    investment-required: uint,
    investment-raised: uint,
    expected-returns: uint,
    status: (string-ascii 20),
    start-date: uint,
    end-date: uint,
    manager: principal
  }
)

;; Revenue tracking for profit distribution
(define-map project-revenues
  uint
  {
    total-revenue: uint,
    distributed-amount: uint,
    last-distribution: uint
  }
)

;; Member contributions to specific projects
(define-map project-contributions
  { project-id: uint, member: principal }
  {
    amount: uint,
    contribution-date: uint
  }
)

;; Proposal system for governance
(define-map proposals
  uint
  {
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 300),
    proposal-type: (string-ascii 30),
    target: (optional principal),
    amount: (optional uint),
    votes-for: uint,
    votes-against: uint,
    voting-ends: uint,
    executed: bool
  }
)

;; Vote tracking to prevent double voting
(define-map votes
  { proposal-id: uint, voter: principal }
  { voted: bool, vote-type: (string-ascii 10) }
)

;; Global variables
(define-data-var next-project-id uint u1)
(define-data-var next-proposal-id uint u1)
(define-data-var total-members uint u0)
(define-data-var total-shares uint u0)
(define-data-var cooperative-balance uint u0)

;; Helper functions for input validation

;; Validate string length
(define-private (is-valid-string-length (str (string-ascii 300)) (min-len uint) (max-len uint))
  (let ((str-len (len str)))
    (and (>= str-len min-len) (<= str-len max-len))
  )
)

;; Validate project name
(define-private (is-valid-project-name (name (string-ascii 50)))
  (is-valid-string-length name u1 u50)
)

;; Validate project description
(define-private (is-valid-project-description (description (string-ascii 200)))
  (is-valid-string-length description u1 u200)
)

;; Validate proposal title
(define-private (is-valid-proposal-title (title (string-ascii 100)))
  (is-valid-string-length title u1 u100)
)

;; Validate proposal description
(define-private (is-valid-proposal-description (description (string-ascii 300)))
  (is-valid-string-length description u1 u300)
)

;; Validate proposal type
(define-private (is-valid-proposal-type (proposal-type (string-ascii 30)))
  (or (is-eq proposal-type "ADD_MEMBER")
      (is-eq proposal-type "REMOVE_MEMBER")
      (is-eq proposal-type "FUND_ALLOCATION")
      (is-eq proposal-type "POLICY_CHANGE")
      (is-eq proposal-type "OTHER"))
)

;; Validate target principal for proposals
(define-private (is-valid-target (proposal-type (string-ascii 30)) (target (optional principal)))
  (if (or (is-eq proposal-type "ADD_MEMBER") (is-eq proposal-type "REMOVE_MEMBER"))
    (is-some target)
    true
  )
)

;; Validate amount for proposals
(define-private (is-valid-proposal-amount (proposal-type (string-ascii 30)) (amount (optional uint)))
  (if (is-eq proposal-type "FUND_ALLOCATION")
    (match amount
      some-amount (> some-amount u0)
      false
    )
    true
  )
)

;; Member management functions

;; Add a new member to the cooperative
(define-public (add-member (new-member principal) (initial-shares uint))
  (let (
    (existing-member (map-get? members new-member))
    (current-total-shares (var-get total-shares))
    (new-total-shares (+ current-total-shares initial-shares))
    (share-percentage (/ (* initial-shares u100) new-total-shares))
  )
    ;; Validate member doesn't already exist
    (asserts! (is-none existing-member) ERR-MEMBER-ALREADY-EXISTS)
    
    ;; Validate share percentage doesn't exceed maximum
    (asserts! (<= share-percentage MAX-SHARE-PERCENTAGE) ERR-INVALID-SHARE-PERCENTAGE)
    
    ;; Validate initial shares amount
    (asserts! (> initial-shares u0) ERR-INVALID-AMOUNT)
    
    ;; Add member to the map
    (map-set members new-member {
      shares: initial-shares,
      contribution: u0,
      join-date: block-height,
      is-active: true
    })
    
    ;; Update global counters
    (var-set total-members (+ (var-get total-members) u1))
    (var-set total-shares new-total-shares)
    
    (ok true)
  )
)

;; Remove a member from the cooperative (requires proposal and voting)
(define-public (remove-member (member-to-remove principal))
  (let (
    (member-data (unwrap! (map-get? members member-to-remove) ERR-MEMBER-NOT-FOUND))
    (member-shares (get shares member-data))
    (current-total-members (var-get total-members))
    (current-total-shares (var-get total-shares))
  )
    ;; Only contract owner or governance can remove members directly
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Validate member exists and is active
    (asserts! (get is-active member-data) ERR-MEMBER-NOT-FOUND)
    
    ;; Check minimum members requirement
    (asserts! (> current-total-members MINIMUM-MEMBERS) ERR-MINIMUM-MEMBERS-NOT-MET)
    
    ;; Validate shares calculation won't underflow
    (asserts! (>= current-total-shares member-shares) ERR-INVALID-AMOUNT)
    
    ;; Deactivate member
    (map-set members member-to-remove 
      {
        shares: (get shares member-data),
        contribution: (get contribution member-data),
        join-date: (get join-date member-data),
        is-active: false
      }
    )
    
    ;; Update global counters
    (var-set total-members (- current-total-members u1))
    (var-set total-shares (- current-total-shares member-shares))
    
    (ok true)
  )
)

;; Project management functions

;; Create a new farming project
(define-public (create-project 
  (name (string-ascii 50))
  (description (string-ascii 200))
  (investment-required uint)
  (expected-returns uint)
  (duration uint)
)
  (let (
    (project-id (var-get next-project-id))
    (member-data (unwrap! (map-get? members tx-sender) ERR-MEMBER-NOT-FOUND))
    (validated-name name)
    (validated-description description)
    (validated-duration duration)
    (validated-expected-returns expected-returns)
  )
    ;; Validate caller is an active member
    (asserts! (get is-active member-data) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Validate input parameters
    (asserts! (is-valid-project-name validated-name) ERR-INVALID-STRING-LENGTH)
    (asserts! (is-valid-project-description validated-description) ERR-INVALID-STRING-LENGTH)
    (asserts! (> investment-required u0) ERR-INVALID-AMOUNT)
    (asserts! (>= validated-expected-returns u0) ERR-INVALID-AMOUNT)
    (asserts! (and (> validated-duration u0) (<= validated-duration MAX-PROJECT-DURATION)) ERR-INVALID-INPUT)
    
    ;; Prevent overflow in end-date calculation
    (asserts! (<= validated-duration (- u340282366920938463463374607431768211455 block-height)) ERR-INVALID-INPUT)
    
    ;; Create the project
    (map-set projects project-id {
      name: validated-name,
      description: validated-description,
      investment-required: investment-required,
      investment-raised: u0,
      expected-returns: validated-expected-returns,
      status: "FUNDING",
      start-date: block-height,
      end-date: (+ block-height validated-duration),
      manager: tx-sender
    })
    
    ;; Initialize project revenue tracking
    (map-set project-revenues project-id {
      total-revenue: u0,
      distributed-amount: u0,
      last-distribution: u0
    })
    
    ;; Increment project counter
    (var-set next-project-id (+ project-id u1))
    
    (ok project-id)
  )
)

;; Contribute funds to a project
(define-public (contribute-to-project (project-id uint) (amount uint))
  (let (
    (project-data (unwrap! (map-get? projects project-id) ERR-PROJECT-NOT-FOUND))
    (member-data (unwrap! (map-get? members tx-sender) ERR-MEMBER-NOT-FOUND))
    (current-raised (get investment-raised project-data))
    (required-investment (get investment-required project-data))
    (new-raised (+ current-raised amount))
    (current-balance (var-get cooperative-balance))
    (current-contribution (get contribution member-data))
  )
    ;; Validate member is active
    (asserts! (get is-active member-data) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Validate project is in funding status
    (asserts! (is-eq (get status project-data) "FUNDING") ERR-PROJECT-NOT-ACTIVE)
    
    ;; Validate contribution amount
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    
    ;; Check if contribution doesn't exceed required amount
    (asserts! (<= new-raised required-investment) ERR-INVALID-AMOUNT)
    
    ;; Prevent overflow in balance calculations
    (asserts! (<= amount (- u340282366920938463463374607431768211455 current-balance)) ERR-INVALID-AMOUNT)
    (asserts! (<= amount (- u340282366920938463463374607431768211455 current-contribution)) ERR-INVALID-AMOUNT)
    
    ;; Record the contribution
    (map-set project-contributions 
      { project-id: project-id, member: tx-sender }
      {
        amount: amount,
        contribution-date: block-height
      }
    )
    
    ;; Update project funding
    (map-set projects project-id 
      {
        name: (get name project-data),
        description: (get description project-data),
        investment-required: (get investment-required project-data),
        investment-raised: new-raised,
        expected-returns: (get expected-returns project-data),
        status: (if (is-eq new-raised required-investment) "ACTIVE" "FUNDING"),
        start-date: (get start-date project-data),
        end-date: (get end-date project-data),
        manager: (get manager project-data)
      }
    )
    
    ;; Update member total contribution
    (map-set members tx-sender 
      {
        shares: (get shares member-data),
        contribution: (+ current-contribution amount),
        join-date: (get join-date member-data),
        is-active: (get is-active member-data)
      }
    )
    
    ;; Update cooperative balance
    (var-set cooperative-balance (+ current-balance amount))
    
    (ok true)
  )
)

;; Record revenue from a project
(define-public (record-project-revenue (project-id uint) (revenue-amount uint))
  (let (
    (project-data (unwrap! (map-get? projects project-id) ERR-PROJECT-NOT-FOUND))
    (revenue-data (unwrap! (map-get? project-revenues project-id) ERR-PROJECT-NOT-FOUND))
    (current-balance (var-get cooperative-balance))
    (current-revenue (get total-revenue revenue-data))
  )
    ;; Only project manager can record revenue
    (asserts! (is-eq tx-sender (get manager project-data)) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Validate project is active
    (asserts! (is-eq (get status project-data) "ACTIVE") ERR-PROJECT-NOT-ACTIVE)
    
    ;; Validate revenue amount
    (asserts! (> revenue-amount u0) ERR-INVALID-AMOUNT)
    
    ;; Prevent overflow in calculations
    (asserts! (<= revenue-amount (- u340282366920938463463374607431768211455 current-balance)) ERR-INVALID-AMOUNT)
    (asserts! (<= revenue-amount (- u340282366920938463463374607431768211455 current-revenue)) ERR-INVALID-AMOUNT)
    
    ;; Update revenue tracking
    (map-set project-revenues project-id 
      {
        total-revenue: (+ current-revenue revenue-amount),
        distributed-amount: (get distributed-amount revenue-data),
        last-distribution: (get last-distribution revenue-data)
      }
    )
    
    ;; Update cooperative balance
    (var-set cooperative-balance (+ current-balance revenue-amount))
    
    (ok true)
  )
)

;; Profit distribution functions

;; Distribute profits from a project to contributors
(define-public (distribute-project-profits (project-id uint))
  (let (
    (project-data (unwrap! (map-get? projects project-id) ERR-PROJECT-NOT-FOUND))
    (revenue-data (unwrap! (map-get? project-revenues project-id) ERR-PROJECT-NOT-FOUND))
    (total-revenue (get total-revenue revenue-data))
    (distributed-amount (get distributed-amount revenue-data))
    (available-for-distribution (- total-revenue distributed-amount))
  )
    ;; Only project manager can initiate distribution
    (asserts! (is-eq tx-sender (get manager project-data)) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Validate there are profits to distribute
    (asserts! (> available-for-distribution u0) ERR-INSUFFICIENT-FUNDS)
    
    ;; Update distribution tracking
    (map-set project-revenues project-id 
      {
        total-revenue: (get total-revenue revenue-data),
        distributed-amount: total-revenue,
        last-distribution: block-height
      }
    )
    
    (ok available-for-distribution)
  )
)

;; Calculate member's share of profits based on their contribution
(define-read-only (calculate-member-profit-share (project-id uint) (member principal))
  (let (
    (project-data (map-get? projects project-id))
    (contribution-data (map-get? project-contributions { project-id: project-id, member: member }))
  )
    (match project-data
      project (match contribution-data
        contribution (let (
          (member-contribution (get amount contribution))
          (total-investment (get investment-raised project))
        )
          (if (> total-investment u0)
            (some (/ (* member-contribution u100) total-investment))
            none
          )
        )
        none
      )
      none
    )
  )
)

;; Governance functions

;; Create a proposal for governance decisions
(define-public (create-proposal 
  (title (string-ascii 100))
  (description (string-ascii 300))
  (proposal-type (string-ascii 30))
  (target (optional principal))
  (amount (optional uint))
)
  (let (
    (proposal-id (var-get next-proposal-id))
    (member-data (unwrap! (map-get? members tx-sender) ERR-MEMBER-NOT-FOUND))
    (validated-title title)
    (validated-description description)
    (validated-proposal-type proposal-type)
  )
    ;; Validate caller is an active member
    (asserts! (get is-active member-data) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Validate input parameters
    (asserts! (is-valid-proposal-title validated-title) ERR-INVALID-STRING-LENGTH)
    (asserts! (is-valid-proposal-description validated-description) ERR-INVALID-STRING-LENGTH)
    (asserts! (is-valid-proposal-type validated-proposal-type) ERR-INVALID-INPUT)
    
    ;; Validate target based on proposal type
    (asserts! (is-valid-target validated-proposal-type target) ERR-INVALID-INPUT)
    
    ;; Validate amount based on proposal type
    (asserts! (is-valid-proposal-amount validated-proposal-type amount) ERR-INVALID-AMOUNT)
    
    ;; Prevent overflow in voting end time
    (asserts! (<= VOTING-PERIOD (- u340282366920938463463374607431768211455 block-height)) ERR-INVALID-INPUT)
    
    ;; Create the proposal with validated inputs
    (map-set proposals proposal-id {
      proposer: tx-sender,
      title: validated-title,
      description: validated-description,
      proposal-type: validated-proposal-type,
      target: target,
      amount: amount,
      votes-for: u0,
      votes-against: u0,
      voting-ends: (+ block-height VOTING-PERIOD),
      executed: false
    })
    
    ;; Increment proposal counter
    (var-set next-proposal-id (+ proposal-id u1))
    
    (ok proposal-id)
  )
)

;; Vote on a proposal
(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
  (let (
    (proposal-data (unwrap! (map-get? proposals proposal-id) ERR-PROJECT-NOT-FOUND))
    (member-data (unwrap! (map-get? members tx-sender) ERR-MEMBER-NOT-FOUND))
    (existing-vote (map-get? votes { proposal-id: proposal-id, voter: tx-sender }))
    (member-shares (get shares member-data))
    (current-votes-for (get votes-for proposal-data))
    (current-votes-against (get votes-against proposal-data))
  )
    ;; Validate caller is an active member
    (asserts! (get is-active member-data) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Validate voting period hasn't ended
    (asserts! (< block-height (get voting-ends proposal-data)) ERR-VOTING-PERIOD-ENDED)
    
    ;; Validate member hasn't already voted
    (asserts! (is-none existing-vote) ERR-ALREADY-VOTED)
    
    ;; Validate member has shares to vote with
    (asserts! (> member-shares u0) ERR-INVALID-AMOUNT)
    
    ;; Prevent overflow in vote calculations
    (if vote-for
      (asserts! (<= member-shares (- u340282366920938463463374607431768211455 current-votes-for)) ERR-INVALID-AMOUNT)
      (asserts! (<= member-shares (- u340282366920938463463374607431768211455 current-votes-against)) ERR-INVALID-AMOUNT)
    )
    
    ;; Record the vote
    (map-set votes 
      { proposal-id: proposal-id, voter: tx-sender }
      { voted: true, vote-type: (if vote-for "FOR" "AGAINST") }
    )
    
    ;; Update proposal vote counts (weighted by member shares)
    (map-set proposals proposal-id 
      {
        proposer: (get proposer proposal-data),
        title: (get title proposal-data),
        description: (get description proposal-data),
        proposal-type: (get proposal-type proposal-data),
        target: (get target proposal-data),
        amount: (get amount proposal-data),
        votes-for: (if vote-for 
          (+ current-votes-for member-shares)
          current-votes-for
        ),
        votes-against: (if vote-for 
          current-votes-against
          (+ current-votes-against member-shares)
        ),
        voting-ends: (get voting-ends proposal-data),
        executed: (get executed proposal-data)
      }
    )
    
    (ok true)
  )
)

;; Read-only functions for querying contract state

;; Get member information
(define-read-only (get-member-info (member principal))
  (map-get? members member)
)

;; Get project information
(define-read-only (get-project-info (project-id uint))
  (map-get? projects project-id)
)

;; Get project revenue information
(define-read-only (get-project-revenue (project-id uint))
  (map-get? project-revenues project-id)
)

;; Get member's contribution to a specific project
(define-read-only (get-member-project-contribution (project-id uint) (member principal))
  (map-get? project-contributions { project-id: project-id, member: member })
)

;; Get proposal information
(define-read-only (get-proposal-info (proposal-id uint))
  (map-get? proposals proposal-id)
)

;; Get cooperative statistics
(define-read-only (get-cooperative-stats)
  {
    total-members: (var-get total-members),
    total-shares: (var-get total-shares),
    cooperative-balance: (var-get cooperative-balance),
    next-project-id: (var-get next-project-id),
    next-proposal-id: (var-get next-proposal-id)
  }
)

;; Check if member has voting power
(define-read-only (has-voting-power (member principal))
  (match (map-get? members member)
    member-data (get is-active member-data)
    false
  )
)

;; Calculate total votes cast on a proposal
(define-read-only (get-proposal-participation (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal-data (+ (get votes-for proposal-data) (get votes-against proposal-data))
    u0
  )
)