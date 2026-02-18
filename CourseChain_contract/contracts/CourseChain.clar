;; title: CourseChain
;; version: 1.0.0
;; summary: Course content governance with student-faculty collaboration
;; description: On-chain academic standards evolution through voting,
;;              course proposal submissions, and collaborative curriculum governance.

;; ============================================================
;; TRAITS
;; ============================================================

(define-trait governance-trait
  (
    (cast-vote (uint bool) (response bool uint))
    (get-vote-result (uint) (response {yes: uint, no: uint, passed: bool} uint))
  )
)

;; ============================================================
;; CONSTANTS
;; ============================================================

;; Roles
(define-constant ROLE-STUDENT     u1)
(define-constant ROLE-FACULTY     u2)
(define-constant ROLE-ADMIN       u3)

;; Proposal statuses
(define-constant STATUS-PENDING   u0)
(define-constant STATUS-ACTIVE    u1)
(define-constant STATUS-PASSED    u2)
(define-constant STATUS-REJECTED  u3)
(define-constant STATUS-EXECUTED  u4)

;; Voting parameters
(define-constant VOTING-PERIOD-BLOCKS    u1440)  ;; ~10 days at ~10 min/block
(define-constant QUORUM-PERCENTAGE       u30)    ;; 30% of registered members must vote
(define-constant PASS-THRESHOLD          u60)    ;; 60% yes votes required to pass
(define-constant MAX-COLLABORATORS       u10)    ;; max collaborators per proposal

;; Error codes
(define-constant ERR-NOT-AUTHORIZED          (err u100))
(define-constant ERR-ALREADY-REGISTERED     (err u101))
(define-constant ERR-NOT-REGISTERED         (err u102))
(define-constant ERR-INVALID-ROLE           (err u103))
(define-constant ERR-PROPOSAL-NOT-FOUND     (err u200))
(define-constant ERR-PROPOSAL-NOT-ACTIVE    (err u201))
(define-constant ERR-PROPOSAL-EXPIRED       (err u202))
(define-constant ERR-PROPOSAL-NOT-ENDED     (err u203))
(define-constant ERR-ALREADY-VOTED          (err u204))
(define-constant ERR-ALREADY-COLLABORATED   (err u205))
(define-constant ERR-MAX-COLLABORATORS      (err u206))
(define-constant ERR-INVALID-INPUT          (err u300))
(define-constant ERR-ALREADY-EXECUTED       (err u301))
(define-constant ERR-PROPOSAL-NOT-PASSED    (err u302))

;; Contract deployer / admin
(define-constant CONTRACT-OWNER tx-sender)

;; ============================================================
;; DATA VARIABLES
;; ============================================================

(define-data-var total-members     uint u0)
(define-data-var total-proposals   uint u0)
(define-data-var total-standards   uint u0)

;; ============================================================
;; DATA MAPS
;; ============================================================

;; Member registry
(define-map members
  { address: principal }
  {
    role:         uint,      ;; ROLE-STUDENT | ROLE-FACULTY | ROLE-ADMIN
    name:         (string-utf8 64),
    department:   (string-utf8 64),
    joined-at:    uint,
    active:       bool
  }
)

;; Course proposals (new courses, curriculum changes, academic standards)
(define-map proposals
  { proposal-id: uint }
  {
    title:              (string-utf8 128),
    description:        (string-utf8 512),
    course-code:        (string-utf8 16),
    proposal-type:      (string-utf8 32),   ;; "new-course" | "curriculum-change" | "standard-update"
    proposer:           principal,
    status:             uint,
    created-at:         uint,
    voting-ends-at:     uint,
    yes-votes:          uint,
    no-votes:           uint,
    collaborator-count: uint,
    ipfs-ref:           (string-utf8 64)    ;; optional IPFS CID for full document
  }
)

;; Tracks who voted on which proposal and their vote
(define-map votes
  { proposal-id: uint, voter: principal }
  { vote: bool, cast-at: uint }
)

;; Tracks collaborators who co-authored a proposal
(define-map collaborators
  { proposal-id: uint, collaborator: principal }
  { added-at: uint, role: uint }
)

;; Enacted academic standards (result of passed proposals)
(define-map academic-standards
  { standard-id: uint }
  {
    title:           (string-utf8 128),
    description:     (string-utf8 512),
    course-code:     (string-utf8 16),
    enacted-from:    uint,              ;; proposal-id that enacted this
    enacted-at:      uint,
    last-revised-by: (optional uint),  ;; proposal-id of last revision
    active:          bool
  }
)

;; Index: course-code -> latest standard-id
(define-map course-standard-index
  { course-code: (string-utf8 16) }
  { standard-id: uint }
)

;; ============================================================
;; PRIVATE FUNCTIONS
;; ============================================================

(define-private (is-registered (address principal))
  (is-some (map-get? members { address: address }))
)

(define-private (get-role (address principal))
  (match (map-get? members { address: address })
    member (get role member)
    u0
  )
)

(define-private (is-active-member (address principal))
  (match (map-get? members { address: address })
    member (get active member)
    false
  )
)

(define-private (is-faculty-or-admin (address principal))
  (let ((role (get-role address)))
    (or (is-eq role ROLE-FACULTY) (is-eq role ROLE-ADMIN))
  )
)

(define-private (compute-pass
    (yes-votes uint)
    (no-votes  uint)
    (total-members-count uint))
  (let (
    (total-votes (+ yes-votes no-votes))
    (quorum      (/ (* total-members-count QUORUM-PERCENTAGE) u100))
  )
    (and
      (>= total-votes quorum)
      (>= (* yes-votes u100) (* total-votes PASS-THRESHOLD))
    )
  )
)

;; ============================================================
;; PUBLIC FUNCTIONS
;; ============================================================

;; ----------------------------------------------------------
;; Member Management
;; ----------------------------------------------------------

;; Register a new member (students self-register; faculty/admin by contract owner)
(define-public (register-member
    (name         (string-utf8 64))
    (department   (string-utf8 64))
    (role         uint))
  (begin
    (asserts! (not (is-registered tx-sender)) ERR-ALREADY-REGISTERED)
    (asserts! (or (is-eq role ROLE-STUDENT)
                  (is-eq role ROLE-FACULTY)
                  (is-eq role ROLE-ADMIN))
              ERR-INVALID-ROLE)
    ;; Only contract owner can grant FACULTY or ADMIN roles
    (asserts! (or (is-eq role ROLE-STUDENT)
                  (is-eq tx-sender CONTRACT-OWNER))
              ERR-NOT-AUTHORIZED)
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)
    (map-set members
      { address: tx-sender }
      {
        role:       role,
        name:       name,
        department: department,
        joined-at:  stacks-block-height,
        active:     true
      }
    )
    (var-set total-members (+ (var-get total-members) u1))
    (ok tx-sender)
  )
)

;; Admin can deactivate or reactivate a member
(define-public (set-member-status (address principal) (active bool))
  (begin
    (asserts! (is-eq (get-role tx-sender) ROLE-ADMIN) ERR-NOT-AUTHORIZED)
    (asserts! (is-registered address) ERR-NOT-REGISTERED)
    (match (map-get? members { address: address })
      member
        (begin
          (map-set members
            { address: address }
            (merge member { active: active })
          )
          (ok true)
        )
      ERR-NOT-REGISTERED
    )
  )
)

;; ----------------------------------------------------------
;; Proposal Lifecycle
;; ----------------------------------------------------------

;; Submit a new course / curriculum / standard proposal
(define-public (submit-proposal
    (title         (string-utf8 128))
    (description   (string-utf8 512))
    (course-code   (string-utf8 16))
    (proposal-type (string-utf8 32))
    (ipfs-ref      (string-utf8 64)))
  (let ((pid (+ (var-get total-proposals) u1)))
    (asserts! (is-active-member tx-sender) ERR-NOT-AUTHORIZED)
    ;; Students may propose; faculty/admin may propose
    (asserts! (is-registered tx-sender) ERR-NOT-REGISTERED)
    (asserts! (> (len title) u0) ERR-INVALID-INPUT)
    (asserts! (> (len course-code) u0) ERR-INVALID-INPUT)
    (map-set proposals
      { proposal-id: pid }
      {
        title:              title,
        description:        description,
        course-code:        course-code,
        proposal-type:      proposal-type,
        proposer:           tx-sender,
        status:             STATUS-ACTIVE,
        created-at:         stacks-block-height,
        voting-ends-at:     (+ stacks-block-height VOTING-PERIOD-BLOCKS),
        yes-votes:          u0,
        no-votes:           u0,
        collaborator-count: u0,
        ipfs-ref:           ipfs-ref
      }
    )
    (var-set total-proposals pid)
    (ok pid)
  )
)

;; Add a collaborator to an active proposal (proposer or faculty/admin only)
(define-public (add-collaborator (proposal-id uint) (collaborator principal))
  (let (
    (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id })
                        ERR-PROPOSAL-NOT-FOUND))
  )
    (asserts! (is-active-member tx-sender)  ERR-NOT-AUTHORIZED)
    (asserts! (is-active-member collaborator) ERR-NOT-REGISTERED)
    (asserts! (or (is-eq tx-sender (get proposer proposal))
                  (is-faculty-or-admin tx-sender))
              ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status proposal) STATUS-ACTIVE) ERR-PROPOSAL-NOT-ACTIVE)
    (asserts! (<= stacks-block-height (get voting-ends-at proposal)) ERR-PROPOSAL-EXPIRED)
    (asserts! (is-none (map-get? collaborators
                { proposal-id: proposal-id, collaborator: collaborator }))
              ERR-ALREADY-COLLABORATED)
    (asserts! (< (get collaborator-count proposal) MAX-COLLABORATORS)
              ERR-MAX-COLLABORATORS)
    (map-set collaborators
      { proposal-id: proposal-id, collaborator: collaborator }
      { added-at: stacks-block-height, role: (get-role collaborator) }
    )
    (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal { collaborator-count: (+ (get collaborator-count proposal) u1) })
    )
    (ok true)
  )
)

;; Cast a vote on an active proposal
(define-public (cast-vote (proposal-id uint) (vote bool))
  (let (
    (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id })
                        ERR-PROPOSAL-NOT-FOUND))
  )
    (asserts! (is-active-member tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status proposal) STATUS-ACTIVE) ERR-PROPOSAL-NOT-ACTIVE)
    (asserts! (<= stacks-block-height (get voting-ends-at proposal)) ERR-PROPOSAL-EXPIRED)
    (asserts! (is-none (map-get? votes
                { proposal-id: proposal-id, voter: tx-sender }))
              ERR-ALREADY-VOTED)
    (map-set votes
      { proposal-id: proposal-id, voter: tx-sender }
      { vote: vote, cast-at: stacks-block-height }
    )
    (if vote
      (map-set proposals { proposal-id: proposal-id }
        (merge proposal { yes-votes: (+ (get yes-votes proposal) u1) }))
      (map-set proposals { proposal-id: proposal-id }
        (merge proposal { no-votes: (+ (get no-votes proposal) u1) }))
    )
    (ok true)
  )
)

;; Finalize a proposal after the voting period ends
(define-public (finalize-proposal (proposal-id uint))
  (let (
    (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id })
                        ERR-PROPOSAL-NOT-FOUND))
    (members-count (var-get total-members))
  )
    (asserts! (is-active-member tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status proposal) STATUS-ACTIVE) ERR-PROPOSAL-NOT-ACTIVE)
    (asserts! (> stacks-block-height (get voting-ends-at proposal)) ERR-PROPOSAL-NOT-ENDED)
    (let (
      (passed (compute-pass
                (get yes-votes proposal)
                (get no-votes  proposal)
                members-count))
      (new-status (if passed STATUS-PASSED STATUS-REJECTED))
    )
      (map-set proposals { proposal-id: proposal-id }
        (merge proposal { status: new-status }))
      (ok new-status)
    )
  )
)

;; Execute a passed proposal - enact the academic standard on-chain
(define-public (execute-proposal (proposal-id uint))
  (let (
    (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id })
                        ERR-PROPOSAL-NOT-FOUND))
  )
    (asserts! (is-faculty-or-admin tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-active-member tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status proposal) STATUS-PASSED) ERR-PROPOSAL-NOT-PASSED)
    (let (
      (sid    (+ (var-get total-standards) u1))
      (c-code (get course-code proposal))
    )
      ;; Check whether a prior standard exists for this course code
      (let ((existing (map-get? course-standard-index { course-code: c-code })))
        ;; If there's an existing standard, mark it as revised
        (match existing
          prev
            (match (map-get? academic-standards { standard-id: (get standard-id prev) })
              old-std
                (map-set academic-standards
                  { standard-id: (get standard-id prev) }
                  (merge old-std { last-revised-by: (some proposal-id) }))
              true  ;; no prior standard entry found, do nothing
            )
          true      ;; no prior index entry, do nothing
        )
        ;; Record the new enacted standard
        (map-set academic-standards
          { standard-id: sid }
          {
            title:           (get title proposal),
            description:     (get description proposal),
            course-code:     c-code,
            enacted-from:    proposal-id,
            enacted-at:      stacks-block-height,
            last-revised-by: none,
            active:          true
          }
        )
        ;; Update the course-code index to point to the new standard
        (map-set course-standard-index
          { course-code: c-code }
          { standard-id: sid }
        )
        ;; Mark proposal as executed
        (map-set proposals { proposal-id: proposal-id }
          (merge proposal { status: STATUS-EXECUTED }))
        (var-set total-standards sid)
        (ok sid)
      )
    )
  )
)

;; ============================================================
;; READ-ONLY FUNCTIONS
;; ============================================================

;; Get member details
(define-read-only (get-member (address principal))
  (map-get? members { address: address })
)

;; Get proposal details
(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

;; Get a specific vote
(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? votes { proposal-id: proposal-id, voter: voter })
)

;; Check whether a principal is a collaborator on a proposal
(define-read-only (get-collaborator (proposal-id uint) (collaborator principal))
  (map-get? collaborators { proposal-id: proposal-id, collaborator: collaborator })
)

;; Get an academic standard by its ID
(define-read-only (get-standard (standard-id uint))
  (map-get? academic-standards { standard-id: standard-id })
)

;; Get the latest enacted standard for a course code
(define-read-only (get-course-standard (course-code (string-utf8 16)))
  (match (map-get? course-standard-index { course-code: course-code })
    idx (map-get? academic-standards { standard-id: (get standard-id idx) })
    none
  )
)

;; Get vote result summary for a proposal
(define-read-only (get-vote-result (proposal-id uint))
  (match (map-get? proposals { proposal-id: proposal-id })
    proposal
      (ok {
        yes:    (get yes-votes proposal),
        no:     (get no-votes  proposal),
        passed: (is-eq (get status proposal) STATUS-PASSED)
      })
    ERR-PROPOSAL-NOT-FOUND
  )
)

;; Global statistics
(define-read-only (get-stats)
  {
    total-members:   (var-get total-members),
    total-proposals: (var-get total-proposals),
    total-standards: (var-get total-standards)
  }
)

;; Check whether the voting period is still open
(define-read-only (is-voting-open (proposal-id uint))
  (match (map-get? proposals { proposal-id: proposal-id })
    proposal
      (and
        (is-eq (get status proposal) STATUS-ACTIVE)
        (<= stacks-block-height (get voting-ends-at proposal))
      )
    false
  )
)

;; Check if a principal has voted on a proposal
(define-read-only (has-voted (proposal-id uint) (voter principal))
  (is-some (map-get? votes { proposal-id: proposal-id, voter: voter }))
)
