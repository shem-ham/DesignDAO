;; title: DesignDAO
;; version: 1.0.0
;; summary: Blind-vote design competition with merit-based selection and tokenized prize escrow
;; description:
;;   DesignDAO is a decentralized design competition platform on Stacks. Organizers create
;;   competitions and fund a prize escrow in STX. Designers submit entries (identified by hash
;;   only — submissions are blind). DAO members cast merit-based votes during a dedicated
;;   voting window. After voting closes, the winner is determined by highest vote count and
;;   can claim the escrowed prize. The contract enforces strict phase transitions:
;;   setup → submission → voting → finalized.

;; -----------------------------------------------------------------------
;; traits
;; -----------------------------------------------------------------------
;; (none required for this contract)

;; -----------------------------------------------------------------------
;; token definitions
;; -----------------------------------------------------------------------
;; Governance / voting power is represented by a simple fungible token.
;; Each member receives tokens via `grant-membership`; 1 token = 1 vote.
(define-fungible-token design-dao-token)

;; -----------------------------------------------------------------------
;; constants
;; -----------------------------------------------------------------------
(define-constant CONTRACT-OWNER tx-sender)

;; Phase identifiers
(define-constant PHASE-SETUP       u0)
(define-constant PHASE-SUBMISSION  u1)
(define-constant PHASE-VOTING      u2)
(define-constant PHASE-FINALIZED   u3)

;; Error codes
(define-constant ERR-NOT-OWNER            (err u100))
(define-constant ERR-INVALID-PHASE        (err u101))
(define-constant ERR-ALREADY-SUBMITTED    (err u102))
(define-constant ERR-SUBMISSION-NOT-FOUND (err u103))
(define-constant ERR-ALREADY-VOTED        (err u104))
(define-constant ERR-NOT-MEMBER           (err u105))
(define-constant ERR-ZERO-PRIZE           (err u106))
(define-constant ERR-NO-WINNER            (err u107))
(define-constant ERR-PRIZE-CLAIMED        (err u108))
(define-constant ERR-NOT-WINNER           (err u109))
(define-constant ERR-ALREADY-MEMBER       (err u110))
(define-constant ERR-TRANSFER-FAILED      (err u111))
(define-constant ERR-INVALID-ENTRY-ID     (err u112))
(define-constant ERR-SELF-VOTE            (err u113))

;; -----------------------------------------------------------------------
;; data vars
;; -----------------------------------------------------------------------
;; Current competition phase
(define-data-var current-phase uint PHASE-SETUP)

;; Monotonically increasing entry counter (also used as next entry id)
(define-data-var entry-count uint u0)

;; Competition title stored as a string
(define-data-var competition-title (string-ascii 80) "")

;; Prize pool (STX in micro-STX) locked in escrow
(define-data-var prize-pool uint u0)

;; Winning entry id (0 = no winner yet)
(define-data-var winning-entry-id uint u0)

;; Whether the prize has been claimed
(define-data-var prize-claimed bool false)

;; -----------------------------------------------------------------------
;; data maps
;; -----------------------------------------------------------------------
;; Entries submitted during the submission phase.
;; Key:   entry-id (uint)
;; Value: { submitter: principal, design-hash: (buff 32), vote-count: uint }
;;   design-hash keeps submissions blind — only the hash is stored on-chain.
(define-map entries
    uint
    {
        submitter:   principal,
        design-hash: (buff 32),
        vote-count:  uint
    }
)

;; Reverse lookup: one entry per submitter
(define-map submitter-to-entry principal uint)

;; Tracks which (voter, entry-id) pairs have already voted
(define-map votes-cast
    { voter: principal, entry-id: uint }
    bool
)

;; DAO membership registry — members hold design-dao-token voting power
(define-map members principal bool)

;; -----------------------------------------------------------------------
;; private functions
;; -----------------------------------------------------------------------

;; Assert that the caller is the contract owner
(define-private (assert-owner)
    (if (is-eq tx-sender CONTRACT-OWNER)
        (ok true)
        ERR-NOT-OWNER)
)

;; Assert the competition is in the expected phase
(define-private (assert-phase (expected-phase uint))
    (if (is-eq (var-get current-phase) expected-phase)
        (ok true)
        ERR-INVALID-PHASE)
)

;; Assert the caller holds DAO membership
(define-private (assert-member)
    (if (default-to false (map-get? members tx-sender))
        (ok true)
        ERR-NOT-MEMBER)
)

;; Internal helper: compare two entries and return the one with the higher vote count.
;; Used in fold to find the winning entry.
(define-private (pick-winner (candidate-id uint) (current-best uint))
    (let (
        (candidate (map-get? entries candidate-id))
        (best      (map-get? entries current-best))
    )
        (match candidate c-entry
            (match best b-entry
                ;; Both exist — pick the higher vote count (ties go to lower id / first)
                (if (> (get vote-count c-entry) (get vote-count b-entry))
                    candidate-id
                    current-best)
                ;; best not found — candidate wins by default
                candidate-id)
            ;; candidate not found — keep current best
            current-best)
    )
)

;; -----------------------------------------------------------------------
;; public functions
;; -----------------------------------------------------------------------

;; --- Governance / Setup ---

;; Grant DAO membership to a principal and mint one voting token.
;; Only the contract owner can grant membership.
(define-public (grant-membership (recipient principal))
    (begin
        (try! (assert-owner))
        (asserts! (not (default-to false (map-get? members recipient))) ERR-ALREADY-MEMBER)
        (map-set members recipient true)
        (try! (ft-mint? design-dao-token u1 recipient))
        (ok true)
    )
)

;; Revoke DAO membership. The token is burned. Owner only.
(define-public (revoke-membership (member principal))
    (begin
        (try! (assert-owner))
        (asserts! (default-to false (map-get? members member)) ERR-NOT-MEMBER)
        (map-delete members member)
        (try! (ft-burn? design-dao-token u1 member))
        (ok true)
    )
)

;; Initialize / reset a competition. Transitions from SETUP → SETUP with a new title.
;; Must be called before opening submissions.
;; Owner funds the prize escrow by sending STX with this call.
(define-public (initialize-competition (title (string-ascii 80)) (prize-amount uint))
    (begin
        (try! (assert-owner))
        (try! (assert-phase PHASE-SETUP))
        (asserts! (> prize-amount u0) ERR-ZERO-PRIZE)
        ;; Lock prize STX into the contract
        (try! (stx-transfer? prize-amount tx-sender (as-contract tx-sender)))
        (var-set competition-title title)
        (var-set prize-pool prize-amount)
        (var-set entry-count u0)
        (var-set winning-entry-id u0)
        (var-set prize-claimed false)
        (ok true)
    )
)

;; --- Phase Transitions (owner only) ---

;; Open the submission window.
(define-public (open-submissions)
    (begin
        (try! (assert-owner))
        (try! (assert-phase PHASE-SETUP))
        (var-set current-phase PHASE-SUBMISSION)
        (ok true)
    )
)

;; Close submissions and open the voting window.
(define-public (open-voting)
    (begin
        (try! (assert-owner))
        (try! (assert-phase PHASE-SUBMISSION))
        (var-set current-phase PHASE-VOTING)
        (ok true)
    )
)

;; --- Submission ---

;; Submit a design entry. Only DAO members may submit, one entry per member.
;; The design-hash (SHA-256 of the design file) keeps the submission blind.
(define-public (submit-entry (design-hash (buff 32)))
    (let ((new-id (+ (var-get entry-count) u1)))
        (try! (assert-phase PHASE-SUBMISSION))
        (try! (assert-member))
        ;; One submission per principal
        (asserts! (is-none (map-get? submitter-to-entry tx-sender)) ERR-ALREADY-SUBMITTED)
        ;; Store the entry
        (map-set entries new-id {
            submitter:   tx-sender,
            design-hash: design-hash,
            vote-count:  u0
        })
        (map-set submitter-to-entry tx-sender new-id)
        (var-set entry-count new-id)
        (ok new-id)
    )
)

;; --- Voting ---

;; Cast a merit-based vote for an entry. Voters cannot vote for their own submission.
;; Each member gets exactly one vote per entry (duplicate votes rejected).
(define-public (cast-vote (entry-id uint))
    (let (
        (voter-token-balance (ft-get-balance design-dao-token tx-sender))
        (entry (unwrap! (map-get? entries entry-id) ERR-SUBMISSION-NOT-FOUND))
    )
        (try! (assert-phase PHASE-VOTING))
        ;; Caller must be a DAO member with at least one token
        (asserts! (> voter-token-balance u0) ERR-NOT-MEMBER)
        ;; No self-voting
        (asserts! (not (is-eq tx-sender (get submitter entry))) ERR-SELF-VOTE)
        ;; No duplicate votes
        (asserts! (is-none (map-get? votes-cast { voter: tx-sender, entry-id: entry-id }))
                  ERR-ALREADY-VOTED)
        ;; Record the vote
        (map-set votes-cast { voter: tx-sender, entry-id: entry-id } true)
        ;; Increment the entry's vote tally
        (map-set entries entry-id (merge entry { vote-count: (+ (get vote-count entry) u1) }))
        (ok true)
    )
)

;; --- Finalization ---

;; Tally votes and record the winning entry. Owner only, must be in VOTING phase.
;; Supports up to 200 entries (adjust list size if more are expected).
(define-public (finalize-competition)
    (begin
        (try! (assert-owner))
        (try! (assert-phase PHASE-VOTING))
        (let (
            (total-entries (var-get entry-count))
        )
            (asserts! (> total-entries u0) ERR-NO-WINNER)
            ;; Build a list of entry IDs 1..N (up to 200) and fold to find the winner
            (let ((winner-id
                (fold pick-winner
                    (list
                        u1   u2   u3   u4   u5   u6   u7   u8   u9   u10
                        u11  u12  u13  u14  u15  u16  u17  u18  u19  u20
                        u21  u22  u23  u24  u25  u26  u27  u28  u29  u30
                        u31  u32  u33  u34  u35  u36  u37  u38  u39  u40
                        u41  u42  u43  u44  u45  u46  u47  u48  u49  u50
                        u51  u52  u53  u54  u55  u56  u57  u58  u59  u60
                        u61  u62  u63  u64  u65  u66  u67  u68  u69  u70
                        u71  u72  u73  u74  u75  u76  u77  u78  u79  u80
                        u81  u82  u83  u84  u85  u86  u87  u88  u89  u90
                        u91  u92  u93  u94  u95  u96  u97  u98  u99  u100
                        u101 u102 u103 u104 u105 u106 u107 u108 u109 u110
                        u111 u112 u113 u114 u115 u116 u117 u118 u119 u120
                        u121 u122 u123 u124 u125 u126 u127 u128 u129 u130
                        u131 u132 u133 u134 u135 u136 u137 u138 u139 u140
                        u141 u142 u143 u144 u145 u146 u147 u148 u149 u150
                        u151 u152 u153 u154 u155 u156 u157 u158 u159 u160
                        u161 u162 u163 u164 u165 u166 u167 u168 u169 u170
                        u171 u172 u173 u174 u175 u176 u177 u178 u179 u180
                        u181 u182 u183 u184 u185 u186 u187 u188 u189 u190
                        u191 u192 u193 u194 u195 u196 u197 u198 u199 u200
                    )
                    u0
                )
            ))
                ;; Verify the resolved winner actually exists (entry-count could be < 200)
                (asserts! (is-some (map-get? entries winner-id)) ERR-NO-WINNER)
                (var-set winning-entry-id winner-id)
                (var-set current-phase PHASE-FINALIZED)
                (ok winner-id)
            )
        )
    )
)

;; Claim the prize. Only the winner of the finalized competition may call this.
(define-public (claim-prize)
    (let (
        (winner-id (var-get winning-entry-id))
        (winner-entry (unwrap! (map-get? entries winner-id) ERR-NO-WINNER))
        (pool (var-get prize-pool))
    )
        (try! (assert-phase PHASE-FINALIZED))
        (asserts! (not (var-get prize-claimed)) ERR-PRIZE-CLAIMED)
        (asserts! (is-eq tx-sender (get submitter winner-entry)) ERR-NOT-WINNER)
        (asserts! (> pool u0) ERR-ZERO-PRIZE)
        ;; Mark claimed before transfer (checks-effects-interactions pattern)
        (var-set prize-claimed true)
        ;; Transfer escrowed STX to winner
        (try! (as-contract (stx-transfer? pool tx-sender (get submitter winner-entry))))
        (ok pool)
    )
)

;; Reset the competition back to SETUP phase. Owner only, must be FINALIZED and prize claimed.
(define-public (reset-competition)
    (begin
        (try! (assert-owner))
        (try! (assert-phase PHASE-FINALIZED))
        (asserts! (var-get prize-claimed) ERR-PRIZE-CLAIMED)
        (var-set current-phase PHASE-SETUP)
        (var-set entry-count u0)
        (var-set winning-entry-id u0)
        (var-set prize-pool u0)
        (var-set competition-title "")
        (var-set prize-claimed false)
        (ok true)
    )
)

;; -----------------------------------------------------------------------
;; read-only functions
;; -----------------------------------------------------------------------

;; Return the current competition phase as a human-readable string.
(define-read-only (get-phase)
    (let ((phase (var-get current-phase)))
        (if (is-eq phase PHASE-SETUP)       "setup"
        (if (is-eq phase PHASE-SUBMISSION)  "submission"
        (if (is-eq phase PHASE-VOTING)      "voting"
                                            "finalized")))
    )
)

;; Return competition metadata.
(define-read-only (get-competition-info)
    {
        title:        (var-get competition-title),
        phase:        (var-get current-phase),
        entry-count:  (var-get entry-count),
        prize-pool:   (var-get prize-pool),
        winning-id:   (var-get winning-entry-id),
        prize-claimed: (var-get prize-claimed)
    }
)

;; Return entry details for a given entry-id.
(define-read-only (get-entry (entry-id uint))
    (map-get? entries entry-id)
)

;; Return the entry id submitted by a given principal (if any).
(define-read-only (get-entry-by-submitter (submitter principal))
    (map-get? submitter-to-entry submitter)
)

;; Check whether a given principal is a DAO member.
(define-read-only (is-member (who principal))
    (default-to false (map-get? members who))
)

;; Return the voting-token balance of a principal.
(define-read-only (get-token-balance (who principal))
    (ft-get-balance design-dao-token who)
)

;; Check whether a voter has voted on a specific entry.
(define-read-only (has-voted (voter principal) (entry-id uint))
    (default-to false (map-get? votes-cast { voter: voter, entry-id: entry-id }))
)

;; Return the current prize pool balance.
(define-read-only (get-prize-pool)
    (var-get prize-pool)
)

;; Return the winning entry id (0 if not finalized yet).
(define-read-only (get-winner)
    (var-get winning-entry-id)
)
