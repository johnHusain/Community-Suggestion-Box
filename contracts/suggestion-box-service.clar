;; Community Suggestion Box Smart Contract
;; A comprehensive feedback collection system with voting, status tracking, and implementation verification

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_SUGGESTION_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_VOTED (err u102))
(define-constant ERR_INVALID_STATUS (err u103))
(define-constant ERR_CANNOT_VOTE_OWN_SUGGESTION (err u104))
(define-constant ERR_SUGGESTION_NOT_ACTIVE (err u105))
(define-constant ERR_INVALID_VERIFICATION (err u106))

;; Suggestion Status Enum
(define-constant STATUS_PENDING u0)
(define-constant STATUS_UNDER_REVIEW u1)
(define-constant STATUS_APPROVED u2)
(define-constant STATUS_IN_PROGRESS u3)
(define-constant STATUS_IMPLEMENTED u4)
(define-constant STATUS_REJECTED u5)

;; Data Variables
(define-data-var next-suggestion-id uint u1)
(define-data-var contract-paused bool false)

;; Data Maps
(define-map suggestions uint {
    title: (string-ascii 100),
    description: (string-ascii 500),
    author: principal,
    created-at: uint,
    status: uint,
    upvotes: uint,
    downvotes: uint,
    category: (string-ascii 50),
    implementation-notes: (optional (string-ascii 300)),
    verified-at: (optional uint)
})

(define-map votes {suggestion-id: uint, voter: principal} {
    vote-type: bool, ;; true for upvote, false for downvote
    voted-at: uint
})

(define-map user-suggestions principal (list 50 uint))

(define-map moderators principal bool)

;; Authorization Functions
(define-private (is-contract-owner (user principal))
    (is-eq user CONTRACT_OWNER))

(define-private (is-moderator (user principal))
    (default-to false (map-get? moderators user)))

(define-private (is-authorized (user principal))
    (or (is-contract-owner user) (is-moderator user)))

;; Validation Functions
(define-private (is-valid-status (status uint))
    (and (>= status STATUS_PENDING) (<= status STATUS_REJECTED)))

(define-private (can-vote-on-suggestion (suggestion-id uint) (voter principal))
    (match (map-get? suggestions suggestion-id)
        suggestion (and
            (not (is-eq (get author suggestion) voter))
            (is-eq (get status suggestion) STATUS_PENDING))
        false))

;; Core Functions

;; Submit a new suggestion
(define-public (submit-suggestion (title (string-ascii 100))
                                 (description (string-ascii 500))
                                 (category (string-ascii 50)))
    (let ((suggestion-id (var-get next-suggestion-id))
          (current-height stacks-block-height))
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts! (> (len title) u0) ERR_INVALID_VERIFICATION)
        (asserts! (> (len description) u0) ERR_INVALID_VERIFICATION)

        ;; Create the suggestion
        (map-set suggestions suggestion-id {
            title: title,
            description: description,
            author: tx-sender,
            created-at: current-height,
            status: STATUS_PENDING,
            upvotes: u0,
            downvotes: u0,
            category: category,
            implementation-notes: none,
            verified-at: none
        })

        ;; Add to user's suggestion list
        (map-set user-suggestions tx-sender
            (unwrap-panic (as-max-len?
                (append (default-to (list) (map-get? user-suggestions tx-sender)) suggestion-id)
                u50)))

        ;; Increment next ID
        (var-set next-suggestion-id (+ suggestion-id u1))

        (ok suggestion-id)))

;; Vote on a suggestion
(define-public (vote-on-suggestion (suggestion-id uint) (is-upvote bool))
    (let ((voter tx-sender)
          (current-height stacks-block-height))
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts! (can-vote-on-suggestion suggestion-id voter) ERR_CANNOT_VOTE_OWN_SUGGESTION)
        (asserts! (is-none (map-get? votes {suggestion-id: suggestion-id, voter: voter})) ERR_ALREADY_VOTED)

        (match (map-get? suggestions suggestion-id)
            suggestion (begin
                ;; Record the vote
                (map-set votes {suggestion-id: suggestion-id, voter: voter} {
                    vote-type: is-upvote,
                    voted-at: current-height
                })

                ;; Update vote counts
                (if is-upvote
                    (map-set suggestions suggestion-id
                        (merge suggestion {upvotes: (+ (get upvotes suggestion) u1)}))
                    (map-set suggestions suggestion-id
                        (merge suggestion {downvotes: (+ (get downvotes suggestion) u1)})))

                (ok true))
            ERR_SUGGESTION_NOT_FOUND)))

;; Update suggestion status (moderators only)
(define-public (update-suggestion-status (suggestion-id uint)
                                        (new-status uint)
                                        (notes (optional (string-ascii 300))))
    (begin
        (asserts! (is-authorized tx-sender) ERR_UNAUTHORIZED)
        (asserts! (is-valid-status new-status) ERR_INVALID_STATUS)

        (match (map-get? suggestions suggestion-id)
            suggestion (begin
                (map-set suggestions suggestion-id
                    (merge suggestion {
                        status: new-status,
                        implementation-notes: notes
                    }))
                (ok true))
            ERR_SUGGESTION_NOT_FOUND)))

;; Verify implementation (moderators only)
(define-public (verify-implementation (suggestion-id uint))
    (begin
        (asserts! (is-authorized tx-sender) ERR_UNAUTHORIZED)

        (match (map-get? suggestions suggestion-id)
            suggestion (begin
                (asserts! (is-eq (get status suggestion) STATUS_IN_PROGRESS) ERR_INVALID_STATUS)
                (map-set suggestions suggestion-id
                    (merge suggestion {
                        status: STATUS_IMPLEMENTED,
                        verified-at: (some stacks-block-height)
                    }))
                (ok true))
            ERR_SUGGESTION_NOT_FOUND)))

;; Admin Functions

;; Add moderator (contract owner only)
(define-public (add-moderator (user principal))
    (begin
        (asserts! (is-contract-owner tx-sender) ERR_UNAUTHORIZED)
        (map-set moderators user true)
        (ok true)))

;; Remove moderator (contract owner only)
(define-public (remove-moderator (user principal))
    (begin
        (asserts! (is-contract-owner tx-sender) ERR_UNAUTHORIZED)
        (map-delete moderators user)
        (ok true)))

;; Pause/unpause contract (contract owner only)
(define-public (set-contract-pause (paused bool))
    (begin
        (asserts! (is-contract-owner tx-sender) ERR_UNAUTHORIZED)
        (var-set contract-paused paused)
        (ok true)))

;; Read-only Functions

;; Get suggestion details
(define-read-only (get-suggestion (suggestion-id uint))
    (map-get? suggestions suggestion-id))

;; Get user's vote on a suggestion
(define-read-only (get-user-vote (suggestion-id uint) (user principal))
    (map-get? votes {suggestion-id: suggestion-id, voter: user}))

;; Get user's suggestions
(define-read-only (get-user-suggestions (user principal))
    (default-to (list) (map-get? user-suggestions user)))

;; Get suggestion count
(define-read-only (get-suggestion-count)
    (- (var-get next-suggestion-id) u1))

;; Check if user is moderator
(define-read-only (is-user-moderator (user principal))
    (is-moderator user))

;; Get contract status
(define-read-only (get-contract-status)
    {
        paused: (var-get contract-paused),
        total-suggestions: (get-suggestion-count),
        owner: CONTRACT_OWNER
    })

;; Get suggestion vote summary
(define-read-only (get-suggestion-votes (suggestion-id uint))
    (match (map-get? suggestions suggestion-id)
        suggestion (some {
            upvotes: (get upvotes suggestion),
            downvotes: (get downvotes suggestion),
            net-votes: (- (get upvotes suggestion) (get downvotes suggestion))
        })
        none))

;; Get suggestions by status (returns first 20 matching suggestions)
(define-read-only (get-suggestions-by-status (target-status uint) (limit uint))
    (let ((max-id (var-get next-suggestion-id))
          (result-data (fold check-and-collect-suggestion
                            (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15 u16 u17 u18 u19 u20)
                            {status: target-status, max-id: max-id, results: (list)})))
        (get results result-data)))

;; Helper function for fold operation
(define-private (check-and-collect-suggestion (id uint) (acc {status: uint, max-id: uint, results: (list 20 uint)}))
    (let ((target-status (get status acc))
          (max-id (get max-id acc))
          (current-results (get results acc)))
        (if (and (< id max-id) (< (len current-results) u20))
            (match (map-get? suggestions id)
                suggestion (if (is-eq (get status suggestion) target-status)
                              {status: target-status,
                               max-id: max-id,
                               results: (unwrap-panic (as-max-len? (append current-results id) u20))}
                              acc)
                acc)
            acc)))

;; Helper function to check if suggestion matches status
(define-private (check-suggestion-status (id uint))
    (match (map-get? suggestions id)
        suggestion (and
            (< id (var-get next-suggestion-id))
            (is-eq (get status suggestion) STATUS_PENDING)) ;; For now, hardcoded to pending
        false))

;; Initialize contract with owner as first moderator
(map-set moderators CONTRACT_OWNER true)
