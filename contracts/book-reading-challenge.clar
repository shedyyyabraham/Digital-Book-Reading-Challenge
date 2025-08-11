;; reading-challenge.clar
;; Core contract for book logging, streaks, and friend challenges

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u401))
(define-constant ERR_BOOK_NOT_FOUND (err u404))
(define-constant ERR_INVALID_INPUT (err u400))
(define-constant ERR_ALREADY_EXISTS (err u409))

;; Data Maps
(define-map books
  { book-id: uint }
  {
    title: (string-ascii 100),
    author: (string-ascii 50),
    pages: uint,
    added-by: principal,
    added-at: uint
  }
)

(define-map user-books
  { user: principal, book-id: uint }
  {
    started-at: uint,
    completed-at: (optional uint),
    progress: uint
  }
)

(define-map user-stats
  { user: principal }
  {
    books-completed: uint,
    current-streak: uint,
    longest-streak: uint,
    last-completed: (optional uint)
  }
)

(define-map friendships
  { user1: principal, user2: principal }
  { accepted: bool, requested-at: uint }
)

(define-map challenges
  { challenge-id: uint }
  {
    creator: principal,
    target-books: uint,
    deadline: uint,
    participants: (list 20 principal),
    created-at: uint
  }
)

;; Data Variables
(define-data-var next-book-id uint u1)
(define-data-var next-challenge-id uint u1)

;; Book Management
(define-public (add-book (title (string-ascii 100)) (author (string-ascii 50)) (pages uint))
  (let ((book-id (var-get next-book-id)))
    (asserts! (> pages u0) ERR_INVALID_INPUT)
    (map-set books
      { book-id: book-id }
      {
        title: title,
        author: author,
        pages: pages,
        added-by: tx-sender,
        added-at: stacks-block-height
      }
    )
    (var-set next-book-id (+ book-id u1))
    (ok book-id)
  )
)

;; Reading Progress
(define-public (start-book (book-id uint))
  (let ((book-exists (is-some (map-get? books { book-id: book-id }))))
    (asserts! book-exists ERR_BOOK_NOT_FOUND)
    (asserts! (is-none (map-get? user-books { user: tx-sender, book-id: book-id })) ERR_ALREADY_EXISTS)
    (map-set user-books
      { user: tx-sender, book-id: book-id }
      {
        started-at: stacks-block-height,
        completed-at: none,
        progress: u0
      }
    )
    (ok true)
  )
)

(define-public (complete-book (book-id uint))
  (let (
    (user-book (unwrap! (map-get? user-books { user: tx-sender, book-id: book-id }) ERR_BOOK_NOT_FOUND))
    (current-stats (default-to { books-completed: u0, current-streak: u0, longest-streak: u0, last-completed: none }
                                (map-get? user-stats { user: tx-sender })))
  )
    (asserts! (is-none (get completed-at user-book)) ERR_ALREADY_EXISTS)
    (map-set user-books
      { user: tx-sender, book-id: book-id }
      (merge user-book { completed-at: (some stacks-block-height), progress: u100 })
    )
    (let (
      (new-completed (+ (get books-completed current-stats) u1))
      (new-streak (calculate-streak (get last-completed current-stats)))
      (longest (if (> new-streak (get longest-streak current-stats)) new-streak (get longest-streak current-stats)))
    )
      (map-set user-stats
        { user: tx-sender }
        {
          books-completed: new-completed,
          current-streak: new-streak,
          longest-streak: longest,
          last-completed: (some stacks-block-height)
        }
      )
    )
    (ok true)
  )
)

;; Friend System
(define-public (send-friend-request (friend principal))
  (begin
    (asserts! (not (is-eq tx-sender friend)) ERR_INVALID_INPUT)
    (asserts! (is-none (map-get? friendships { user1: tx-sender, user2: friend })) ERR_ALREADY_EXISTS)
    (asserts! (is-none (map-get? friendships { user1: friend, user2: tx-sender })) ERR_ALREADY_EXISTS)
    (map-set friendships
      { user1: tx-sender, user2: friend }
      { accepted: false, requested-at: stacks-block-height }
    )
    (ok true)
  )
)

(define-public (accept-friend-request (friend principal))
  (let ((request (unwrap! (map-get? friendships { user1: friend, user2: tx-sender }) ERR_BOOK_NOT_FOUND)))
    (asserts! (not (get accepted request)) ERR_ALREADY_EXISTS)
    (map-set friendships
      { user1: friend, user2: tx-sender }
      (merge request { accepted: true })
    )
    (ok true)
  )
)

;; Challenge System
(define-public (create-challenge (target-books uint) (deadline uint))
  (let ((challenge-id (var-get next-challenge-id)))
    (asserts! (> target-books u0) ERR_INVALID_INPUT)
    (asserts! (> deadline stacks-block-height) ERR_INVALID_INPUT)
    (map-set challenges
      { challenge-id: challenge-id }
      {
        creator: tx-sender,
        target-books: target-books,
        deadline: deadline,
        participants: (list tx-sender),
        created-at: stacks-block-height
      }
    )
    (var-set next-challenge-id (+ challenge-id u1))
    (ok challenge-id)
  )
)

(define-public (join-challenge (challenge-id uint))
  (let (
    (challenge (unwrap! (map-get? challenges { challenge-id: challenge-id }) ERR_BOOK_NOT_FOUND))
    (participants (get participants challenge))
  )
    (asserts! (< (len participants) u20) ERR_INVALID_INPUT)
    (asserts! (not (is-some (index-of participants tx-sender))) ERR_ALREADY_EXISTS)
    (asserts! (> (get deadline challenge) stacks-block-height) ERR_INVALID_INPUT)
    (map-set challenges
      { challenge-id: challenge-id }
      (merge challenge { participants: (unwrap! (as-max-len? (append participants tx-sender) u20) ERR_INVALID_INPUT) })
    )
    (ok true)
  )
)

;; Helper Functions
(define-private (calculate-streak (last-completed (optional uint)))
  (match last-completed
    some-block (if (<= (- stacks-block-height some-block) u2016) ;; ~2 weeks
                   u1
                   u0)
    u1
  )
)

;; Read-only Functions
(define-read-only (get-book (book-id uint))
  (map-get? books { book-id: book-id })
)

(define-read-only (get-user-stats (user principal))
  (default-to { books-completed: u0, current-streak: u0, longest-streak: u0, last-completed: none }
              (map-get? user-stats { user: user }))
)

(define-read-only (get-user-book (user principal) (book-id uint))
  (map-get? user-books { user: user, book-id: book-id })
)

(define-read-only (get-challenge (challenge-id uint))
  (map-get? challenges { challenge-id: challenge-id })
)

(define-read-only (are-friends (user1 principal) (user2 principal))
  (or
    (default-to false (get accepted (map-get? friendships { user1: user1, user2: user2 })))
    (default-to false (get accepted (map-get? friendships { user1: user2, user2: user1 })))
  )
)
