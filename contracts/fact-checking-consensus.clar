;; title: fact-checking-consensus
;; version: 1.0.0
;; summary: News verification platform with crowdsourced fact-checking
;; description: Manages journalist credentialing, verification workflows, source transparency,
;;              consensus mechanisms, and misinformation detection

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ARTICLE-NOT-FOUND (err u101))
(define-constant ERR-JOURNALIST-NOT-FOUND (err u102))
(define-constant ERR-ALREADY-VOTED (err u103))
(define-constant ERR-INVALID-STATUS (err u104))

;; Verification status
(define-constant STATUS-PENDING u0)
(define-constant STATUS-VERIFIED u1)
(define-constant STATUS-DISPUTED u2)
(define-constant STATUS-FALSE u3)

;; data vars
(define-data-var article-counter uint u0)
(define-data-var journalist-counter uint u0)
(define-data-var checker-counter uint u0)

;; data maps
(define-map articles
  { article-id: uint }
  {
    author: principal,
    title: (string-utf8 200),
    content-hash: (buff 32),
    sources: (list 10 (buff 32)),
    status: uint,
    upvotes: uint,
    downvotes: uint,
    submitted-at: uint
  }
)

(define-map journalists
  { journalist-id: uint }
  {
    principal: principal,
    credentials-hash: (buff 32),
    verified: bool,
    reputation-score: uint,
    articles-published: uint,
    joined-at: uint
  }
)

(define-map fact-checkers
  { checker-id: uint }
  {
    principal: principal,
    reputation-score: uint,
    checks-completed: uint,
    accuracy-rate: uint,
    joined-at: uint
  }
)

(define-map article-votes
  { article-id: uint, voter: principal }
  { vote: bool, voted-at: uint }
)

(define-map journalist-principals
  { principal: principal }
  { journalist-id: uint }
)

;; public functions
(define-public (register-journalist (credentials-hash (buff 32)))
  (let ((journalist-id (+ (var-get journalist-counter) u1)))
    (map-set journalists
      { journalist-id: journalist-id }
      {
        principal: tx-sender,
        credentials-hash: credentials-hash,
        verified: false,
        reputation-score: u100,
        articles-published: u0,
        joined-at: stacks-block-height
      }
    )
    (map-set journalist-principals { principal: tx-sender } { journalist-id: journalist-id })
    (var-set journalist-counter journalist-id)
    (ok journalist-id)
  )
)

(define-public (register-fact-checker)
  (let ((checker-id (+ (var-get checker-counter) u1)))
    (map-set fact-checkers
      { checker-id: checker-id }
      {
        principal: tx-sender,
        reputation-score: u100,
        checks-completed: u0,
        accuracy-rate: u100,
        joined-at: stacks-block-height
      }
    )
    (var-set checker-counter checker-id)
    (ok checker-id)
  )
)

(define-public (submit-article
  (title (string-utf8 200))
  (content-hash (buff 32))
  (sources (list 10 (buff 32)))
)
  (let ((article-id (+ (var-get article-counter) u1)))
    (map-set articles
      { article-id: article-id }
      {
        author: tx-sender,
        title: title,
        content-hash: content-hash,
        sources: sources,
        status: STATUS-PENDING,
        upvotes: u0,
        downvotes: u0,
        submitted-at: stacks-block-height
      }
    )
    (var-set article-counter article-id)
    (ok article-id)
  )
)

(define-public (vote-article (article-id uint) (approve bool))
  (let (
    (article (unwrap! (map-get? articles { article-id: article-id }) ERR-ARTICLE-NOT-FOUND))
    (existing-vote (map-get? article-votes { article-id: article-id, voter: tx-sender }))
  )
    (asserts! (is-none existing-vote) ERR-ALREADY-VOTED)
    
    (map-set article-votes
      { article-id: article-id, voter: tx-sender }
      { vote: approve, voted-at: stacks-block-height }
    )
    
    (map-set articles
      { article-id: article-id }
      (merge article {
        upvotes: (if approve (+ (get upvotes article) u1) (get upvotes article)),
        downvotes: (if approve (get downvotes article) (+ (get downvotes article) u1))
      })
    )
    (ok true)
  )
)

(define-public (verify-article (article-id uint) (new-status uint))
  (let ((article (unwrap! (map-get? articles { article-id: article-id }) ERR-ARTICLE-NOT-FOUND)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-status STATUS-FALSE) ERR-INVALID-STATUS)
    
    (map-set articles
      { article-id: article-id }
      (merge article { status: new-status })
    )
    (ok true)
  )
)

(define-public (verify-journalist (journalist-id uint) (approve bool))
  (let ((journalist (unwrap! (map-get? journalists { journalist-id: journalist-id }) ERR-JOURNALIST-NOT-FOUND)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (map-set journalists
      { journalist-id: journalist-id }
      (merge journalist { verified: approve })
    )
    (ok true)
  )
)

;; read only functions
(define-read-only (get-article (article-id uint))
  (ok (map-get? articles { article-id: article-id }))
)

(define-read-only (get-journalist (journalist-id uint))
  (ok (map-get? journalists { journalist-id: journalist-id }))
)

(define-read-only (get-fact-checker (checker-id uint))
  (ok (map-get? fact-checkers { checker-id: checker-id }))
)

(define-read-only (get-article-count)
  (ok (var-get article-counter))
)
