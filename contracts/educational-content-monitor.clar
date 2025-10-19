;; Educational Content Monitor Smart Contract
;; Update plant information, seasonal descriptions, and coordinate botanical education materials

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_OWNER_ONLY (err u200))
(define-constant ERR_NOT_FOUND (err u201))
(define-constant ERR_ALREADY_EXISTS (err u202))
(define-constant ERR_INVALID_INPUT (err u203))
(define-constant ERR_UNAUTHORIZED (err u204))
(define-constant ERR_VERSION_CONFLICT (err u205))

;; Data Variables
(define-data-var next-content-id uint u1)
(define-data-var next-version-id uint u1)
(define-data-var content-active bool true)
(define-data-var total-content-items uint u0)
(define-data-var moderator-count uint u1)

;; Data Maps
(define-map educational-content
  uint
  {
    title: (string-ascii 200),
    content-type: (string-ascii 50),
    description: (string-ascii 1000),
    plant-species-id: (optional uint),
    season: (string-ascii 20),
    difficulty-level: (string-ascii 20),
    target-audience: (string-ascii 50),
    learning-objectives: (string-ascii 500),
    multimedia-url: (string-ascii 300),
    creator: principal,
    creation-date: uint,
    last-updated: uint,
    version: uint,
    status: (string-ascii 20),
    approval-status: (string-ascii 20),
    view-count: uint,
    rating-sum: uint,
    rating-count: uint
  }
)

(define-map content-versions
  { content-id: uint, version: uint }
  {
    content-hash: (string-ascii 64),
    change-description: (string-ascii 300),
    editor: principal,
    edit-date: uint,
    previous-version: (optional uint)
  }
)

(define-map seasonal-content
  (string-ascii 20)
  (list 100 uint)
)

(define-map content-by-species
  uint
  (list 50 uint)
)

(define-map user-content-stats
  principal
  {
    content-created: uint,
    content-edited: uint,
    last-activity: uint,
    reputation-score: uint,
    expert-status: bool,
    specialization: (string-ascii 100)
  }
)

(define-map content-ratings
  { content-id: uint, rater: principal }
  {
    rating: uint,
    review: (string-ascii 500),
    date: uint
  }
)

(define-map moderators principal bool)

;; Content quality tracking
(define-map content-quality-metrics
  uint
  {
    accuracy-score: uint,
    completeness-score: uint,
    clarity-score: uint,
    usefulness-score: uint,
    last-reviewed: uint,
    reviewer: principal
  }
)

;; Initialize contract owner as moderator
(map-set moderators CONTRACT_OWNER true)

;; Public Functions

;; Create new educational content
(define-public (create-educational-content
  (title (string-ascii 200))
  (content-type (string-ascii 50))
  (description (string-ascii 1000))
  (plant-species-id (optional uint))
  (season (string-ascii 20))
  (difficulty-level (string-ascii 20))
  (target-audience (string-ascii 50))
  (learning-objectives (string-ascii 500))
  (multimedia-url (string-ascii 300))
  (content-hash (string-ascii 64))
)
  (let
    (
      (content-id (var-get next-content-id))
      (version-id (var-get next-version-id))
      (current-block-height stacks-block-height)
    )
    (asserts! (var-get content-active) (err u206))
    (asserts! (> (len title) u0) ERR_INVALID_INPUT)
    (asserts! (> (len description) u0) ERR_INVALID_INPUT)
    
    ;; Store educational content
    (map-set educational-content content-id
      {
        title: title,
        content-type: content-type,
        description: description,
        plant-species-id: plant-species-id,
        season: season,
        difficulty-level: difficulty-level,
        target-audience: target-audience,
        learning-objectives: learning-objectives,
        multimedia-url: multimedia-url,
        creator: tx-sender,
        creation-date: current-block-height,
        last-updated: current-block-height,
        version: u1,
        status: "active",
        approval-status: "pending",
        view-count: u0,
        rating-sum: u0,
        rating-count: u0
      }
    )
    
    ;; Store initial version
    (map-set content-versions { content-id: content-id, version: u1 }
      {
        content-hash: content-hash,
        change-description: "Initial creation",
        editor: tx-sender,
        edit-date: current-block-height,
        previous-version: none
      }
    )
    
    ;; Update seasonal index
    (map-set seasonal-content season
      (unwrap-panic (as-max-len?
        (append
          (default-to (list) (map-get? seasonal-content season))
          content-id
        ) u100
      ))
    )
    
    ;; Update species content index if applicable
    (match plant-species-id
      species-id
        (map-set content-by-species species-id
          (unwrap-panic (as-max-len?
            (append
              (default-to (list) (map-get? content-by-species species-id))
              content-id
            ) u50
          ))
        )
      true
    )
    
    ;; Update user statistics
    (let
      (
        (current-stats (default-to
          { content-created: u0, content-edited: u0, last-activity: u0, reputation-score: u0, expert-status: false, specialization: "" }
          (map-get? user-content-stats tx-sender)
        ))
      )
      (map-set user-content-stats tx-sender
        (merge current-stats
          {
            content-created: (+ (get content-created current-stats) u1),
            last-activity: current-block-height,
            reputation-score: (+ (get reputation-score current-stats) u15)
          }
        )
      )
    )
    
    ;; Update counters
    (var-set next-content-id (+ content-id u1))
    (var-set next-version-id (+ version-id u1))
    (var-set total-content-items (+ (var-get total-content-items) u1))
    
    (print { event: "content-created", content-id: content-id, title: title, creator: tx-sender })
    (ok content-id)
  )
)

;; Update existing educational content
(define-public (update-educational-content
  (content-id uint)
  (description (string-ascii 1000))
  (multimedia-url (string-ascii 300))
  (learning-objectives (string-ascii 500))
  (content-hash (string-ascii 64))
  (change-description (string-ascii 300))
)
  (let
    (
      (content-data (unwrap! (map-get? educational-content content-id) ERR_NOT_FOUND))
      (is-creator (is-eq tx-sender (get creator content-data)))
      (is-moderator (default-to false (map-get? moderators tx-sender)))
      (new-version (+ (get version content-data) u1))
      (current-block-height stacks-block-height)
    )
    (asserts! (or is-creator is-moderator) ERR_UNAUTHORIZED)
    (asserts! (var-get content-active) (err u206))
    (asserts! (is-eq (get status content-data) "active") (err u207))
    
    ;; Update content
    (map-set educational-content content-id
      (merge content-data
        {
          description: description,
          multimedia-url: multimedia-url,
          learning-objectives: learning-objectives,
          last-updated: current-block-height,
          version: new-version,
          approval-status: "pending"
        }
      )
    )
    
    ;; Store new version
    (map-set content-versions { content-id: content-id, version: new-version }
      {
        content-hash: content-hash,
        change-description: change-description,
        editor: tx-sender,
        edit-date: current-block-height,
        previous-version: (some (get version content-data))
      }
    )
    
    ;; Update user statistics
    (let
      (
        (current-stats (default-to
          { content-created: u0, content-edited: u0, last-activity: u0, reputation-score: u0, expert-status: false, specialization: "" }
          (map-get? user-content-stats tx-sender)
        ))
      )
      (map-set user-content-stats tx-sender
        (merge current-stats
          {
            content-edited: (+ (get content-edited current-stats) u1),
            last-activity: current-block-height,
            reputation-score: (+ (get reputation-score current-stats) u10)
          }
        )
      )
    )
    
    (var-set next-version-id (+ (var-get next-version-id) u1))
    (print { event: "content-updated", content-id: content-id, version: new-version, editor: tx-sender })
    (ok new-version)
  )
)

;; Approve content (moderators only)
(define-public (approve-content (content-id uint))
  (let
    (
      (content-data (unwrap! (map-get? educational-content content-id) ERR_NOT_FOUND))
    )
    (asserts! (default-to false (map-get? moderators tx-sender)) ERR_OWNER_ONLY)
    (map-set educational-content content-id
      (merge content-data { approval-status: "approved" })
    )
    (print { event: "content-approved", content-id: content-id, approver: tx-sender })
    (ok true)
  )
)

;; Rate content
(define-public (rate-content
  (content-id uint)
  (rating uint)
  (review (string-ascii 500))
)
  (let
    (
      (content-data (unwrap! (map-get? educational-content content-id) ERR_NOT_FOUND))
      (existing-rating (map-get? content-ratings { content-id: content-id, rater: tx-sender }))
      (current-block-height stacks-block-height)
    )
    (asserts! (<= rating u5) ERR_INVALID_INPUT)
    (asserts! (> rating u0) ERR_INVALID_INPUT)
    (asserts! (is-none existing-rating) ERR_ALREADY_EXISTS)
    
    ;; Store rating
    (map-set content-ratings { content-id: content-id, rater: tx-sender }
      {
        rating: rating,
        review: review,
        date: current-block-height
      }
    )
    
    ;; Update content rating statistics
    (map-set educational-content content-id
      (merge content-data
        {
          rating-sum: (+ (get rating-sum content-data) rating),
          rating-count: (+ (get rating-count content-data) u1)
        }
      )
    )
    
    (print { event: "content-rated", content-id: content-id, rating: rating, rater: tx-sender })
    (ok true)
  )
)

;; Add moderator (owner only)
(define-public (add-moderator (new-moderator principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_OWNER_ONLY)
    (map-set moderators new-moderator true)
    (var-set moderator-count (+ (var-get moderator-count) u1))
    (print { event: "moderator-added", moderator: new-moderator })
    (ok true)
  )
)

;; Increment view count
(define-public (increment-view-count (content-id uint))
  (let
    (
      (content-data (unwrap! (map-get? educational-content content-id) ERR_NOT_FOUND))
    )
    (map-set educational-content content-id
      (merge content-data
        { view-count: (+ (get view-count content-data) u1) }
      )
    )
    (ok (+ (get view-count content-data) u1))
  )
)

;; Read-only Functions

;; Get content by ID
(define-read-only (get-content-by-id (content-id uint))
  (map-get? educational-content content-id)
)

;; Get content by season
(define-read-only (get-content-by-season (season (string-ascii 20)))
  (map-get? seasonal-content season)
)

;; Get content by species
(define-read-only (get-content-by-species (species-id uint))
  (map-get? content-by-species species-id)
)

;; Get content version
(define-read-only (get-content-version (content-id uint) (version uint))
  (map-get? content-versions { content-id: content-id, version: version })
)

;; Get user content statistics
(define-read-only (get-user-content-stats (user principal))
  (map-get? user-content-stats user)
)

;; Get content rating
(define-read-only (get-content-rating (content-id uint) (rater principal))
  (map-get? content-ratings { content-id: content-id, rater: rater })
)

;; Calculate average rating
(define-read-only (get-average-rating (content-id uint))
  (match (map-get? educational-content content-id)
    content-data
      (if (> (get rating-count content-data) u0)
        (some (/ (get rating-sum content-data) (get rating-count content-data)))
        none
      )
    none
  )
)

;; Get content statistics
(define-read-only (get-content-stats)
  {
    total-content: (var-get total-content-items),
    next-content-id: (var-get next-content-id),
    content-active: (var-get content-active),
    moderator-count: (var-get moderator-count)
  }
)

;; Check if user is moderator
(define-read-only (is-moderator (user principal))
  (default-to false (map-get? moderators user))
)

;; Get contract info
(define-read-only (get-contract-info)
  {
    name: "Educational Content Monitor",
    version: "1.0.0",
    owner: CONTRACT_OWNER,
    description: "Update plant information, seasonal descriptions, and coordinate botanical education materials"
  }
)

;; title: educational-content-monitor
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

