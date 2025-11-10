;; Urban Agriculture Manager Smart Contract
;; Community garden coordination platform

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-plot-occupied (err u105))

;; Plot status
(define-constant status-available u1)
(define-constant status-occupied u2)
(define-constant status-maintenance u3)

;; Crop categories
(define-constant crop-vegetables u1)
(define-constant crop-fruits u2)
(define-constant crop-herbs u3)
(define-constant crop-flowers u4)

;; Data Variables
(define-data-var garden-count uint u0)
(define-data-var member-count uint u0)
(define-data-var plot-count uint u0)
(define-data-var harvest-count uint u0)
(define-data-var knowledge-count uint u0)
(define-data-var event-count uint u0)

;; Data Maps

;; Gardens registry
(define-map gardens
  { garden-id: uint }
  {
    coordinator: principal,
    name: (string-ascii 100),
    location: (string-ascii 200),
    total-plots: uint,
    available-plots: uint,
    established-date: uint,
    is-active: bool
  }
)

(define-map garden-lookup
  { coordinator: principal }
  { garden-id: uint }
)

;; Members
(define-map members
  { member-id: uint }
  {
    wallet: principal,
    name: (string-ascii 100),
    garden-id: uint,
    experience-level: uint,
    total-harvests: uint,
    joined-at: uint
  }
)

(define-map member-lookup
  { wallet: principal }
  { member-id: uint }
)

;; Plots
(define-map plots
  { plot-id: uint }
  {
    garden-id: uint,
    plot-number: uint,
    assigned-member: (optional uint),
    size-sqft: uint,
    status: uint,
    assigned-at: (optional uint)
  }
)

(define-map garden-plots
  { garden-id: uint, index: uint }
  { plot-id: uint }
)

(define-map garden-plot-count
  { garden-id: uint }
  { count: uint }
)

;; Harvests
(define-map harvests
  { harvest-id: uint }
  {
    plot-id: uint,
    member-id: uint,
    crop-type: uint,
    crop-name: (string-ascii 100),
    quantity-lbs: uint,
    harvest-date: uint,
    shared-with-community: bool
  }
)

;; Knowledge posts
(define-map knowledge-posts
  { post-id: uint }
  {
    author: principal,
    title: (string-ascii 200),
    content: (string-ascii 1000),
    category: (string-ascii 50),
    posted-at: uint,
    helpful-votes: uint
  }
)

;; Events
(define-map events
  { event-id: uint }
  {
    garden-id: uint,
    event-type: (string-ascii 100),
    description: (string-ascii 300),
    event-date: uint,
    organizer: principal,
    max-participants: uint,
    registered-participants: uint,
    created-at: uint
  }
)

;; Private Functions

(define-private (is-plot-available (plot-status uint))
  (is-eq plot-status status-available)
)

;; Public Functions

;; Register garden
(define-public (register-garden
    (name (string-ascii 100))
    (location (string-ascii 200))
    (total-plots uint))
  (let
    (
      (new-garden-id (+ (var-get garden-count) u1))
    )
    (asserts! (is-none (map-get? garden-lookup { coordinator: tx-sender })) err-already-exists)
    (asserts! (> (len name) u0) err-invalid-input)
    (asserts! (> total-plots u0) err-invalid-input)
    (map-set gardens
      { garden-id: new-garden-id }
      {
        coordinator: tx-sender,
        name: name,
        location: location,
        total-plots: total-plots,
        available-plots: total-plots,
        established-date: burn-block-height,
        is-active: true
      }
    )
    (map-set garden-lookup
      { coordinator: tx-sender }
      { garden-id: new-garden-id }
    )
    (var-set garden-count new-garden-id)
    (ok new-garden-id)
  )
)

;; Register member
(define-public (register-member
    (name (string-ascii 100))
    (garden-id uint)
    (experience-level uint))
  (let
    (
      (garden (unwrap! (map-get? gardens { garden-id: garden-id }) err-not-found))
      (new-member-id (+ (var-get member-count) u1))
    )
    (asserts! (is-none (map-get? member-lookup { wallet: tx-sender })) err-already-exists)
    (asserts! (> (len name) u0) err-invalid-input)
    (map-set members
      { member-id: new-member-id }
      {
        wallet: tx-sender,
        name: name,
        garden-id: garden-id,
        experience-level: experience-level,
        total-harvests: u0,
        joined-at: burn-block-height
      }
    )
    (map-set member-lookup
      { wallet: tx-sender }
      { member-id: new-member-id }
    )
    (var-set member-count new-member-id)
    (ok new-member-id)
  )
)

;; Allocate plot
(define-public (allocate-plot
    (garden-id uint)
    (plot-number uint)
    (size-sqft uint)
    (member-id uint))
  (let
    (
      (garden (unwrap! (map-get? gardens { garden-id: garden-id }) err-not-found))
      (member (unwrap! (map-get? members { member-id: member-id }) err-not-found))
      (new-plot-id (+ (var-get plot-count) u1))
      (plot-index (default-to { count: u0 } (map-get? garden-plot-count { garden-id: garden-id })))
    )
    (asserts! (is-eq (get coordinator garden) tx-sender) err-unauthorized)
    (asserts! (> (get available-plots garden) u0) err-invalid-input)
    (map-set plots
      { plot-id: new-plot-id }
      {
        garden-id: garden-id,
        plot-number: plot-number,
        assigned-member: (some member-id),
        size-sqft: size-sqft,
        status: status-occupied,
        assigned-at: (some burn-block-height)
      }
    )
    (map-set garden-plots
      { garden-id: garden-id, index: (get count plot-index) }
      { plot-id: new-plot-id }
    )
    (map-set garden-plot-count
      { garden-id: garden-id }
      { count: (+ (get count plot-index) u1) }
    )
    (map-set gardens
      { garden-id: garden-id }
      (merge garden { available-plots: (- (get available-plots garden) u1) })
    )
    (var-set plot-count new-plot-id)
    (ok new-plot-id)
  )
)

;; Record harvest
(define-public (record-harvest
    (plot-id uint)
    (crop-type uint)
    (crop-name (string-ascii 100))
    (quantity-lbs uint)
    (shared-with-community bool))
  (let
    (
      (plot (unwrap! (map-get? plots { plot-id: plot-id }) err-not-found))
      (member-data (unwrap! (map-get? member-lookup { wallet: tx-sender }) err-not-found))
      (member (unwrap! (map-get? members { member-id: (get member-id member-data) }) err-not-found))
      (new-harvest-id (+ (var-get harvest-count) u1))
    )
    (asserts! (is-eq (get assigned-member plot) (some (get member-id member-data))) err-unauthorized)
    (asserts! (<= crop-type crop-flowers) err-invalid-input)
    (map-set harvests
      { harvest-id: new-harvest-id }
      {
        plot-id: plot-id,
        member-id: (get member-id member-data),
        crop-type: crop-type,
        crop-name: crop-name,
        quantity-lbs: quantity-lbs,
        harvest-date: burn-block-height,
        shared-with-community: shared-with-community
      }
    )
    (map-set members
      { member-id: (get member-id member-data) }
      (merge member { total-harvests: (+ (get total-harvests member) u1) })
    )
    (var-set harvest-count new-harvest-id)
    (ok new-harvest-id)
  )
)

;; Share knowledge
(define-public (share-knowledge
    (title (string-ascii 200))
    (content (string-ascii 1000))
    (category (string-ascii 50)))
  (let
    (
      (new-post-id (+ (var-get knowledge-count) u1))
    )
    (asserts! (> (len title) u0) err-invalid-input)
    (asserts! (> (len content) u0) err-invalid-input)
    (map-set knowledge-posts
      { post-id: new-post-id }
      {
        author: tx-sender,
        title: title,
        content: content,
        category: category,
        posted-at: burn-block-height,
        helpful-votes: u0
      }
    )
    (var-set knowledge-count new-post-id)
    (ok new-post-id)
  )
)

;; Schedule event
(define-public (schedule-event
    (garden-id uint)
    (event-type (string-ascii 100))
    (description (string-ascii 300))
    (event-date uint)
    (max-participants uint))
  (let
    (
      (garden (unwrap! (map-get? gardens { garden-id: garden-id }) err-not-found))
      (new-event-id (+ (var-get event-count) u1))
    )
    (asserts! (is-eq (get coordinator garden) tx-sender) err-unauthorized)
    (map-set events
      { event-id: new-event-id }
      {
        garden-id: garden-id,
        event-type: event-type,
        description: description,
        event-date: event-date,
        organizer: tx-sender,
        max-participants: max-participants,
        registered-participants: u0,
        created-at: burn-block-height
      }
    )
    (var-set event-count new-event-id)
    (ok new-event-id)
  )
)

;; Update plot status
(define-public (update-plot-status (plot-id uint) (new-status uint))
  (let
    (
      (plot (unwrap! (map-get? plots { plot-id: plot-id }) err-not-found))
      (garden (unwrap! (map-get? gardens { garden-id: (get garden-id plot) }) err-not-found))
    )
    (asserts! (is-eq (get coordinator garden) tx-sender) err-unauthorized)
    (asserts! (<= new-status status-maintenance) err-invalid-input)
    (map-set plots
      { plot-id: plot-id }
      (merge plot { status: new-status })
    )
    (ok true)
  )
)

;; Vote helpful on knowledge post
(define-public (vote-helpful (post-id uint))
  (let
    (
      (post (unwrap! (map-get? knowledge-posts { post-id: post-id }) err-not-found))
    )
    (map-set knowledge-posts
      { post-id: post-id }
      (merge post { helpful-votes: (+ (get helpful-votes post) u1) })
    )
    (ok true)
  )
)

;; Read-only Functions

(define-read-only (get-garden-info (garden-id uint))
  (map-get? gardens { garden-id: garden-id })
)

(define-read-only (get-member-info (member-id uint))
  (map-get? members { member-id: member-id })
)

(define-read-only (get-plot-info (plot-id uint))
  (map-get? plots { plot-id: plot-id })
)

(define-read-only (get-harvest-info (harvest-id uint))
  (map-get? harvests { harvest-id: harvest-id })
)

(define-read-only (get-knowledge-post (post-id uint))
  (map-get? knowledge-posts { post-id: post-id })
)

(define-read-only (get-event-info (event-id uint))
  (map-get? events { event-id: event-id })
)

(define-read-only (get-garden-count)
  (var-get garden-count)
)

(define-read-only (get-member-count)
  (var-get member-count)
)

(define-read-only (get-garden-by-coordinator (coordinator principal))
  (map-get? garden-lookup { coordinator: coordinator })
)

(define-read-only (get-member-by-wallet (wallet principal))
  (map-get? member-lookup { wallet: wallet })
)
