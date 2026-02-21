;; title: architecture_blueprint_management
;; version: 1.0.0
;; summary: Smart contract for Architecture Blueprint Management

(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-INVALID-STATUS (err u422))
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var blueprint-counter uint u0)
(define-data-var contract-initialized bool false)

(define-map blueprints
  { blueprint-id: uint }
  {
    owner: principal,
    name: (string-ascii 256),
    description: (string-utf8 1024),
    status: (string-ascii 32),
    version: uint,
    created-at: uint,
    updated-at: uint,
    ipfs-hash: (string-ascii 256),
    complexity-level: (string-ascii 32)
  }
)

(define-map blueprint-revisions
  { blueprint-id: uint, revision-number: uint }
  {
    ipfs-hash: (string-ascii 256),
    changes: (string-utf8 512),
    created-by: principal,
    created-at: uint,
    approved: bool
  }
)

(define-map blueprint-access
  { blueprint-id: uint, collaborator: principal }
  {
    permission-level: (string-ascii 32),
    granted-at: uint,
    granted-by: principal
  }
)

(define-map blueprint-reviews
  { blueprint-id: uint, reviewer: principal }
  {
    status: (string-ascii 32),
    comments: (string-utf8 512),
    rating: uint,
    reviewed-at: uint
  }
)

(define-read-only (get-blueprint (blueprint-id uint))
  (map-get? blueprints { blueprint-id: blueprint-id })
)

(define-read-only (get-blueprint-revision (blueprint-id uint) (revision-number uint))
  (map-get? blueprint-revisions { blueprint-id: blueprint-id, revision-number: revision-number })
)

(define-read-only (get-blueprint-access (blueprint-id uint) (collaborator principal))
  (map-get? blueprint-access { blueprint-id: blueprint-id, collaborator: collaborator })
)

(define-read-only (get-blueprint-review (blueprint-id uint) (reviewer principal))
  (map-get? blueprint-reviews { blueprint-id: blueprint-id, reviewer: reviewer })
)

(define-read-only (get-next-blueprint-id)
  (+ (var-get blueprint-counter) u1)
)

(define-public (create-blueprint (name (string-ascii 256)) (description (string-utf8 1024)) (ipfs-hash (string-ascii 256)) (complexity-level (string-ascii 32)))
  (let
    (
      (new-id (+ (var-get blueprint-counter) u1))
      (current-height burn-block-height)
    )
    (if (and
          (> (len name) u0)
          (> (len ipfs-hash) u0)
        )
      (begin
        (map-set blueprints
          { blueprint-id: new-id }
          {
            owner: tx-sender,
            name: name,
            description: description,
            status: "draft",
            version: u1,
            created-at: current-height,
            updated-at: current-height,
            ipfs-hash: ipfs-hash,
            complexity-level: complexity-level
          }
        )
        (var-set blueprint-counter new-id)
        (ok new-id)
      )
      ERR-INVALID-INPUT
    )
  )
)

(define-public (update-blueprint (blueprint-id uint) (name (string-ascii 256)) (description (string-utf8 1024)) (ipfs-hash (string-ascii 256)))
  (let
    (
      (existing-blueprint (map-get? blueprints { blueprint-id: blueprint-id }))
      (current-height burn-block-height)
    )
    (match existing-blueprint
      blueprint
      (if (is-eq (get owner blueprint) tx-sender)
        (begin
          (map-set blueprints
            { blueprint-id: blueprint-id }
            (merge blueprint {
              name: name,
              description: description,
              ipfs-hash: ipfs-hash,
              updated-at: current-height,
              version: (+ (get version blueprint) u1)
            })
          )
          (ok blueprint-id)
        )
        ERR-UNAUTHORIZED
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (create-blueprint-revision (blueprint-id uint) (changes (string-utf8 512)) (ipfs-hash (string-ascii 256)))
  (let
    (
      (existing-blueprint (map-get? blueprints { blueprint-id: blueprint-id }))
      (current-height burn-block-height)
      (revision-num (+ (get version (default-to { version: u0 } existing-blueprint)) u1))
    )
    (match existing-blueprint
      blueprint
      (if (is-eq (get owner blueprint) tx-sender)
        (begin
          (map-set blueprint-revisions
            { blueprint-id: blueprint-id, revision-number: revision-num }
            {
              ipfs-hash: ipfs-hash,
              changes: changes,
              created-by: tx-sender,
              created-at: current-height,
              approved: false
            }
          )
          (ok revision-num)
        )
        ERR-UNAUTHORIZED
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (grant-blueprint-access (blueprint-id uint) (collaborator principal) (permission-level (string-ascii 32)))
  (let
    (
      (existing-blueprint (map-get? blueprints { blueprint-id: blueprint-id }))
      (current-height burn-block-height)
    )
    (match existing-blueprint
      blueprint
      (if (is-eq (get owner blueprint) tx-sender)
        (begin
          (map-set blueprint-access
            { blueprint-id: blueprint-id, collaborator: collaborator }
            {
              permission-level: permission-level,
              granted-at: current-height,
              granted-by: tx-sender
            }
          )
          (ok true)
        )
        ERR-UNAUTHORIZED
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (submit-blueprint-review (blueprint-id uint) (status (string-ascii 32)) (comments (string-utf8 512)) (rating uint))
  (let
    (
      (existing-blueprint (map-get? blueprints { blueprint-id: blueprint-id }))
      (current-height burn-block-height)
    )
    (if (and
          (> rating u0)
          (<= rating u5)
        )
      (match existing-blueprint
        blueprint
        (begin
          (map-set blueprint-reviews
            { blueprint-id: blueprint-id, reviewer: tx-sender }
            {
              status: status,
              comments: comments,
              rating: rating,
              reviewed-at: current-height
            }
          )
          (ok true)
        )
        ERR-NOT-FOUND
      )
      ERR-INVALID-INPUT
    )
  )
)

(define-public (update-blueprint-status (blueprint-id uint) (new-status (string-ascii 32)))
  (let
    (
      (existing-blueprint (map-get? blueprints { blueprint-id: blueprint-id }))
      (current-height burn-block-height)
    )
    (match existing-blueprint
      blueprint
      (if (is-eq (get owner blueprint) tx-sender)
        (begin
          (map-set blueprints
            { blueprint-id: blueprint-id }
            (merge blueprint {
              status: new-status,
              updated-at: current-height
            })
          )
          (ok blueprint-id)
        )
        ERR-UNAUTHORIZED
      )
      ERR-NOT-FOUND
    )
  )
)
