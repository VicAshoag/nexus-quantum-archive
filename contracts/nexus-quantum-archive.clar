;; radiant-compilation-unit

;; =========================================
;; Error Response Definitions
;; =========================================
(define-constant ERR-ENTRY-NOT-FOUND (err u301))
(define-constant ERR-DUPLICATE-ENTRY (err u302))
(define-constant ERR-INVALID-TITLE (err u303))
(define-constant ERR-INVALID-SIZE-PARAMS (err u304))
(define-constant ERR-ACCESS-DENIED (err u305))
(define-constant ERR-UNAUTHORIZED-RECIPIENT (err u306))
(define-constant ERR-ADMIN-ONLY (err u307))
(define-constant ERR-NO-ACCESS-GRANTED (err u308))

;; =========================================
;; Global Configuration and State Variables
;; =========================================
;; System administrator principal
(define-constant NEXUS-CONTROLLER tx-sender)

;; Global entry counter for unique identification
(define-data-var total-archive-entries uint u0)

;; =========================================
;; Data Structure Definitions
;; =========================================
;; Primary archive storage mapping
(define-map archive-registry
  { entry-id: uint }
  {
    title: (string-ascii 64),
    creator: principal,
    size-metric: uint,
    block-created: uint,
    description: (string-ascii 128),
    tag-list: (list 10 (string-ascii 32))
  }
)

;; Access control mapping for entry visibility
(define-map access-control-matrix
  { entry-id: uint, accessor: principal }
  { has-permission: bool }
)

;; =========================================
;; Internal Validation Functions
;; =========================================
;; Confirms entry existence in registry
(define-private (entry-exists? (entry-id uint))
  (is-some (map-get? archive-registry { entry-id: entry-id }))
)

;; Validates creator ownership of entry
(define-private (is-entry-creator? (entry-id uint) (creator principal))
  (match (map-get? archive-registry { entry-id: entry-id })
    entry-data (is-eq (get creator entry-data) creator)
    false
  )
)

;; Extracts size metric from entry data
(define-private (get-entry-size-metric (entry-id uint))
  (default-to u0 
    (get size-metric 
      (map-get? archive-registry { entry-id: entry-id })
    )
  )
)

;; Validates tag list structure and content
(define-private (validate-tag-collection? (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter is-valid-tag? tag-list)) (len tag-list))
  )
)

;; Validates individual tag requirements
(define-private (is-valid-tag? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Text field validation with length constraints
(define-private (validate-text-length (text (string-ascii 64)) (min-len uint) (max-len uint))
  (and 
    (>= (len text) min-len)
    (<= (len text) max-len)
  )
)

;; Increments entry counter and returns previous value
(define-private (increment-entry-counter)
  (let ((current-count (var-get total-archive-entries)))
    (var-set total-archive-entries (+ current-count u1))
    (ok current-count)
  )
)

;; =========================================
;; Public Interface Functions
;; =========================================
;; Creates new entry in quantum archive
(define-public (create-archive-entry (title (string-ascii 64)) (size-metric uint) (description (string-ascii 128)) (tag-list (list 10 (string-ascii 32))))
  (let
    (
      (next-entry-id (+ (var-get total-archive-entries) u1))
    )
    ;; Parameter validation checks
    (asserts! (and (> (len title) u0) (< (len title) u65)) ERR-INVALID-TITLE)
    (asserts! (and (> size-metric u0) (< size-metric u1000000000)) ERR-INVALID-SIZE-PARAMS)
    (asserts! (and (> (len description) u0) (< (len description) u129)) ERR-INVALID-TITLE)
    (asserts! (validate-tag-collection? tag-list) ERR-INVALID-TITLE)

    ;; Insert new entry into registry
    (map-insert archive-registry
      { entry-id: next-entry-id }
      {
        title: title,
        creator: tx-sender,
        size-metric: size-metric,
        block-created: block-height,
        description: description,
        tag-list: tag-list
      }
    )

    ;; Grant creator default access permissions
    (map-insert access-control-matrix
      { entry-id: next-entry-id, accessor: tx-sender }
      { has-permission: true }
    )

    ;; Update global counter
    (var-set total-archive-entries next-entry-id)
    (ok next-entry-id)
  )
)

;; Fetches description data for specified entry
(define-public (get-entry-description (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? archive-registry { entry-id: entry-id }) ERR-ENTRY-NOT-FOUND))
    )
    (ok (get description entry-data))
  )
)

;; Verifies access permissions for given accessor
(define-public (check-accessor-permissions (entry-id uint) (accessor principal))
  (let
    (
      (permission-data (map-get? access-control-matrix { entry-id: entry-id, accessor: accessor }))
    )
    (ok (is-some permission-data))
  )
)

;; Returns total count of tags for entry
(define-public (get-tag-count (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? archive-registry { entry-id: entry-id }) ERR-ENTRY-NOT-FOUND))
    )
    (ok (len (get tag-list entry-data)))
  )
)

;; Validates title format compliance
(define-public (validate-title-format (title (string-ascii 64)))
  (ok (and (> (len title) u0) (<= (len title) u64)))
)

;; Transfers entry ownership to new creator
(define-public (transfer-entry-ownership (entry-id uint) (new-creator principal))
  (let
    (
      (entry-data (unwrap! (map-get? archive-registry { entry-id: entry-id }) ERR-ENTRY-NOT-FOUND))
    )
    (asserts! (entry-exists? entry-id) ERR-ENTRY-NOT-FOUND)
    (asserts! (is-eq (get creator entry-data) tx-sender) ERR-ACCESS-DENIED)

    ;; Update creator field in registry
    (map-set archive-registry
      { entry-id: entry-id }
      (merge entry-data { creator: new-creator })
    )
    (ok true)
  )
)

;; Updates comprehensive entry metadata
(define-public (update-entry-metadata (entry-id uint) (new-title (string-ascii 64)) (new-size-metric uint) (new-description (string-ascii 128)) (new-tag-list (list 10 (string-ascii 32))))
  (let
    (
      (entry-data (unwrap! (map-get? archive-registry { entry-id: entry-id }) ERR-ENTRY-NOT-FOUND))
    )
    ;; Authorization and validation procedures
    (asserts! (entry-exists? entry-id) ERR-ENTRY-NOT-FOUND)
    (asserts! (is-eq (get creator entry-data) tx-sender) ERR-ACCESS-DENIED)
    (asserts! (and (> (len new-title) u0) (< (len new-title) u65)) ERR-INVALID-TITLE)
    (asserts! (and (> new-size-metric u0) (< new-size-metric u1000000000)) ERR-INVALID-SIZE-PARAMS)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERR-INVALID-TITLE)
    (asserts! (validate-tag-collection? new-tag-list) ERR-INVALID-TITLE)

    ;; Execute metadata updates
    (map-set archive-registry
      { entry-id: entry-id }
      (merge entry-data { 
        title: new-title, 
        size-metric: new-size-metric, 
        description: new-description, 
        tag-list: new-tag-list 
      })
    )
    (ok true)
  )
)

;; Permanently removes entry from archive
(define-public (delete-archive-entry (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? archive-registry { entry-id: entry-id }) ERR-ENTRY-NOT-FOUND))
    )
    (asserts! (entry-exists? entry-id) ERR-ENTRY-NOT-FOUND)
    (asserts! (is-eq (get creator entry-data) tx-sender) ERR-ACCESS-DENIED)

    ;; Execute permanent removal from registry
    (map-delete archive-registry { entry-id: entry-id })
    (ok true)
  )
)

