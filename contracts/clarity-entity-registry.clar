;; cryptographic-entity-store

;; ====================================
;; Core Data Structures and Storage
;; ====================================

;; System constants for operational control
(define-constant NETWORK-OVERSEER tx-sender)

;; Error handling constants
(define-constant ERR-INVALID-DATA (err u403))
(define-constant ERR-ACCESS-DENIED (err u401))
(define-constant ERR-FORBIDDEN-OPERATION (err u402))
(define-constant ERR-ENTITY-NOT-FOUND (err u404))
(define-constant ERR-DUPLICATE-ENTRY (err u409))

;; Global counter for tracking total registered entities
(define-data-var total-network-entities uint u0)

;; Primary repository for participant identity data
(define-map participant-data-registry
  { entity-id: uint }
  {
    display-handle: (string-ascii 50),
    owner-principal: principal,
    registration-block: uint,
    description-text: (string-ascii 160),
    interest-tags: (list 5 (string-ascii 30))
  }
)

;; Tracking system for participant engagement patterns
(define-map engagement-statistics-log
  { entity-id: uint }
  {
    last-interaction-block: uint,
    total-interactions: uint,
    recent-action-category: (string-ascii 50)
  }
)

;; Access control mechanism for data visibility
(define-map data-access-permissions
  { entity-id: uint, accessor-principal: principal }
  { access-granted: bool }
)

;; ====================================
;; Validation and Utility Functions
;; ====================================

;; Verifies existence of entity in registry
(define-private (entity-exists-check (entity-id uint))
  (is-some (map-get? participant-data-registry { entity-id: entity-id }))
)

;; Validates individual interest tag format requirements
(define-private (interest-tag-validator (tag (string-ascii 30)))
  (and
    (> (len tag) u0)
    (< (len tag) u31)
  )
)

;; Comprehensive validation for interest tag collections
(define-private (interest-collection-validator (tag-list (list 5 (string-ascii 30))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u5)
    (is-eq (len (filter interest-tag-validator tag-list)) (len tag-list))
  )
)

;; Authorization check for entity ownership verification
(define-private (ownership-verification (entity-id uint) (claiming-principal principal))
  (match (map-get? participant-data-registry { entity-id: entity-id })
    entity-record (is-eq (get owner-principal entity-record) claiming-principal)
    false
  )
)

;; Enhanced validation with additional integrity checks
(define-private (comprehensive-entity-validation (entity-id uint))
  (and
    (entity-exists-check entity-id)
    (< entity-id (+ (var-get total-network-entities) u1))
  )
)

;; ====================================
;; Primary Registration Functions
;; ====================================

;; Register new participant with complete profile information
(define-public (register-network-participant
    (handle (string-ascii 50)) 
    (description (string-ascii 160)) 
    (tags (list 5 (string-ascii 30))))
  (let
    (
      (next-entity-id (+ (var-get total-network-entities) u1))
    )
    ;; Input validation sequence
    (asserts! (and (> (len handle) u0) (< (len handle) u51)) ERR-INVALID-DATA)
    (asserts! (and (> (len description) u0) (< (len description) u161)) ERR-INVALID-DATA)
    (asserts! (interest-collection-validator tags) ERR-INVALID-DATA)

    ;; Create participant record in registry
    (map-insert participant-data-registry
      { entity-id: next-entity-id }
      {
        display-handle: handle,
        owner-principal: tx-sender,
        registration-block: block-height,
        description-text: description,
        interest-tags: tags
      }
    )

    ;; Establish default access permissions
    (map-insert data-access-permissions
      { entity-id: next-entity-id, accessor-principal: tx-sender }
      { access-granted: true }
    )

    ;; Update global entity counter
    (var-set total-network-entities next-entity-id)
    (ok next-entity-id)
  )
)

;; Alternative registration pathway for network participation
(define-public (initiate-participant-enrollment 
    (handle (string-ascii 50)) 
    (bio-content (string-ascii 160)) 
    (preference-markers (list 5 (string-ascii 30))))
  (let
    (
      (assigned-identifier (+ (var-get total-network-entities) u1))
    )
    ;; Validation protocol execution
    (asserts! (and (> (len handle) u0) (< (len handle) u51)) ERR-INVALID-DATA)
    (asserts! (and (> (len bio-content) u0) (< (len bio-content) u161)) ERR-INVALID-DATA)
    (asserts! (interest-collection-validator preference-markers) ERR-INVALID-DATA)

    ;; Insert participant data into registry
    (map-insert participant-data-registry
      { entity-id: assigned-identifier }
      {
        display-handle: handle,
        owner-principal: tx-sender,
        registration-block: block-height,
        description-text: bio-content,
        interest-tags: preference-markers
      }
    )

    ;; Configure initial access controls
    (map-insert data-access-permissions
      { entity-id: assigned-identifier, accessor-principal: tx-sender }
      { access-granted: true }
    )

    ;; Increment network population counter
    (var-set total-network-entities assigned-identifier)
    (ok assigned-identifier)
  )
)

;; ====================================
;; Participant Data Management
;; ====================================

;; Modify participant display identifier
(define-public (update-display-identifier (entity-id uint) (updated-handle (string-ascii 50)))
  (let
    (
      (current-record (unwrap! (map-get? participant-data-registry { entity-id: entity-id }) ERR-ENTITY-NOT-FOUND))
    )
    ;; Security validation checks
    (asserts! (entity-exists-check entity-id) ERR-ENTITY-NOT-FOUND)
    (asserts! (is-eq (get owner-principal current-record) tx-sender) ERR-ACCESS-DENIED)

    ;; Execute handle update operation
    (map-set participant-data-registry
      { entity-id: entity-id }
      (merge current-record { display-handle: updated-handle })
    )
    (ok true)
  )
)

;; Update participant interest tag collection
(define-public (modify-interest-preferences (entity-id uint) (new-tags (list 5 (string-ascii 30))))
  (let
    (
      (existing-record (unwrap! (map-get? participant-data-registry { entity-id: entity-id }) ERR-ENTITY-NOT-FOUND))
    )
    ;; Authorization and validation sequence
    (asserts! (entity-exists-check entity-id) ERR-ENTITY-NOT-FOUND)
    (asserts! (is-eq (get owner-principal existing-record) tx-sender) ERR-ACCESS-DENIED)
    (asserts! (interest-collection-validator new-tags) ERR-INVALID-DATA)

    ;; Apply interest tag modifications
    (map-set participant-data-registry
      { entity-id: entity-id }
      (merge existing-record { interest-tags: new-tags })
    )
    (ok true)
  )
)

;; Comprehensive participant profile update mechanism
(define-public (execute-full-profile-update (entity-id uint) (updated-handle (string-ascii 50)) 
                                         (updated-description (string-ascii 160)) (updated-tags (list 5 (string-ascii 30))))
  (let
    (
      (target-record (unwrap! (map-get? participant-data-registry { entity-id: entity-id }) ERR-ENTITY-NOT-FOUND))
    )
    ;; Complete validation protocol
    (asserts! (entity-exists-check entity-id) ERR-ENTITY-NOT-FOUND)
    (asserts! (is-eq (get owner-principal target-record) tx-sender) ERR-ACCESS-DENIED)
    (asserts! (> (len updated-handle) u0) ERR-INVALID-DATA)
    (asserts! (< (len updated-handle) u51) ERR-INVALID-DATA)
    (asserts! (interest-collection-validator updated-tags) ERR-INVALID-DATA)

    ;; Execute comprehensive profile modifications
    (map-set participant-data-registry
      { entity-id: entity-id }
      (merge target-record { 
        display-handle: updated-handle, 
        description-text: updated-description, 
        interest-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; ====================================
;; Activity Tracking and Analytics
;; ====================================

;; Log participant interaction for analytics purposes
(define-public (track-participant-interaction (entity-id uint))
  (let
    (
      (current-stats (default-to 
        { last-interaction-block: u0, total-interactions: u0, recent-action-category: "None" }
        (map-get? engagement-statistics-log { entity-id: entity-id })))
    )
    (asserts! (entity-exists-check entity-id) ERR-ENTITY-NOT-FOUND)
    (map-set engagement-statistics-log
      { entity-id: entity-id }
      {
        last-interaction-block: block-height,
        total-interactions: (+ (get total-interactions current-stats) u1),
        recent-action-category: "visit"
      }
    )
    (ok true)
  )
)

;; Record detailed participant activity with categorization
(define-public (register-categorized-activity (entity-id uint) (action-type (string-ascii 30)))
  (let
    (
      (existing-metrics (default-to 
        { last-interaction-block: u0, total-interactions: u0, recent-action-category: "None" }
        (map-get? engagement-statistics-log { entity-id: entity-id })))
    )
    (asserts! (entity-exists-check entity-id) ERR-ENTITY-NOT-FOUND)
    (asserts! (> (len action-type) u0) ERR-INVALID-DATA)

    ;; Update engagement metrics with category information
    (map-set engagement-statistics-log
      { entity-id: entity-id }
      {
        last-interaction-block: block-height,
        total-interactions: (+ (get total-interactions existing-metrics) u1),
        recent-action-category: action-type
      }
    )
    (ok true)
  )
)

;; ====================================
;; Advanced Operations and Utilities
;; ====================================

;; Streamlined interest preference update mechanism
(define-public (quick-preference-modification (entity-id uint) (preference-set (list 5 (string-ascii 30))))
  (begin
    (asserts! (entity-exists-check entity-id) ERR-ENTITY-NOT-FOUND)
    (asserts! (interest-collection-validator preference-set) ERR-INVALID-DATA)
    (map-set participant-data-registry
      { entity-id: entity-id }
      (merge (unwrap! (map-get? participant-data-registry { entity-id: entity-id }) ERR-ENTITY-NOT-FOUND) 
             { interest-tags: preference-set })
    )
    (ok "Interest preferences successfully modified")
  )
)

;; Identity verification for ownership validation
(define-public (validate-entity-ownership (entity-id uint) (verification-principal principal))
  (let
    (
      (entity-record (unwrap! (map-get? participant-data-registry { entity-id: entity-id }) ERR-ENTITY-NOT-FOUND))
    )
    (ok (is-eq verification-principal (get owner-principal entity-record)))
  )
)

;; Access control validation for profile data
(define-public (verify-profile-access (entity-id uint) (requesting-principal principal))
  (let
    (
      (profile-data (unwrap! (map-get? participant-data-registry { entity-id: entity-id }) ERR-ENTITY-NOT-FOUND))
    )
    ;; Validate access permissions for requesting principal
    (asserts! (is-eq (get owner-principal profile-data) requesting-principal) ERR-ACCESS-DENIED)
    (ok true)
  )
)

