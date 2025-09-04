;; onchain-community-registry
;; Built for scalable community engagement tracking and permission management

;; ====================================
;; Administrative Access Control
;; ====================================

;; System administrator with elevated privileges
(define-constant NEXUS-ADMIN tx-sender)

;; ====================================
;; Error Response Definitions
;; ====================================

;; Invalid data format or structure detected
(define-constant ERR-MALFORMED-DATA (err u503))

;; Insufficient privileges for requested operation
(define-constant ERR-ACCESS-VIOLATION (err u504))

;; Resource access restricted or forbidden
(define-constant ERR-FORBIDDEN-ACCESS (err u500))

;; Requested entity does not exist in registry
(define-constant ERR-ENTITY-MISSING (err u501))

;; Duplicate entity creation attempted
(define-constant ERR-DUPLICATE-ENTRY (err u502))

;; ====================================
;; Global State Variables
;; ====================================

;; Registry counter for total persona entries
(define-data-var total-registered-personas uint u0)

;; ====================================
;; Primary Data Structures
;; ====================================

;; Core persona information repository
(define-map persona-registry-vault
  { persona-id: uint }
  {
    display-handle: (string-ascii 50),
    owner-principal: principal,
    genesis-block: uint,
    description-text: (string-ascii 160),
    interest-tags: (list 5 (string-ascii 30))
  }
)

;; Access control matrix for persona visibility
(define-map access-control-matrix
  { persona-id: uint, requesting-principal: principal }
  { access-authorized: bool }
)

;; Engagement analytics tracking system
(define-map persona-analytics-tracker
  { persona-id: uint }
  {
    last-interaction-block: uint,
    total-interactions: uint,
    recent-action-type: (string-ascii 50)
  }
)

;; ====================================
;; Validation Helper Functions
;; ====================================

;; Verify persona exists in registry system
(define-private (persona-exists-check? (persona-id uint))
  (is-some (map-get? persona-registry-vault { persona-id: persona-id }))
)

;; Validate individual interest tag structure
(define-private (interest-tag-validator (tag (string-ascii 30)))
  (and
    (> (len tag) u0)
    (< (len tag) u31)
  )
)

;; Comprehensive interest tags collection validation
(define-private (interest-collection-validator (tags (list 5 (string-ascii 30))))
  (and
    (> (len tags) u0)
    (<= (len tags) u5)
    (is-eq (len (filter interest-tag-validator tags)) (len tags))
  )
)

;; Authority verification for persona ownership
(define-private (ownership-authority-check (persona-id uint) (principal-address principal))
  (match (map-get? persona-registry-vault { persona-id: persona-id })
    persona-record (is-eq (get owner-principal persona-record) principal-address)
    false
  )
)

;; Extended validation for system integrity
(define-private (comprehensive-persona-validation (persona-id uint))
  (and
    (persona-exists-check? persona-id)
    (< persona-id (+ (var-get total-registered-personas) u1))
  )
)

;; ====================================
;; Core Registry Operations
;; ====================================

;; Initialize new persona with complete profile data
(define-public (register-new-persona
    (handle (string-ascii 50)) 
    (description (string-ascii 160)) 
    (interests (list 5 (string-ascii 30))))
  (let
    (
      (next-persona-id (+ (var-get total-registered-personas) u1))
    )
    ;; Input data integrity verification
    (asserts! (and (> (len handle) u0) (< (len handle) u51)) ERR-MALFORMED-DATA)
    (asserts! (and (> (len description) u0) (< (len description) u161)) ERR-MALFORMED-DATA)
    (asserts! (interest-collection-validator interests) ERR-MALFORMED-DATA)

    ;; Create persona entry in registry vault
    (map-insert persona-registry-vault
      { persona-id: next-persona-id }
      {
        display-handle: handle,
        owner-principal: tx-sender,
        genesis-block: block-height,
        description-text: description,
        interest-tags: interests
      }
    )

    ;; Initialize self-access permissions
    (map-insert access-control-matrix
      { persona-id: next-persona-id, requesting-principal: tx-sender }
      { access-authorized: true }
    )

    ;; Update global persona counter
    (var-set total-registered-personas next-persona-id)
    (ok next-persona-id)
  )
)

;; Comprehensive persona profile modification
(define-public (modify-complete-persona (persona-id uint) (updated-handle (string-ascii 50)) 
                                      (updated-description (string-ascii 160)) (updated-interests (list 5 (string-ascii 30))))
  (let
    (
      (current-persona (unwrap! (map-get? persona-registry-vault { persona-id: persona-id }) ERR-ENTITY-MISSING))
    )
    ;; Security and data validation checks
    (asserts! (persona-exists-check? persona-id) ERR-ENTITY-MISSING)
    (asserts! (is-eq (get owner-principal current-persona) tx-sender) ERR-ACCESS-VIOLATION)
    (asserts! (> (len updated-handle) u0) ERR-MALFORMED-DATA)
    (asserts! (< (len updated-handle) u51) ERR-MALFORMED-DATA)
    (asserts! (interest-collection-validator updated-interests) ERR-MALFORMED-DATA)

    ;; Execute complete profile update
    (map-set persona-registry-vault
      { persona-id: persona-id }
      (merge current-persona { 
        display-handle: updated-handle, 
        description-text: updated-description, 
        interest-tags: updated-interests 
      })
    )
    (ok true)
  )
)

;; Interest tags modification system
(define-public (update-interest-preferences (persona-id uint) (new-interests (list 5 (string-ascii 30))))
  (let
    (
      (persona-record (unwrap! (map-get? persona-registry-vault { persona-id: persona-id }) ERR-ENTITY-MISSING))
    )
    ;; Authorization and validation procedures
    (asserts! (persona-exists-check? persona-id) ERR-ENTITY-MISSING)
    (asserts! (is-eq (get owner-principal persona-record) tx-sender) ERR-ACCESS-VIOLATION)
    (asserts! (interest-collection-validator new-interests) ERR-MALFORMED-DATA)

    ;; Apply interest tags update
    (map-set persona-registry-vault
      { persona-id: persona-id }
      (merge persona-record { interest-tags: new-interests })
    )
    (ok true)
  )
)

;; Handle modification functionality
(define-public (revise-display-handle (persona-id uint) (revised-handle (string-ascii 50)))
  (let
    (
      (persona-record (unwrap! (map-get? persona-registry-vault { persona-id: persona-id }) ERR-ENTITY-MISSING))
    )
    ;; Access control verification
    (asserts! (persona-exists-check? persona-id) ERR-ENTITY-MISSING)
    (asserts! (is-eq (get owner-principal persona-record) tx-sender) ERR-ACCESS-VIOLATION)

    ;; Execute handle update
    (map-set persona-registry-vault
      { persona-id: persona-id }
      (merge persona-record { display-handle: revised-handle })
    )
    (ok true)
  )
)

;; ====================================
;; Analytics and Engagement Systems
;; ====================================

;; Record persona interaction events
(define-public (track-persona-interaction (persona-id uint))
  (let
    (
      (current-analytics (default-to 
        { last-interaction-block: u0, total-interactions: u0, recent-action-type: "None" }
        (map-get? persona-analytics-tracker { persona-id: persona-id })))
    )
    (asserts! (persona-exists-check? persona-id) ERR-ENTITY-MISSING)
    (map-set persona-analytics-tracker
      { persona-id: persona-id }
      {
        last-interaction-block: block-height,
        total-interactions: (+ (get total-interactions current-analytics) u1),
        recent-action-type: "visit"
      }
    )
    (ok true)
  )
)

;; Advanced activity logging with categorization
(define-public (log-categorized-activity (persona-id uint) (activity-type (string-ascii 30)))
  (let
    (
      (existing-analytics (default-to 
        { last-interaction-block: u0, total-interactions: u0, recent-action-type: "None" }
        (map-get? persona-analytics-tracker { persona-id: persona-id })))
    )
    (asserts! (persona-exists-check? persona-id) ERR-ENTITY-MISSING)
    (asserts! (> (len activity-type) u0) ERR-MALFORMED-DATA)

    ;; Update analytics with detailed categorization
    (map-set persona-analytics-tracker
      { persona-id: persona-id }
      {
        last-interaction-block: block-height,
        total-interactions: (+ (get total-interactions existing-analytics) u1),
        recent-action-type: activity-type
      }
    )
    (ok true)
  )
)

;; ====================================
;; Advanced Registry Functions
;; ====================================

;; Community registration with validation
(define-public (join-nexus-community 
    (username (string-ascii 50)) 
    (bio (string-ascii 160)) 
    (preferences (list 5 (string-ascii 30))))
  (let
    (
      (assigned-id (+ (var-get total-registered-personas) u1))
    )
    ;; Data integrity validation procedures
    (asserts! (and (> (len username) u0) (< (len username) u51)) ERR-MALFORMED-DATA)
    (asserts! (and (> (len bio) u0) (< (len bio) u161)) ERR-MALFORMED-DATA)
    (asserts! (interest-collection-validator preferences) ERR-MALFORMED-DATA)

    ;; Register persona in community registry
    (map-insert persona-registry-vault
      { persona-id: assigned-id }
      {
        display-handle: username,
        owner-principal: tx-sender,
        genesis-block: block-height,
        description-text: bio,
        interest-tags: preferences
      }
    )

    ;; Configure default access permissions
    (map-insert access-control-matrix
      { persona-id: assigned-id, requesting-principal: tx-sender }
      { access-authorized: true }
    )

    ;; Increment community registry counter
    (var-set total-registered-personas assigned-id)
    (ok assigned-id)
  )
)

;; Optimized interest preferences update
(define-public (quick-preference-update (persona-id uint) (updated-preferences (list 5 (string-ascii 30))))
  (begin
    (asserts! (persona-exists-check? persona-id) ERR-ENTITY-MISSING)
    (asserts! (interest-collection-validator updated-preferences) ERR-MALFORMED-DATA)
    (map-set persona-registry-vault
      { persona-id: persona-id }
      (merge (unwrap! (map-get? persona-registry-vault { persona-id: persona-id }) ERR-ENTITY-MISSING) 
             { interest-tags: updated-preferences })
    )
    (ok "Interest preferences successfully updated")
  )
)

;; Access control verification system
(define-public (verify-access-permissions (persona-id uint) (principal-address principal))
  (let
    (
      (persona-record (unwrap! (map-get? persona-registry-vault { persona-id: persona-id }) ERR-ENTITY-MISSING))
    )
    ;; Validate principal has access to persona
    (asserts! (is-eq (get owner-principal persona-record) principal-address) ERR-ACCESS-VIOLATION)
    (ok true)
  )
)

;; Ownership verification protocol
(define-public (confirm-persona-ownership (persona-id uint) (claimant-principal principal))
  (let
    (
      (persona-record (unwrap! (map-get? persona-registry-vault { persona-id: persona-id }) ERR-ENTITY-MISSING))
    )
    (ok (is-eq claimant-principal (get owner-principal persona-record)))
  )
)

;; Establish new persona identity in registry
(define-public (establish-digital-identity
    (identity-handle (string-ascii 50)) 
    (profile-description (string-ascii 160)) 
    (tag-collection (list 5 (string-ascii 30))))
  (let
    (
      (new-identity-id (+ (var-get total-registered-personas) u1))
    )
    ;; Comprehensive data validation sequence
    (asserts! (and (> (len identity-handle) u0) (< (len identity-handle) u51)) ERR-MALFORMED-DATA)
    (asserts! (and (> (len profile-description) u0) (< (len profile-description) u161)) ERR-MALFORMED-DATA)
    (asserts! (interest-collection-validator tag-collection) ERR-MALFORMED-DATA)

    ;; Create identity record in registry
    (map-insert persona-registry-vault
      { persona-id: new-identity-id }
      {
        display-handle: identity-handle,
        owner-principal: tx-sender,
        genesis-block: block-height,
        description-text: profile-description,
        interest-tags: tag-collection
      }
    )

    ;; Initialize access control permissions
    (map-insert access-control-matrix
      { persona-id: new-identity-id, requesting-principal: tx-sender }
      { access-authorized: true }
    )

    ;; Update registry population counter
    (var-set total-registered-personas new-identity-id)
    (ok new-identity-id)
  )
)

