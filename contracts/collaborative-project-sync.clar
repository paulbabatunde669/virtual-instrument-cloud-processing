
;; title: collaborative-project-sync
;; version: 1.0
;; summary: Synchronizes compositional projects across multiple users with conflict resolution
;; description: Manages multi-user collaboration for music projects with efficient sample library management

;; ========================================
;; Constants
;; ========================================


(define-constant ERR-UNAUTHORIZED (err u1))
(define-constant ERR-PROJECT-EXISTS (err u2))
(define-constant ERR-PROJECT-NOT-FOUND (err u3))
(define-constant ERR-USER-NOT-AUTHORIZED (err u4))
(define-constant ERR-INVALID-VERSION (err u5))
(define-constant ERR-COLLABORATOR-EXISTS (err u6))
(define-constant ERR-COLLABORATOR-NOT-FOUND (err u7))
(define-constant ERR-INVALID-PERMISSION-LEVEL (err u8))
(define-constant ERR-CONFLICT-DETECTED (err u9))
(define-constant ERR-CACHE-NOT-FOUND (err u10))
(define-constant ERR-INVALID-OPERATION (err u11))
(define-constant ERR-QUOTA-EXCEEDED (err u12))
(define-constant ERR-SYNC-FAILURE (err u13))

;; ========================================
;; Data Variables
;; ========================================

;; Contract administrator principal
(define-data-var contract-owner principal tx-sender)

;; System configuration parameters
(define-data-var max-collaborators-per-project uint u10)
(define-data-var max-projects-per-user uint u20)
(define-data-var max-cached-samples-per-user uint u100)
(define-data-var system-active bool true)

;; Operational statistics
(define-data-var total-projects uint u0)
(define-data-var total-users uint u0)
(define-data-var total-collaborations uint u0)
(define-data-var total-synchronizations uint u0)
(define-data-var total-conflicts uint u0)

;; ========================================
;; Data Maps
;; ========================================

;; Users of the collaborative platform
(define-map users principal
  {
    registered-at: uint,
    total-projects: uint,
    total-collaborations: uint,
    cache-items-count: uint,
    offline-mode-enabled: bool,
    last-sync-timestamp: uint,
    sync-frequency: uint  ;; in blocks
  }
)

;; Projects that can be collaboratively edited
(define-map projects (string-ascii 64)
  {
    owner: principal,
    created-at: uint,
    updated-at: uint,
    name: (string-ascii 64),
    description: (string-ascii 256),
    current-version: uint,
    collaborator-count: uint,
    sample-count: uint,
    status: (string-ascii 16),  ;; "active", "archived", "locked"
    size-mb: uint
  }
)

;; Project collaborators and their permissions
(define-map project-collaborators (tuple (project-id (string-ascii 64)) (user principal))
  {
    added-at: uint,
    updated-at: uint,
    permission-level: (string-ascii 16),  ;; "viewer", "editor", "administrator"
    last-active: uint,
    contributed-changes: uint,
    auto-sync: bool
  }
)

;; Project version history
(define-map project-versions (tuple (project-id (string-ascii 64)) (version uint))
  {
    committer: principal,
    committed-at: uint,
    change-description: (string-ascii 256),
    change-hash: (buff 32),
    parent-version: uint,
    conflict-resolution: bool
  }
)

;; Sample library references for each project
(define-map project-samples (tuple (project-id (string-ascii 64)) (sample-id (string-ascii 64)))
  {
    added-at: uint,
    added-by: principal,
    name: (string-ascii 64),
    size-mb: uint,
    type: (string-ascii 16),  ;; "instrument", "audio", "effect"
    storage-location: (string-ascii 32),  ;; "cloud", "local", "hybrid"
    version: uint
  }
)

;; User's cached samples for offline use
(define-map user-sample-cache (tuple (user principal) (sample-id (string-ascii 64)))
  {
    cached-at: uint,
    last-used: uint,
    use-count: uint,
    size-mb: uint,
    version: uint,
    status: (string-ascii 16)  ;; "complete", "partial", "expired"
  }
)

;; Workspace state for conflict resolution
(define-map user-workspaces (tuple (user principal) (project-id (string-ascii 64)))
  {
    opened-at: uint,
    base-version: uint,
    last-modified: uint,
    local-changes: bool,
    pending-sync: bool,
    conflict-state: (string-ascii 16)  ;; "none", "detected", "resolving", "resolved"
  }
)

;; ========================================
;; Authorization Functions
;; ========================================

;; Check if caller is the contract owner
(define-private (is-contract-owner)
  (is-eq tx-sender (var-get contract-owner))
)

;; Check if user is registered
(define-private (is-registered-user (user principal))
  (is-some (map-get? users user))
)

;; Check if caller is the project owner
(define-private (is-project-owner (project-id (string-ascii 64)))
  (match (map-get? projects project-id)
    project (is-eq tx-sender (get owner project))
    false
  )
)

;; Check if caller has sufficient permission for the project
(define-private (has-project-permission (project-id (string-ascii 64)) (required-level (string-ascii 16)))
  (let
    (
      (user tx-sender)
      (collab-key (tuple (project-id project-id) (user user)))
    )
    (if (is-project-owner project-id) 
      ;; Project owner has all permissions
      true
      ;; Check collaborator's permission
      (match (map-get? project-collaborators collab-key)
        collab-data (or 
                     (is-eq required-level "viewer")
                     (and (is-eq required-level "editor") 
                          (or (is-eq (get permission-level collab-data) "editor")
                              (is-eq (get permission-level collab-data) "administrator")))
                     (and (is-eq required-level "administrator")
                          (is-eq (get permission-level collab-data) "administrator")))
        false
      )
    )
  )
)

;; ========================================
;; Administrative Functions
;; ========================================

;; Transfer contract ownership
(define-public (set-contract-owner (new-owner principal))
  (begin
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    (ok (var-set contract-owner new-owner))
  )
)

;; Update system configuration
(define-public (update-system-config 
  (new-max-collaborators (optional uint)) 
  (new-max-projects (optional uint)) 
  (new-max-cached-samples (optional uint)) 
  (new-system-active (optional bool)))
  (begin
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    
    ;; Update parameters if provided
    (if (is-some new-max-collaborators)
      (var-set max-collaborators-per-project (unwrap! new-max-collaborators (err u0)))
      true
    )
    
    (if (is-some new-max-projects)
      (var-set max-projects-per-user (unwrap! new-max-projects (err u0)))
      true
    )
    
    (if (is-some new-max-cached-samples)
      (var-set max-cached-samples-per-user (unwrap! new-max-cached-samples (err u0)))
      true
    )
    
    (if (is-some new-system-active)
      (var-set system-active (unwrap! new-system-active (err u0)))
      true
    )
    
    (ok true)
  )
)

;; ========================================
;; User Management Functions
;; ========================================

;; Register a new user
(define-public (register-user (offline-mode-enabled bool) (sync-frequency uint))
  (let
    (
      (user tx-sender)
      (current-block-height burn-block-height)
    )
    (asserts! (var-get system-active) (err u100))
    (asserts! (not (is-registered-user user)) (err u101))
    
    (map-set users user {
      registered-at: current-block-height,
      total-projects: u0,
      total-collaborations: u0,
      cache-items-count: u0,
      offline-mode-enabled: offline-mode-enabled,
      last-sync-timestamp: current-block-height,
      sync-frequency: sync-frequency
    })
    
    (var-set total-users (+ (var-get total-users) u1))
    (ok true)
  )
)

;; Update user preferences
(define-public (update-user-preferences (offline-mode (optional bool)) (sync-frequency (optional uint)))
  (let
    (
      (user tx-sender)
      (user-data (unwrap! (map-get? users user) ERR-USER-NOT-AUTHORIZED))
    )
    (asserts! (var-get system-active) (err u100))
    
    ;; Update user preferences
    (map-set users user (merge user-data {
      offline-mode-enabled: (default-to (get offline-mode-enabled user-data) offline-mode),
      sync-frequency: (default-to (get sync-frequency user-data) sync-frequency)
    }))
    
    (ok true)
  )
)

;; ========================================
;; Project Management Functions
;; ========================================

;; Create a new collaborative project
(define-public (create-project (project-id (string-ascii 64)) (name (string-ascii 64)) (description (string-ascii 256)))
  (let
    (
      (user tx-sender)
      (current-block-height burn-block-height)
      (user-data (unwrap! (map-get? users user) ERR-USER-NOT-AUTHORIZED))
    )
    (asserts! (var-get system-active) (err u100))
    (asserts! (is-none (map-get? projects project-id)) ERR-PROJECT-EXISTS)
    (asserts! (< (get total-projects user-data) (var-get max-projects-per-user)) ERR-QUOTA-EXCEEDED)
    
    ;; Create the project
    (map-set projects project-id {
      owner: user,
      created-at: current-block-height,
      updated-at: current-block-height,
      name: name,
      description: description,
      current-version: u1,
      collaborator-count: u0,
      sample-count: u0,
      status: "active",
      size-mb: u0
    })
    
    ;; Create initial project version
    (map-set project-versions (tuple (project-id project-id) (version u1)) {
      committer: user,
      committed-at: current-block-height,
      change-description: "Initial project creation",
      change-hash: 0x0000000000000000000000000000000000000000000000000000000000000000,
      parent-version: u0,
      conflict-resolution: false
    })
    
    ;; Update user project count
    (map-set users user (merge user-data {
      total-projects: (+ (get total-projects user-data) u1)
    }))
    
    ;; Create initial workspace state
    (map-set user-workspaces (tuple (user user) (project-id project-id)) {
      opened-at: current-block-height,
      base-version: u1,
      last-modified: current-block-height,
      local-changes: false,
      pending-sync: false,
      conflict-state: "none"
    })
    
    ;; Update total projects count
    (var-set total-projects (+ (var-get total-projects) u1))
    
    (ok true)
  )
)

;; Add a collaborator to a project
(define-public (add-collaborator (project-id (string-ascii 64)) (collaborator principal) (permission-level (string-ascii 16)))
  (let
    (
      (current-block-height burn-block-height)
      (project-data (unwrap! (map-get? projects project-id) ERR-PROJECT-NOT-FOUND))
      (collab-key (tuple (project-id project-id) (user collaborator)))
      (collaborator-data (map-get? project-collaborators collab-key))
    )
    (asserts! (var-get system-active) (err u100))
    ;; Check authorization
    (asserts! (has-project-permission project-id "administrator") ERR-UNAUTHORIZED)
    ;; Validate permission level
    (asserts! (or (is-eq permission-level "viewer") (is-eq permission-level "editor") (is-eq permission-level "administrator")) ERR-INVALID-PERMISSION-LEVEL)
    ;; Verify collaborator isn't already added
    (asserts! (is-none collaborator-data) ERR-COLLABORATOR-EXISTS)
    ;; Verify collaborator quota not exceeded
    (asserts! (< (get collaborator-count project-data) (var-get max-collaborators-per-project)) ERR-QUOTA-EXCEEDED)
    ;; Verify user exists
    (asserts! (is-registered-user collaborator) ERR-USER-NOT-AUTHORIZED)
    
    ;; Add collaborator to project
    (map-set project-collaborators collab-key {
      added-at: current-block-height,
      updated-at: current-block-height,
      permission-level: permission-level,
      last-active: current-block-height,
      contributed-changes: u0,
      auto-sync: true
    })
    
    ;; Update project collaborator count
    (map-set projects project-id (merge project-data {
      updated-at: current-block-height,
      collaborator-count: (+ (get collaborator-count project-data) u1)
    }))
    
    ;; Update user collaboration count
    (match (map-get? users collaborator)
      collaborator-user-data (map-set users collaborator (merge collaborator-user-data {
        total-collaborations: (+ (get total-collaborations collaborator-user-data) u1)
      }))
      ;; If no user data found, do nothing
      true
    )
    
    ;; Create workspace for the collaborator
    (map-set user-workspaces (tuple (user collaborator) (project-id project-id)) {
      opened-at: current-block-height,
      base-version: (get current-version project-data),
      last-modified: current-block-height,
      local-changes: false,
      pending-sync: false,
      conflict-state: "none"
    })
    
    ;; Update total collaborations count
    (var-set total-collaborations (+ (var-get total-collaborations) u1))
    
    (ok true)
  )
)

;; Update a collaborator's permissions
(define-public (update-collaborator-permission (project-id (string-ascii 64)) (collaborator principal) (permission-level (string-ascii 16)))
  (let
    (
      (current-block-height burn-block-height)
      (collab-key (tuple (project-id project-id) (user collaborator)))
      (collaborator-data (unwrap! (map-get? project-collaborators collab-key) ERR-COLLABORATOR-NOT-FOUND))
    )
    (asserts! (var-get system-active) (err u100))
    ;; Check authorization
    (asserts! (has-project-permission project-id "administrator") ERR-UNAUTHORIZED)
    ;; Validate permission level
    (asserts! (or (is-eq permission-level "viewer") (is-eq permission-level "editor") (is-eq permission-level "administrator")) ERR-INVALID-PERMISSION-LEVEL)
    
    ;; Update collaborator permission
    (map-set project-collaborators collab-key (merge collaborator-data {
      updated-at: current-block-height,
      permission-level: permission-level
    }))
    
    (ok true)
  )
)

;; Remove a collaborator from a project
(define-public (remove-collaborator (project-id (string-ascii 64)) (collaborator principal))
  (let
    (
      (current-block-height burn-block-height)
      (project-data (unwrap! (map-get? projects project-id) ERR-PROJECT-NOT-FOUND))
      (collab-key (tuple (project-id project-id) (user collaborator)))
      (collaborator-data (unwrap! (map-get? project-collaborators collab-key) ERR-COLLABORATOR-NOT-FOUND))
    )
    (asserts! (var-get system-active) (err u100))
    ;; Check authorization (owner, admin, or self-removal)
    (asserts! (or (has-project-permission project-id "administrator") (is-eq tx-sender collaborator)) ERR-UNAUTHORIZED)
    
    ;; Delete collaborator from project
    (map-delete project-collaborators collab-key)
    
    ;; Update project collaborator count
    (map-set projects project-id (merge project-data {
      updated-at: current-block-height,
      collaborator-count: (- (get collaborator-count project-data) u1)
    }))
    
    ;; Delete workspace state
    (map-delete user-workspaces (tuple (user collaborator) (project-id project-id)))
    
    (ok true)
  )
)

;; ========================================
;; Sample Management Functions
;; ========================================

;; Add a sample to a project
(define-public (add-project-sample 
  (project-id (string-ascii 64)) 
  (sample-id (string-ascii 64)) 
  (name (string-ascii 64)) 
  (size-mb uint) 
  (sample-type (string-ascii 16)) 
  (storage-location (string-ascii 32)))
  
  (let
    (
      (user tx-sender)
      (current-block-height burn-block-height)
      (project-data (unwrap! (map-get? projects project-id) ERR-PROJECT-NOT-FOUND))
      (sample-key (tuple (project-id project-id) (sample-id sample-id)))
    )
    (asserts! (var-get system-active) (err u100))
    ;; Check authorization
    (asserts! (has-project-permission project-id "editor") ERR-UNAUTHORIZED)
    ;; Validate sample type
    (asserts! (or (is-eq sample-type "instrument") (is-eq sample-type "audio") (is-eq sample-type "effect")) (err u200))
    ;; Validate storage location
    (asserts! (or (is-eq storage-location "cloud") (is-eq storage-location "local") (is-eq storage-location "hybrid")) (err u201))
    ;; Ensure sample doesn't already exist
    (asserts! (is-none (map-get? project-samples sample-key)) (err u202))
    
    ;; Add sample to project
    (map-set project-samples sample-key {
      added-at: current-block-height,
      added-by: user,
      name: name,
      size-mb: size-mb,
      type: sample-type,
      storage-location: storage-location,
      version: u1
    })
    
    ;; Update project sample count and size
    (map-set projects project-id (merge project-data {
      updated-at: current-block-height,
      sample-count: (+ (get sample-count project-data) u1),
      size-mb: (+ (get size-mb project-data) size-mb)
    }))
    
    ;; If storage is cloud or hybrid, try to add to user cache but ignore result
    (match (if (or (is-eq storage-location "cloud") (is-eq storage-location "hybrid"))
             (add-to-user-cache sample-id size-mb)
             (ok true))
      success-result (ok true) ;; Continue regardless of cache result
      error-result (ok true) ;; Continue even if caching fails
    )
  )
)

;; Private function to add a sample to user cache
(define-private (add-to-user-cache (sample-id (string-ascii 64)) (size-mb uint))
  (let
    (
      (user tx-sender)
      (current-block-height burn-block-height)
      (user-data-opt (map-get? users user))
    )
    (match user-data-opt
      user-data (let
        (
          (cache-key (tuple (user user) (sample-id sample-id)))
          (user-cache-data (map-get? user-sample-cache cache-key))
        )
        ;; Check if user has quota available
        (if (< (get cache-items-count user-data) (var-get max-cached-samples-per-user))
          (begin
            ;; Add/update the sample in cache
            (map-set user-sample-cache cache-key {
              cached-at: current-block-height,
              last-used: current-block-height,
              use-count: u1,
              size-mb: size-mb,
              version: u1,
              status: "complete"
            })
            
            ;; If sample wasn't already cached, update user cache count
            (if (is-none user-cache-data)
              (map-set users user (merge user-data {
                cache-items-count: (+ (get cache-items-count user-data) u1)
              }))
              true
            )
            
            (ok true)
          )
          (err u400) ;; Quota exceeded
        )
      )
      (err u401) ;; User not found
    )
  )
)

;; ========================================
;; Synchronization Functions
;; ========================================

;; Commit changes to a project (create a new version)
(define-public (commit-changes 
  (project-id (string-ascii 64)) 
  (change-description (string-ascii 256)) 
  (change-hash (buff 32)))
  
  (let
    (
      (user tx-sender)
      (current-block-height burn-block-height)
      (project-data (unwrap! (map-get? projects project-id) ERR-PROJECT-NOT-FOUND))
      (workspace-key (tuple (user user) (project-id project-id)))
      (workspace-data (unwrap! (map-get? user-workspaces workspace-key) (err u300)))
      (next-version (+ (get current-version project-data) u1))
      (base-version (get base-version workspace-data))
    )
    (asserts! (var-get system-active) (err u100))
    ;; Check authorization
    (asserts! (has-project-permission project-id "editor") ERR-UNAUTHORIZED)
    ;; Ensure workspace has local changes
    (asserts! (get local-changes workspace-data) (err u301))
    
    ;; Check for version conflict
    (let ((conflict-detected (not (is-eq base-version (get current-version project-data)))))
      (if conflict-detected
        ;; Handle conflict case
        (begin
          ;; Mark workspace as having a conflict
          (map-set user-workspaces workspace-key (merge workspace-data {
            conflict-state: "detected"
          }))
          ;; Increment total conflicts counter
          (var-set total-conflicts (+ (var-get total-conflicts) u1))
          ERR-CONFLICT-DETECTED
        )
        ;; No conflict, proceed with commit
        (begin
          ;; Create a new version entry
          (map-set project-versions (tuple (project-id project-id) (version next-version)) {
            committer: user,
            committed-at: current-block-height,
            change-description: change-description,
            change-hash: change-hash,
            parent-version: base-version,
            conflict-resolution: false
          })
          
          ;; Update project version
          (map-set projects project-id (merge project-data {
            updated-at: current-block-height,
            current-version: next-version
          }))
          
          ;; Update workspace state
          (map-set user-workspaces workspace-key (merge workspace-data {
            base-version: next-version,
            last-modified: current-block-height,
            local-changes: false,
            pending-sync: false
          }))
          
          ;; Update collaborator contribution count
          (if (not (is-project-owner project-id))
            (let ((collab-key (tuple (project-id project-id) (user user))))
              (match (map-get? project-collaborators collab-key)
                collab-data (map-set project-collaborators collab-key (merge collab-data {
                  last-active: current-block-height,
                  contributed-changes: (+ (get contributed-changes collab-data) u1)
                }))
                false
              )
            )
            true
          )
          
          ;; Increment total synchronizations counter
          (var-set total-synchronizations (+ (var-get total-synchronizations) u1))
          
          (ok next-version)
        )
      )
    )
  )
)

;; Resolve a version conflict
(define-public (resolve-conflict 
  (project-id (string-ascii 64)) 
  (change-description (string-ascii 256)) 
  (change-hash (buff 32)))
  
  (let
    (
      (user tx-sender)
      (current-block-height burn-block-height)
      (project-data (unwrap! (map-get? projects project-id) ERR-PROJECT-NOT-FOUND))
      (workspace-key (tuple (user user) (project-id project-id)))
      (workspace-data (unwrap! (map-get? user-workspaces workspace-key) (err u300)))
      (next-version (+ (get current-version project-data) u1))
    )
    (asserts! (var-get system-active) (err u100))
    ;; Check authorization
    (asserts! (has-project-permission project-id "editor") ERR-UNAUTHORIZED)
    ;; Ensure workspace has a conflict detected or in resolving state
    (asserts! (or (is-eq (get conflict-state workspace-data) "detected") 
                  (is-eq (get conflict-state workspace-data) "resolving")) 
              (err u302))
    
    ;; Create a new version entry with conflict resolution flag
    (map-set project-versions (tuple (project-id project-id) (version next-version)) {
      committer: user,
      committed-at: current-block-height,
      change-description: change-description,
      change-hash: change-hash,
      parent-version: (get current-version project-data),
      conflict-resolution: true
    })
    
    ;; Update project version
    (map-set projects project-id (merge project-data {
      updated-at: current-block-height,
      current-version: next-version
    }))
    
    ;; Update workspace state
    (map-set user-workspaces workspace-key (merge workspace-data {
      base-version: next-version,
      last-modified: current-block-height,
      local-changes: false,
      pending-sync: false,
      conflict-state: "resolved"
    }))
    
    (ok next-version)
  )
)

;; Open project for editing (setup workspace)
(define-public (open-project-workspace (project-id (string-ascii 64)))
  (let
    (
      (user tx-sender)
      (current-block-height burn-block-height)
      (project-data (unwrap! (map-get? projects project-id) ERR-PROJECT-NOT-FOUND))
      (workspace-key (tuple (user user) (project-id project-id)))
      (workspace-data (map-get? user-workspaces workspace-key))
      (current-version (get current-version project-data))
    )
    (asserts! (var-get system-active) (err u100))
    ;; Check authorization
    (asserts! (or (is-project-owner project-id) (is-some (map-get? project-collaborators (tuple (project-id project-id) (user user))))) ERR-UNAUTHORIZED)
    
    ;; Create or update workspace
    (map-set user-workspaces workspace-key 
      (match workspace-data
        existing (merge existing {
          opened-at: current-block-height,
          ;; Only update base-version if no local changes to avoid data loss
          base-version: (if (get local-changes existing) 
                          (get base-version existing) 
                          current-version),
          last-modified: current-block-height
        })
        ;; Create new workspace state
        {
          opened-at: current-block-height,
          base-version: current-version,
          last-modified: current-block-height,
          local-changes: false,
          pending-sync: false,
          conflict-state: "none"
        }
      )
    )
    
    ;; Update collaborator last active time
    (if (not (is-project-owner project-id))
      (let ((collab-key (tuple (project-id project-id) (user user))))
        (match (map-get? project-collaborators collab-key)
          collab-data (map-set project-collaborators collab-key (merge collab-data {
            last-active: current-block-height
          }))
          false
        )
      )
      true
    )
    
    (ok current-version)
  )
)

;; Mark local changes in workspace
(define-public (set-local-changes (project-id (string-ascii 64)) (has-changes bool))
  (let
    (
      (user tx-sender)
      (current-block-height burn-block-height)
      (workspace-key (tuple (user user) (project-id project-id)))
      (workspace-data (unwrap! (map-get? user-workspaces workspace-key) (err u300)))
    )
    (asserts! (var-get system-active) (err u100))
    
    ;; Update workspace local changes flag
    (map-set user-workspaces workspace-key (merge workspace-data {
      local-changes: has-changes,
      last-modified: current-block-height,
      pending-sync: (if has-changes true (get pending-sync workspace-data))
    }))
    
    (ok true)
  )
)

;; ========================================
;; Read-Only Functions
;; ========================================

;; Get system parameters
(define-read-only (get-system-params)
  {
    contract-owner: (var-get contract-owner),
    max-collaborators-per-project: (var-get max-collaborators-per-project),
    max-projects-per-user: (var-get max-projects-per-user),
    max-cached-samples-per-user: (var-get max-cached-samples-per-user),
    system-active: (var-get system-active),
    total-projects: (var-get total-projects),
    total-users: (var-get total-users),
    total-collaborations: (var-get total-collaborations),
    total-synchronizations: (var-get total-synchronizations),
    total-conflicts: (var-get total-conflicts)
  }
)

;; Get user information
(define-read-only (get-user-info (user principal))
  (map-get? users user)
)

;; Get project information
(define-read-only (get-project-info (project-id (string-ascii 64)))
  (map-get? projects project-id)
)

;; Get project version history
(define-read-only (get-project-version (project-id (string-ascii 64)) (version uint))
  (map-get? project-versions (tuple (project-id project-id) (version version)))
)

;; Get collaborator information
(define-read-only (get-collaborator-info (project-id (string-ascii 64)) (user principal))
  (map-get? project-collaborators (tuple (project-id project-id) (user user)))
)

;; Check if user has specific permission level for project
(define-read-only (check-user-permission (project-id (string-ascii 64)) (user principal) (required-level (string-ascii 16)))
  (let
    (
      (project (map-get? projects project-id))
      (collab-data (map-get? project-collaborators (tuple (project-id project-id) (user user))))
    )
    (match project
      project-data 
        (if (is-eq user (get owner project-data))
          ;; Project owner has all permissions
          true
          ;; Check collaborator permission
          (match collab-data
            collab (or 
                   (is-eq required-level "viewer")
                   (and (is-eq required-level "editor") 
                        (or (is-eq (get permission-level collab) "editor")
                            (is-eq (get permission-level collab) "administrator")))
                   (and (is-eq required-level "administrator")
                        (is-eq (get permission-level collab) "administrator")))
            false
          )
        )
      false
    )
  )
)

;; Get workspace state
(define-read-only (get-workspace-state (user principal) (project-id (string-ascii 64)))
  (map-get? user-workspaces (tuple (user user) (project-id project-id)))
)

;; Get project sample information
(define-read-only (get-project-sample (project-id (string-ascii 64)) (sample-id (string-ascii 64)))
  (map-get? project-samples (tuple (project-id project-id) (sample-id sample-id)))
)

;; Get user's cached sample information
(define-read-only (get-user-cached-sample (user principal) (sample-id (string-ascii 64)))
  (map-get? user-sample-cache (tuple (user user) (sample-id sample-id)))
)

;; Check if user has conflict with project
(define-read-only (has-conflict (user principal) (project-id (string-ascii 64)))
  (match (map-get? user-workspaces (tuple (user user) (project-id project-id)))
    workspace (or (is-eq (get conflict-state workspace) "detected") 
                 (is-eq (get conflict-state workspace) "resolving"))
    false
  )
)
