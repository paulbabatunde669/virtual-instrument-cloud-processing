
;; title: cloud-rendering-engine
;; version: 1.0
;; summary: Cloud-based virtual instrument processing system
;; description: Processes MIDI input in real-time using high-end sample libraries hosted on cloud servers

;; ========================================
;; Constants
;; ========================================


(define-constant ERR-UNAUTHORIZED (err u1))
(define-constant ERR-ALREADY-REGISTERED (err u2))
(define-constant ERR-NOT-REGISTERED (err u3))
(define-constant ERR-INVALID-INSTRUMENT (err u4))
(define-constant ERR-INVALID-PROJECT-ID (err u5))
(define-constant ERR-INVALID-SAMPLE-RATE (err u6))
(define-constant ERR-INSUFFICIENT-FUNDS (err u7))
(define-constant ERR-RESOURCE-NOT-AVAILABLE (err u8))

;; ========================================
;; Data Variables
;; ========================================

;; Admin principal who can manage the system
(define-data-var contract-owner principal tx-sender)

;; System configuration parameters
(define-data-var base-rendering-fee uint u100)
(define-data-var min-sample-rate uint u44100)
(define-data-var min-bit-depth uint u16)
(define-data-var system-active bool true)

;; Operational statistics
(define-data-var total-renderings uint u0)
(define-data-var total-users uint u0)
(define-data-var total-projects uint u0)

;; ========================================
;; Data Maps
;; ========================================

;; Registered users of the platform
(define-map users principal 
  {
    registered-at: uint,
    credit-balance: uint,
    project-count: uint,
    render-count: uint,
    last-active: uint
  }
)

;; Available virtual instruments/sample libraries
(define-map instruments (string-ascii 32) 
  {
    quality-tier: uint,       ;; 1-5 with 5 being highest quality
    resource-cost: uint,      ;; Cost to render using this instrument
    size-mb: uint,            ;; Size of the sample library in MB
    available: bool           ;; Whether currently available for use
  }
)

;; Active rendering projects
(define-map rendering-projects (tuple (owner principal) (project-id (string-ascii 64))) 
  {
    created-at: uint,
    updated-at: uint,
    sample-rate: uint,
    bit-depth: uint,
    instrument-count: uint,
    render-seconds: uint,
    status: (string-ascii 16),
    cost-to-date: uint
  }
)

;; Project instruments being used for rendering
(define-map project-instruments (tuple (owner principal) (project-id (string-ascii 64)) (instrument-id (string-ascii 32)))
  {
    added-at: uint,
    assigned-server: (string-ascii 32),
    active: bool
  }
)

;; Available rendering server resources
(define-map rendering-servers (string-ascii 32)
  {
    cpu-cores: uint,
    memory-gb: uint,
    storage-gb: uint,
    available-capacity: uint,  ;; 0-100 percentage
    region: (string-ascii 16),
    status: (string-ascii 16)  ;; "active", "maintenance", "offline"
  }
)

;; ========================================
;; Authorization Functions
;; ========================================

;; Check if caller is contract owner
(define-private (is-contract-owner)
  (is-eq tx-sender (var-get contract-owner))
)

;; Check if user is registered
(define-private (is-registered (user principal))
  (is-some (map-get? users user))
)

;; ========================================
;; Administrative Functions
;; ========================================

;; Allow owner to transfer contract control
(define-public (set-contract-owner (new-owner principal))
  (begin
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    (ok (var-set contract-owner new-owner))
  )
)

;; Register a new instrument/sample library
(define-public (register-instrument (instrument-id (string-ascii 32)) (quality-tier uint) (resource-cost uint) (size-mb uint))
  (begin
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    (asserts! (< u0 quality-tier) (err u10))
    (asserts! (<= quality-tier u5) (err u11))
    (ok (map-set instruments instrument-id 
      {
        quality-tier: quality-tier,
        resource-cost: resource-cost,
        size-mb: size-mb,
        available: true
      }
    ))
  )
)

;; Update system parameters
(define-public (update-system-params (new-base-fee (optional uint)) (new-min-sample-rate (optional uint)) (new-min-bit-depth (optional uint)) (new-system-active (optional bool)))
  (begin
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    
    ;; Update parameters if provided
    (if (is-some new-base-fee)
      (var-set base-rendering-fee (unwrap! new-base-fee (err u0)))
      true
    )
    
    (if (is-some new-min-sample-rate)
      (var-set min-sample-rate (unwrap! new-min-sample-rate (err u0)))
      true
    )
    
    (if (is-some new-min-bit-depth)
      (var-set min-bit-depth (unwrap! new-min-bit-depth (err u0)))
      true
    )
    
    (if (is-some new-system-active)
      (var-set system-active (unwrap! new-system-active (err u0)))
      true
    )
    
    (ok true)
  )
)

;; Register a new rendering server
(define-public (register-server (server-id (string-ascii 32)) (cpu-cores uint) (memory-gb uint) (storage-gb uint) (region (string-ascii 16)))
  (begin
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    (ok (map-set rendering-servers server-id
      {
        cpu-cores: cpu-cores,
        memory-gb: memory-gb,
        storage-gb: storage-gb,
        available-capacity: u100,
        region: region,
        status: "active"
      }
    ))
  )
)

;; ========================================
;; User Management Functions
;; ========================================

;; Register a new user
(define-public (register-user)
  (let
    (
      (user tx-sender)
      (current-block-height burn-block-height)
    )
    (asserts! (var-get system-active) (err u100))
    (asserts! (not (is-registered user)) ERR-ALREADY-REGISTERED)
    
    (map-set users user {
      registered-at: current-block-height,
      credit-balance: u0,
      project-count: u0,
      render-count: u0,
      last-active: current-block-height
    })
    
    (var-set total-users (+ (var-get total-users) u1))
    (ok true)
  )
)

;; Add credit to user account
(define-public (add-user-credit (amount uint))
  (let
    (
      (user tx-sender)
      (current-block-height burn-block-height)
      (user-data (unwrap! (map-get? users user) ERR-NOT-REGISTERED))
    )
    (asserts! (var-get system-active) (err u100))
    
    ;; Update user data with new credit balance and last active time
    (map-set users user (merge user-data {
      credit-balance: (+ (get credit-balance user-data) amount),
      last-active: current-block-height
    }))
    
    (ok true)
  )
)

;; ========================================
;; Project Management Functions
;; ========================================

;; Create a new rendering project
(define-public (create-project (project-id (string-ascii 64)) (sample-rate uint) (bit-depth uint))
  (let
    (
      (user tx-sender)
      (current-block-height burn-block-height)
      (user-data (unwrap! (map-get? users user) ERR-NOT-REGISTERED))
      (project-key (tuple (owner user) (project-id project-id)))
    )
    (asserts! (var-get system-active) (err u100))
    (asserts! (>= sample-rate (var-get min-sample-rate)) ERR-INVALID-SAMPLE-RATE)
    (asserts! (>= bit-depth (var-get min-bit-depth)) (err u9))
    
    ;; Check if project already exists
    (asserts! (is-none (map-get? rendering-projects project-key)) (err u12))
    
    ;; Create new project
    (map-set rendering-projects project-key {
      created-at: current-block-height,
      updated-at: current-block-height,
      sample-rate: sample-rate,
      bit-depth: bit-depth,
      instrument-count: u0,
      render-seconds: u0,
      status: "initialized",
      cost-to-date: u0
    })
    
    ;; Update user project count
    (map-set users user (merge user-data {
      project-count: (+ (get project-count user-data) u1),
      last-active: current-block-height
    }))
    
    ;; Update total projects count
    (var-set total-projects (+ (var-get total-projects) u1))
    
    (ok true)
  )
)

;; Add an instrument to a project
(define-public (add-project-instrument (project-id (string-ascii 64)) (instrument-id (string-ascii 32)))
  (let
    (
      (user tx-sender)
      (current-block-height burn-block-height)
      (project-key (tuple (owner user) (project-id project-id)))
      (project-data (unwrap! (map-get? rendering-projects project-key) ERR-INVALID-PROJECT-ID))
      (instrument-data (unwrap! (map-get? instruments instrument-id) ERR-INVALID-INSTRUMENT))
      (instrument-key (tuple (owner user) (project-id project-id) (instrument-id instrument-id)))
    )
    (asserts! (var-get system-active) (err u100))
    (asserts! (get available instrument-data) ERR-RESOURCE-NOT-AVAILABLE)
    
    ;; Check if instrument already added to project
    (asserts! (is-none (map-get? project-instruments instrument-key)) (err u13))
    
    ;; Choose a rendering server (simplified version)
    (let ((server-id "server-01"))
      ;; Add instrument to project
      (map-set project-instruments instrument-key {
        added-at: current-block-height,
        assigned-server: server-id,
        active: true
      })
      
      ;; Update project data
      (map-set rendering-projects project-key (merge project-data {
        updated-at: current-block-height,
        instrument-count: (+ (get instrument-count project-data) u1),
        status: "active"
      }))
      
      (ok true)
    )
  )
)

;; ========================================
;; Rendering Functions
;; ========================================

;; Request a rendering for project
(define-public (render-audio (project-id (string-ascii 64)) (seconds uint))
  (let
    (
      (user tx-sender)
      (current-block-height burn-block-height)
      (user-data (unwrap! (map-get? users user) ERR-NOT-REGISTERED))
      (project-key (tuple (owner user) (project-id project-id)))
      (project-data (unwrap! (map-get? rendering-projects project-key) ERR-INVALID-PROJECT-ID))
      (base-fee (var-get base-rendering-fee))
    )
    (asserts! (var-get system-active) (err u100))
    (asserts! (> seconds u0) (err u14))
    (asserts! (is-eq (get status project-data) "active") (err u15))
    
    ;; Calculate cost based on render time, sample rate, and instrument count
    (let
      (
        (rate-factor (/ (get sample-rate project-data) (var-get min-sample-rate)))
        (instrument-factor (get instrument-count project-data))
        (rendering-cost (* (* (* base-fee rate-factor) instrument-factor) seconds))
      )
      ;; Check if user has enough credit
      (asserts! (>= (get credit-balance user-data) rendering-cost) ERR-INSUFFICIENT-FUNDS)
      
      ;; Update user's credit balance
      (map-set users user (merge user-data {
        credit-balance: (- (get credit-balance user-data) rendering-cost),
        render-count: (+ (get render-count user-data) u1),
        last-active: current-block-height
      }))
      
      ;; Update project data
      (map-set rendering-projects project-key (merge project-data {
        updated-at: current-block-height,
        render-seconds: (+ (get render-seconds project-data) seconds),
        cost-to-date: (+ (get cost-to-date project-data) rendering-cost)
      }))
      
      ;; Update total renderings count
      (var-set total-renderings (+ (var-get total-renderings) u1))
      
      (ok rendering-cost)
    )
  )
)

;; ========================================
;; Read-Only Functions
;; ========================================

;; Get system parameters
(define-read-only (get-system-params)
  {
    base-rendering-fee: (var-get base-rendering-fee),
    min-sample-rate: (var-get min-sample-rate),
    min-bit-depth: (var-get min-bit-depth),
    system-active: (var-get system-active),
    contract-owner: (var-get contract-owner),
    total-renderings: (var-get total-renderings),
    total-users: (var-get total-users),
    total-projects: (var-get total-projects)
  }
)

;; Get user information
(define-read-only (get-user-info (user principal))
  (map-get? users user)
)

;; Get project information
(define-read-only (get-project-info (user principal) (project-id (string-ascii 64)))
  (map-get? rendering-projects (tuple (owner user) (project-id project-id)))
)

;; Get instrument information
(define-read-only (get-instrument-info (instrument-id (string-ascii 32)))
  (map-get? instruments instrument-id)
)

;; Check if user is registered
(define-read-only (user-registered (user principal))
  (is-some (map-get? users user))
)

;; Calculate rendering cost estimate
(define-read-only (estimate-rendering-cost (project-id (string-ascii 64)) (seconds uint))
  (let
    (
      (user tx-sender)
      (project-key (tuple (owner user) (project-id project-id)))
      (project-data (map-get? rendering-projects project-key))
    )
    (match project-data
      project-info (let
        (
          (base-fee (var-get base-rendering-fee))
          (rate-factor (/ (get sample-rate project-info) (var-get min-sample-rate)))
          (instrument-factor (get instrument-count project-info))
        )
        (ok (* (* (* base-fee rate-factor) instrument-factor) seconds))
      )
      (err u0)
    )
  )
)
