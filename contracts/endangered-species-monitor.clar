;; Endangered Species Monitor - Wildlife Protection Platform
;; Tracks species observations with GPS verification and distributes conservation rewards

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-data (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-insufficient-funds (err u105))
(define-constant err-already-verified (err u106))
(define-constant err-observer-inactive (err u107))
(define-constant err-species-inactive (err u108))
(define-constant err-invalid-coordinates (err u109))

;; Data Variables
(define-data-var observation-nonce uint u0)
(define-data-var species-nonce uint u0)
(define-data-var observer-nonce uint u0)
(define-data-var total-rewards-distributed uint u0)
(define-data-var min-reputation-score uint u50) ;; Minimum score out of 100

;; Data Maps

;; Observer (ranger/conservationist) registration
(define-map observers
  principal
  {
    observer-id: uint,
    name: (string-ascii 100),
    organization: (string-ascii 100),
    active: bool,
    reputation-score: uint, ;; 0-100 scale
    total-observations: uint,
    verified-observations: uint,
    total-rewards-earned: uint,
    registered-at: uint
  }
)

;; Species registration and tracking
(define-map species
  uint
  {
    species-name: (string-ascii 100),
    scientific-name: (string-ascii 100),
    conservation-status: (string-ascii 50), ;; e.g., "Critically Endangered", "Endangered"
    reward-amount: uint,
    total-observations: uint,
    active: bool,
    registered-at: uint
  }
)

;; Species lookup by name
(define-map species-name-to-id
  (string-ascii 100)
  uint
)

;; Observation records
(define-map observations
  uint
  {
    observer: principal,
    species-id: uint,
    latitude: int, ;; Stored as integer (multiply by 1000000 for precision)
    longitude: int,
    observation-method: (string-ascii 50), ;; "visual", "camera-trap", "gps-collar", "acoustic", "dna"
    photo-hash: (string-ascii 64), ;; IPFS or similar hash
    notes: (string-ascii 500),
    verified: bool,
    verifier: (optional principal),
    reward-paid: bool,
    reward-amount: uint,
    timestamp: uint,
    verified-at: uint
  }
)

;; Geographic zones for conservation areas
(define-map conservation-zones
  uint
  {
    zone-name: (string-ascii 100),
    min-latitude: int,
    max-latitude: int,
    min-longitude: int,
    max-longitude: int,
    active: bool
  }
)

;; Reward pool management
(define-map reward-pools
  uint ;; species-id
  uint ;; available balance
)

;; Read-Only Functions

(define-read-only (get-observer (observer-address principal))
  (map-get? observers observer-address)
)

(define-read-only (get-species (species-id uint))
  (map-get? species species-id)
)

(define-read-only (get-species-by-name (species-name (string-ascii 100)))
  (match (map-get? species-name-to-id species-name)
    species-id (map-get? species species-id)
    none
  )
)

(define-read-only (get-observation (observation-id uint))
  (map-get? observations observation-id)
)

(define-read-only (get-conservation-zone (zone-id uint))
  (map-get? conservation-zones zone-id)
)

(define-read-only (get-reward-pool (species-id uint))
  (default-to u0 (map-get? reward-pools species-id))
)

(define-read-only (get-total-rewards-distributed)
  (ok (var-get total-rewards-distributed))
)

(define-read-only (get-observer-stats (observer-address principal))
  (let
    (
      (observer-data (unwrap! (map-get? observers observer-address) err-not-found))
    )
    (ok {
      total-observations: (get total-observations observer-data),
      verified-observations: (get verified-observations observer-data),
      reputation-score: (get reputation-score observer-data),
      total-rewards: (get total-rewards-earned observer-data),
      active: (get active observer-data)
    })
  )
)

(define-read-only (get-species-stats (species-id uint))
  (let
    (
      (species-data (unwrap! (map-get? species species-id) err-not-found))
    )
    (ok {
      name: (get species-name species-data),
      status: (get conservation-status species-data),
      observations: (get total-observations species-data),
      reward-per-observation: (get reward-amount species-data),
      active: (get active species-data)
    })
  )
)

;; Public Functions

;; Register as an observer
(define-public (register-observer (name (string-ascii 100)) (organization (string-ascii 100)))
  (let
    (
      (existing-observer (map-get? observers tx-sender))
      (new-observer-id (+ (var-get observer-nonce) u1))
    )
    (asserts! (is-none existing-observer) err-already-exists)
    
    (map-set observers tx-sender {
      observer-id: new-observer-id,
      name: name,
      organization: organization,
      active: true,
      reputation-score: u75, ;; Start with moderate reputation
      total-observations: u0,
      verified-observations: u0,
      total-rewards-earned: u0,
      registered-at: stacks-block-height
    })
    
    (var-set observer-nonce new-observer-id)
    (ok new-observer-id)
  )
)

;; Register a species (admin only)
(define-public (register-species 
  (species-name (string-ascii 100)) 
  (scientific-name (string-ascii 100))
  (conservation-status (string-ascii 50))
  (reward-amount uint))
  (let
    (
      (species-id (+ (var-get species-nonce) u1))
      (existing-species (map-get? species-name-to-id species-name))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-none existing-species) err-already-exists)
    (asserts! (> reward-amount u0) err-invalid-data)
    
    (map-set species species-id {
      species-name: species-name,
      scientific-name: scientific-name,
      conservation-status: conservation-status,
      reward-amount: reward-amount,
      total-observations: u0,
      active: true,
      registered-at: stacks-block-height
    })
    
    (map-set species-name-to-id species-name species-id)
    (map-set reward-pools species-id u0)
    
    (var-set species-nonce species-id)
    (ok species-id)
  )
)

;; Submit an observation
(define-public (submit-observation
  (species-id uint)
  (latitude int)
  (longitude int)
  (observation-method (string-ascii 50))
  (photo-hash (string-ascii 64))
  (notes (string-ascii 500)))
  (let
    (
      (observation-id (+ (var-get observation-nonce) u1))
      (observer-data (unwrap! (map-get? observers tx-sender) err-unauthorized))
      (species-data (unwrap! (map-get? species species-id) err-not-found))
    )
    (asserts! (get active observer-data) err-observer-inactive)
    (asserts! (get active species-data) err-species-inactive)
    (asserts! (>= (get reputation-score observer-data) (var-get min-reputation-score)) err-unauthorized)
    
    ;; Basic coordinate validation (simplified)
    (asserts! (and (>= latitude (- 90000000)) (<= latitude 90000000)) err-invalid-coordinates)
    (asserts! (and (>= longitude (- 180000000)) (<= longitude 180000000)) err-invalid-coordinates)
    
    (map-set observations observation-id {
      observer: tx-sender,
      species-id: species-id,
      latitude: latitude,
      longitude: longitude,
      observation-method: observation-method,
      photo-hash: photo-hash,
      notes: notes,
      verified: false,
      verifier: none,
      reward-paid: false,
      reward-amount: u0,
      timestamp: stacks-block-height,
      verified-at: u0
    })
    
    (map-set observers tx-sender (merge observer-data {
      total-observations: (+ (get total-observations observer-data) u1)
    }))
    
    (var-set observation-nonce observation-id)
    (ok observation-id)
  )
)

;; Verify an observation and distribute reward (admin or verifier)
(define-public (verify-observation (observation-id uint) (approved bool))
  (let
    (
      (observation-data (unwrap! (map-get? observations observation-id) err-not-found))
      (observer-data (unwrap! (map-get? observers (get observer observation-data)) err-not-found))
      (species-data (unwrap! (map-get? species (get species-id observation-data)) err-not-found))
      (reward-amount (get reward-amount species-data))
      (available-pool (get-reward-pool (get species-id observation-data)))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (not (get verified observation-data)) err-already-verified)
    
    (if approved
      (begin
        (asserts! (>= available-pool reward-amount) err-insufficient-funds)
        
        ;; Update observation as verified and paid
        (map-set observations observation-id (merge observation-data {
          verified: true,
          verifier: (some tx-sender),
          reward-paid: true,
          reward-amount: reward-amount,
          verified-at: stacks-block-height
        }))
        
        ;; Update observer stats and reputation
        (map-set observers (get observer observation-data) (merge observer-data {
          verified-observations: (+ (get verified-observations observer-data) u1),
          total-rewards-earned: (+ (get total-rewards-earned observer-data) reward-amount),
          reputation-score: (if (< (get reputation-score observer-data) u100)
            (+ (get reputation-score observer-data) u1)
            u100
          )
        }))
        
        ;; Update species stats
        (map-set species (get species-id observation-data) (merge species-data {
          total-observations: (+ (get total-observations species-data) u1)
        }))
        
        ;; Deduct from reward pool
        (map-set reward-pools (get species-id observation-data) (- available-pool reward-amount))
        
        ;; Update total rewards distributed
        (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) reward-amount))
        
        (ok true)
      )
      (begin
        ;; Rejected - decrease reputation slightly
        (map-set observations observation-id (merge observation-data {
          verified: true,
          verifier: (some tx-sender),
          verified-at: stacks-block-height
        }))
        
        (map-set observers (get observer observation-data) (merge observer-data {
          reputation-score: (if (> (get reputation-score observer-data) u5)
            (- (get reputation-score observer-data) u5)
            u0
          )
        }))
        
        (ok false)
      )
    )
  )
)

;; Add funds to species reward pool (admin or donors)
(define-public (fund-reward-pool (species-id uint) (amount uint))
  (let
    (
      (species-data (unwrap! (map-get? species species-id) err-not-found))
      (current-pool (get-reward-pool species-id))
    )
    (asserts! (> amount u0) err-invalid-data)
    
    (map-set reward-pools species-id (+ current-pool amount))
    (ok true)
  )
)

;; Toggle observer status (admin only)
(define-public (toggle-observer-status (observer-address principal))
  (let
    (
      (observer-data (unwrap! (map-get? observers observer-address) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (ok (map-set observers observer-address (merge observer-data {
      active: (not (get active observer-data))
    })))
  )
)

;; Toggle species status (admin only)
(define-public (toggle-species-status (species-id uint))
  (let
    (
      (species-data (unwrap! (map-get? species species-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (ok (map-set species species-id (merge species-data {
      active: (not (get active species-data))
    })))
  )
)

;; Update species reward amount (admin only)
(define-public (update-species-reward (species-id uint) (new-reward uint))
  (let
    (
      (species-data (unwrap! (map-get? species species-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> new-reward u0) err-invalid-data)
    
    (ok (map-set species species-id (merge species-data {
      reward-amount: new-reward
    })))
  )
)

;; Register conservation zone (admin only)
(define-public (register-conservation-zone
  (zone-id uint)
  (zone-name (string-ascii 100))
  (min-lat int)
  (max-lat int)
  (min-lon int)
  (max-lon int))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (ok (map-set conservation-zones zone-id {
      zone-name: zone-name,
      min-latitude: min-lat,
      max-latitude: max-lat,
      min-longitude: min-lon,
      max-longitude: max-lon,
      active: true
    }))
  )
)

;; Update minimum reputation score (admin only)
(define-public (update-min-reputation (new-minimum uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-minimum u100) err-invalid-data)
    (var-set min-reputation-score new-minimum)
    (ok true)
  )
)
