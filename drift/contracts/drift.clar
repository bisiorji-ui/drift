;; Drift Prime - Racing Metaverse Smart Contract
;; A physics-based racing platform with NFT vehicles and DNA-based breeding

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-insufficient-balance (err u102))
(define-constant err-vehicle-in-race (err u103))
(define-constant err-invalid-breed (err u104))
(define-constant err-race-not-active (err u105))

;; Data Variables
(define-data-var next-vehicle-id uint u1)
(define-data-var next-race-id uint u1)
(define-data-var drift-token-supply uint u0)
(define-data-var breeding-cost uint u1000000) ;; 1 DRIFT token (6 decimals)

;; Vehicle DNA structure (simplified genetics)
(define-map vehicle-dna uint {
    speed: uint,      ;; 1-100
    handling: uint,   ;; 1-100
    acceleration: uint, ;; 1-100
    durability: uint, ;; 1-100
    generation: uint  ;; breeding generation
})

;; Vehicle ownership and metadata
(define-map vehicle-owners uint principal)
(define-map vehicle-metadata uint {
    name: (string-ascii 50),
    created-at: uint,
    total-races: uint,
    wins: uint,
    staked: bool
})

;; User balances and stats
(define-map drift-balances principal uint)
(define-map user-stats principal {
    total-races: uint,
    wins: uint,
    total-earnings: uint
})

;; Racing system
(define-map active-races uint {
    creator: principal,
    entry-fee: uint,
    participants: (list 10 uint), ;; vehicle IDs
    started: bool,
    completed: bool
})

;; Staking system for races
(define-map staked-vehicles uint {
    race-id: uint,
    owner: principal,
    stake-amount: uint
})

;; Helper functions
(define-private (max-uint (a uint) (b uint))
    (if (> a b) a b))

(define-private (min-uint (a uint) (b uint))
    (if (< a b) a b))

;; Read-only functions
(define-read-only (get-vehicle-dna (vehicle-id uint))
    (map-get? vehicle-dna vehicle-id))

(define-read-only (get-vehicle-owner (vehicle-id uint))
    (map-get? vehicle-owners vehicle-id))

(define-read-only (get-vehicle-metadata (vehicle-id uint))
    (map-get? vehicle-metadata vehicle-id))

(define-read-only (get-drift-balance (user principal))
    (default-to u0 (map-get? drift-balances user)))

(define-read-only (get-user-stats (user principal))
    (map-get? user-stats user))

(define-read-only (get-race-info (race-id uint))
    (map-get? active-races race-id))

(define-read-only (is-vehicle-staked (vehicle-id uint))
    (is-some (map-get? staked-vehicles vehicle-id)))

;; Vehicle creation function
(define-public (create-vehicle (name (string-ascii 50)))
    (let (
        (vehicle-id (var-get next-vehicle-id))
        (random-seed (+ (unwrap-panic (get-block-info? time (- block-height u1))) vehicle-id))
    )
    ;; Generate random DNA based on block hash and vehicle ID
    (map-set vehicle-dna vehicle-id {
        speed: (+ u20 (mod random-seed u80)),
        handling: (+ u20 (mod (/ random-seed u2) u80)),
        acceleration: (+ u20 (mod (/ random-seed u3) u80)),
        durability: (+ u20 (mod (/ random-seed u4) u80)),
        generation: u1
    })
    
    (map-set vehicle-owners vehicle-id tx-sender)
    (map-set vehicle-metadata vehicle-id {
        name: name,
        created-at: block-height,
        total-races: u0,
        wins: u0,
        staked: false
    })
    
    (var-set next-vehicle-id (+ vehicle-id u1))
    (ok vehicle-id)))

;; Breeding function - combines DNA of two vehicles
(define-public (breed-vehicles (parent1-id uint) (parent2-id uint) (offspring-name (string-ascii 50)))
    (let (
        (parent1-owner (unwrap! (map-get? vehicle-owners parent1-id) err-not-found))
        (parent2-owner (unwrap! (map-get? vehicle-owners parent2-id) err-not-found))
        (parent1-dna (unwrap! (map-get? vehicle-dna parent1-id) err-not-found))
        (parent2-dna (unwrap! (map-get? vehicle-dna parent2-id) err-not-found))
        (user-balance (get-drift-balance tx-sender))
        (new-vehicle-id (var-get next-vehicle-id))
        (breeding-fee (var-get breeding-cost))
    )
    
    ;; Check if user owns at least one parent and has enough tokens
    (asserts! (or (is-eq parent1-owner tx-sender) (is-eq parent2-owner tx-sender)) err-owner-only)
    (asserts! (>= user-balance breeding-fee) err-insufficient-balance)
    (asserts! (not (is-vehicle-staked parent1-id)) err-vehicle-in-race)
    (asserts! (not (is-vehicle-staked parent2-id)) err-vehicle-in-race)
    
    ;; Deduct breeding cost
    (map-set drift-balances tx-sender (- user-balance breeding-fee))
    
    ;; Create offspring with averaged and mutated stats
    (let (
        (new-generation (+ u1 (max-uint (get generation parent1-dna) (get generation parent2-dna))))
        (mutation-factor (mod block-height u10))
    )
    (map-set vehicle-dna new-vehicle-id {
        speed: (min-uint u100 (+ (/ (+ (get speed parent1-dna) (get speed parent2-dna)) u2) mutation-factor)),
        handling: (min-uint u100 (+ (/ (+ (get handling parent1-dna) (get handling parent2-dna)) u2) mutation-factor)),
        acceleration: (min-uint u100 (+ (/ (+ (get acceleration parent1-dna) (get acceleration parent2-dna)) u2) mutation-factor)),
        durability: (min-uint u100 (+ (/ (+ (get durability parent1-dna) (get durability parent2-dna)) u2) mutation-factor)),
        generation: new-generation
    })
    
    (map-set vehicle-owners new-vehicle-id tx-sender)
    (map-set vehicle-metadata new-vehicle-id {
        name: offspring-name,
        created-at: block-height,
        total-races: u0,
        wins: u0,
        staked: false
    })
    
    (var-set next-vehicle-id (+ new-vehicle-id u1))
    (ok new-vehicle-id))))

;; Create a race
(define-public (create-race (entry-fee uint))
    (let ((race-id (var-get next-race-id)))
    (map-set active-races race-id {
        creator: tx-sender,
        entry-fee: entry-fee,
        participants: (list),
        started: false,
        completed: false
    })
    (var-set next-race-id (+ race-id u1))
    (ok race-id)))

;; Join a race with a vehicle
(define-public (join-race (race-id uint) (vehicle-id uint))
    (let (
        (race-info (unwrap! (map-get? active-races race-id) err-not-found))
        (vehicle-owner (unwrap! (map-get? vehicle-owners vehicle-id) err-not-found))
        (user-balance (get-drift-balance tx-sender))
        (entry-fee (get entry-fee race-info))
        (current-participants (get participants race-info))
    )
    
    ;; Verify ownership and conditions
    (asserts! (is-eq vehicle-owner tx-sender) err-owner-only)
    (asserts! (not (get started race-info)) err-race-not-active)
    (asserts! (>= user-balance entry-fee) err-insufficient-balance)
    (asserts! (not (is-vehicle-staked vehicle-id)) err-vehicle-in-race)
    
    ;; Deduct entry fee and stake vehicle
    (map-set drift-balances tx-sender (- user-balance entry-fee))
    (map-set staked-vehicles vehicle-id {
        race-id: race-id,
        owner: tx-sender,
        stake-amount: entry-fee
    })
    
    ;; Add vehicle to race participants
    (map-set active-races race-id 
        (merge race-info { participants: (unwrap-panic (as-max-len? (append current-participants vehicle-id) u10)) }))
    
    ;; Update vehicle metadata
    (let ((vehicle-meta (unwrap-panic (map-get? vehicle-metadata vehicle-id))))
        (map-set vehicle-metadata vehicle-id 
            (merge vehicle-meta { staked: true })))
    
    (ok true)))

;; Complete a race and distribute rewards
(define-public (complete-race (race-id uint) (winner-vehicle-id uint) (participants-list (list 10 uint)))
    (let (
        (race-info (unwrap! (map-get? active-races race-id) err-not-found))
        (total-prize-pool (* (len participants-list) (get entry-fee race-info)))
        (winner-reward (/ (* total-prize-pool u70) u100)) ;; 70% to winner
        (participation-reward (/ (* total-prize-pool u30) u100)) ;; 30% split among participants
    )
    
    ;; Only race creator or contract owner can complete race
    (asserts! (or (is-eq tx-sender (get creator race-info)) (is-eq tx-sender contract-owner)) err-owner-only)
    (asserts! (not (get completed race-info)) err-race-not-active)
    
    ;; Award winner
    (let ((winner-owner (unwrap! (map-get? vehicle-owners winner-vehicle-id) err-not-found)))
        (map-set drift-balances winner-owner 
            (+ (get-drift-balance winner-owner) winner-reward))
        
        ;; Update winner stats
        (let ((winner-vehicle-meta (unwrap-panic (map-get? vehicle-metadata winner-vehicle-id))))
            (map-set vehicle-metadata winner-vehicle-id {
                name: (get name winner-vehicle-meta),
                created-at: (get created-at winner-vehicle-meta),
                total-races: (+ (get total-races winner-vehicle-meta) u1),
                wins: (+ (get wins winner-vehicle-meta) u1),
                staked: false
            })))
    
    ;; Unstake all vehicles and update stats
    (map complete-race-cleanup participants-list)
    
    ;; Mark race as completed
    (map-set active-races race-id (merge race-info { completed: true }))
    
    (ok true)))

;; Helper function to cleanup after race
(define-private (complete-race-cleanup (vehicle-id uint))
    (let (
        (stake-info (map-get? staked-vehicles vehicle-id))
        (vehicle-meta (unwrap-panic (map-get? vehicle-metadata vehicle-id)))
    )
    (map-delete staked-vehicles vehicle-id)
    (map-set vehicle-metadata vehicle-id 
        (merge vehicle-meta { 
            total-races: (+ (get total-races vehicle-meta) u1),
            staked: false 
        }))))

;; Mint DRIFT tokens (only contract owner)
(define-public (mint-drift-tokens (recipient principal) (amount uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set drift-balances recipient (+ (get-drift-balance recipient) amount))
        (var-set drift-token-supply (+ (var-get drift-token-supply) amount))
        (ok true)))

;; Transfer DRIFT tokens
(define-public (transfer-drift (recipient principal) (amount uint))
    (let ((sender-balance (get-drift-balance tx-sender)))
        (asserts! (>= sender-balance amount) err-insufficient-balance)
        (map-set drift-balances tx-sender (- sender-balance amount))
        (map-set drift-balances recipient (+ (get-drift-balance recipient) amount))
        (ok true)))

;; Emergency unstake function (owner only)
(define-public (emergency-unstake (vehicle-id uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-delete staked-vehicles vehicle-id)
        (let ((vehicle-meta (unwrap-panic (map-get? vehicle-metadata vehicle-id))))
            (map-set vehicle-metadata vehicle-id 
                (merge vehicle-meta { staked: false })))
        (ok true)))