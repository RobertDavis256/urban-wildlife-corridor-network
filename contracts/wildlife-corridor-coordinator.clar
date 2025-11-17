;; Wildlife Corridor Coordinator Smart Contract
;; Manages urban wildlife corridors, habitat connectivity, and biodiversity conservation

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-invalid-input (err u105))
(define-constant err-not-active (err u106))

;; Data Variables
(define-data-var corridor-id-nonce uint u0)
(define-data-var habitat-id-nonce uint u0)
(define-data-var observation-id-nonce uint u0)
(define-data-var project-id-nonce uint u0)
(define-data-var volunteer-id-nonce uint u0)

;; Corridor status types
(define-constant status-planned u1)
(define-constant status-in-progress u2)
(define-constant status-completed u3)
(define-constant status-monitored u4)

;; Corridor types
(define-constant type-green u1)
(define-constant type-blue u2)
(define-constant type-aerial u3)
(define-constant type-underground u4)
(define-constant type-mixed u5)

;; Data Maps

;; Wildlife corridor registry
(define-map corridors
    { corridor-id: uint }
    {
        corridor-name: (string-ascii 200),
        corridor-type: uint,
        start-location: (string-ascii 200),
        end-location: (string-ascii 200),
        length-meters: uint,
        status: uint,
        connectivity-score: uint,
        species-supported: (list 10 (string-ascii 50)),
        coordinator: principal,
        created-at: uint,
        last-updated: uint
    }
)

;; Habitat areas
(define-map habitats
    { habitat-id: uint }
    {
        habitat-name: (string-ascii 200),
        location: (string-ascii 200),
        area-sqmeters: uint,
        habitat-type: (string-ascii 100),
        quality-score: uint,
        connected-corridors: (list 10 uint),
        restoration-status: (string-ascii 50),
        manager: principal,
        registered-at: uint
    }
)

;; Wildlife observations
(define-map observations
    { observation-id: uint }
    {
        species: (string-ascii 100),
        corridor-id: (optional uint),
        habitat-id: (optional uint),
        location: (string-ascii 200),
        observation-date: uint,
        observer: principal,
        count: uint,
        notes: (string-ascii 500),
        verified: bool
    }
)

;; Conservation projects
(define-map conservation-projects
    { project-id: uint }
    {
        project-name: (string-ascii 200),
        description: (string-ascii 500),
        target-corridors: (list 5 uint),
        target-habitats: (list 5 uint),
        status: uint,
        budget: uint,
        coordinator: principal,
        volunteers-needed: uint,
        volunteers-registered: uint,
        start-date: uint,
        completion-date: (optional uint)
    }
)

;; Volunteer registry
(define-map volunteers
    { volunteer-id: uint }
    {
        volunteer-address: principal,
        registered-projects: (list 10 uint),
        hours-contributed: uint,
        observations-submitted: uint,
        active: bool,
        joined-at: uint
    }
)

;; Volunteer address lookup
(define-map volunteer-address-to-id
    { volunteer-address: principal }
    { volunteer-id: uint }
)

;; Biodiversity metrics
(define-map biodiversity-metrics
    { corridor-id: uint, period: uint }
    {
        species-count: uint,
        observation-count: uint,
        diversity-index: uint,
        population-trend: (string-ascii 50)
    }
)

;; Read-only functions

(define-read-only (get-corridor (corridor-id uint))
    (map-get? corridors { corridor-id: corridor-id })
)

(define-read-only (get-habitat (habitat-id uint))
    (map-get? habitats { habitat-id: habitat-id })
)

(define-read-only (get-observation (observation-id uint))
    (map-get? observations { observation-id: observation-id })
)

(define-read-only (get-project (project-id uint))
    (map-get? conservation-projects { project-id: project-id })
)

(define-read-only (get-volunteer (volunteer-id uint))
    (map-get? volunteers { volunteer-id: volunteer-id })
)

(define-read-only (get-volunteer-by-address (volunteer-address principal))
    (match (map-get? volunteer-address-to-id { volunteer-address: volunteer-address })
        entry (map-get? volunteers { volunteer-id: (get volunteer-id entry) })
        none
    )
)

(define-read-only (get-biodiversity-metrics (corridor-id uint) (period uint))
    (map-get? biodiversity-metrics { corridor-id: corridor-id, period: period })
)

(define-read-only (get-current-corridor-nonce)
    (var-get corridor-id-nonce)
)

(define-read-only (get-current-habitat-nonce)
    (var-get habitat-id-nonce)
)

(define-read-only (get-current-observation-nonce)
    (var-get observation-id-nonce)
)

;; Public functions

;; Create new wildlife corridor
(define-public (create-corridor
    (corridor-name (string-ascii 200))
    (corridor-type uint)
    (start-location (string-ascii 200))
    (end-location (string-ascii 200))
    (length-meters uint)
    (species-supported (list 10 (string-ascii 50))))
    (let
        (
            (new-corridor-id (+ (var-get corridor-id-nonce) u1))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= corridor-type type-mixed) err-invalid-input)
        (asserts! (> length-meters u0) err-invalid-input)
        
        (map-set corridors
            { corridor-id: new-corridor-id }
            {
                corridor-name: corridor-name,
                corridor-type: corridor-type,
                start-location: start-location,
                end-location: end-location,
                length-meters: length-meters,
                status: status-planned,
                connectivity-score: u0,
                species-supported: species-supported,
                coordinator: tx-sender,
                created-at: stacks-block-height,
                last-updated: stacks-block-height
            }
        )
        
        (var-set corridor-id-nonce new-corridor-id)
        (ok new-corridor-id)
    )
)

;; Update corridor status
(define-public (update-corridor-status (corridor-id uint) (new-status uint))
    (let
        (
            (corridor (unwrap! (map-get? corridors { corridor-id: corridor-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get coordinator corridor)) err-unauthorized)
        (asserts! (<= new-status status-monitored) err-invalid-status)
        
        (map-set corridors
            { corridor-id: corridor-id }
            (merge corridor {
                status: new-status,
                last-updated: stacks-block-height
            })
        )
        (ok true)
    )
)

;; Update corridor connectivity score
(define-public (update-connectivity-score (corridor-id uint) (score uint))
    (let
        (
            (corridor (unwrap! (map-get? corridors { corridor-id: corridor-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= score u100) err-invalid-input)
        
        (map-set corridors
            { corridor-id: corridor-id }
            (merge corridor {
                connectivity-score: score,
                last-updated: stacks-block-height
            })
        )
        (ok true)
    )
)

;; Register new habitat
(define-public (register-habitat
    (habitat-name (string-ascii 200))
    (location (string-ascii 200))
    (area-sqmeters uint)
    (habitat-type (string-ascii 100))
    (connected-corridors (list 10 uint)))
    (let
        (
            (new-habitat-id (+ (var-get habitat-id-nonce) u1))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> area-sqmeters u0) err-invalid-input)
        
        (map-set habitats
            { habitat-id: new-habitat-id }
            {
                habitat-name: habitat-name,
                location: location,
                area-sqmeters: area-sqmeters,
                habitat-type: habitat-type,
                quality-score: u0,
                connected-corridors: connected-corridors,
                restoration-status: "not-started",
                manager: tx-sender,
                registered-at: stacks-block-height
            }
        )
        
        (var-set habitat-id-nonce new-habitat-id)
        (ok new-habitat-id)
    )
)

;; Update habitat quality score
(define-public (update-habitat-quality (habitat-id uint) (quality-score uint))
    (let
        (
            (habitat (unwrap! (map-get? habitats { habitat-id: habitat-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get manager habitat)) err-unauthorized)
        (asserts! (<= quality-score u100) err-invalid-input)
        
        (map-set habitats
            { habitat-id: habitat-id }
            (merge habitat { quality-score: quality-score })
        )
        (ok true)
    )
)

;; Update habitat restoration status
(define-public (update-restoration-status
    (habitat-id uint)
    (status (string-ascii 50)))
    (let
        (
            (habitat (unwrap! (map-get? habitats { habitat-id: habitat-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get manager habitat)) err-unauthorized)
        
        (map-set habitats
            { habitat-id: habitat-id }
            (merge habitat { restoration-status: status })
        )
        (ok true)
    )
)

;; Submit wildlife observation
(define-public (submit-observation
    (species (string-ascii 100))
    (corridor-id (optional uint))
    (habitat-id (optional uint))
    (location (string-ascii 200))
    (count uint)
    (notes (string-ascii 500)))
    (let
        (
            (new-observation-id (+ (var-get observation-id-nonce) u1))
        )
        (asserts! (> count u0) err-invalid-input)
        
        (map-set observations
            { observation-id: new-observation-id }
            {
                species: species,
                corridor-id: corridor-id,
                habitat-id: habitat-id,
                location: location,
                observation-date: stacks-block-height,
                observer: tx-sender,
                count: count,
                notes: notes,
                verified: false
            }
        )
        
        (var-set observation-id-nonce new-observation-id)
        (ok new-observation-id)
    )
)

;; Verify observation
(define-public (verify-observation (observation-id uint))
    (let
        (
            (observation (unwrap! (map-get? observations { observation-id: observation-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set observations
            { observation-id: observation-id }
            (merge observation { verified: true })
        )
        (ok true)
    )
)

;; Create conservation project
(define-public (create-conservation-project
    (project-name (string-ascii 200))
    (description (string-ascii 500))
    (target-corridors (list 5 uint))
    (target-habitats (list 5 uint))
    (budget uint)
    (volunteers-needed uint))
    (let
        (
            (new-project-id (+ (var-get project-id-nonce) u1))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set conservation-projects
            { project-id: new-project-id }
            {
                project-name: project-name,
                description: description,
                target-corridors: target-corridors,
                target-habitats: target-habitats,
                status: status-planned,
                budget: budget,
                coordinator: tx-sender,
                volunteers-needed: volunteers-needed,
                volunteers-registered: u0,
                start-date: stacks-block-height,
                completion-date: none
            }
        )
        
        (var-set project-id-nonce new-project-id)
        (ok new-project-id)
    )
)

;; Update project status
(define-public (update-project-status (project-id uint) (new-status uint))
    (let
        (
            (project (unwrap! (map-get? conservation-projects { project-id: project-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get coordinator project)) err-unauthorized)
        (asserts! (<= new-status status-monitored) err-invalid-status)
        
        (map-set conservation-projects
            { project-id: project-id }
            (merge project { status: new-status })
        )
        (ok true)
    )
)

;; Complete project
(define-public (complete-project (project-id uint))
    (let
        (
            (project (unwrap! (map-get? conservation-projects { project-id: project-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get coordinator project)) err-unauthorized)
        
        (map-set conservation-projects
            { project-id: project-id }
            (merge project {
                status: status-completed,
                completion-date: (some stacks-block-height)
            })
        )
        (ok true)
    )
)

;; Register volunteer
(define-public (register-volunteer)
    (let
        (
            (new-volunteer-id (+ (var-get volunteer-id-nonce) u1))
        )
        (asserts! (is-none (map-get? volunteer-address-to-id { volunteer-address: tx-sender })) err-already-exists)
        
        (map-set volunteers
            { volunteer-id: new-volunteer-id }
            {
                volunteer-address: tx-sender,
                registered-projects: (list),
                hours-contributed: u0,
                observations-submitted: u0,
                active: true,
                joined-at: stacks-block-height
            }
        )
        
        (map-set volunteer-address-to-id
            { volunteer-address: tx-sender }
            { volunteer-id: new-volunteer-id }
        )
        
        (var-set volunteer-id-nonce new-volunteer-id)
        (ok new-volunteer-id)
    )
)

;; Join conservation project as volunteer
(define-public (join-project (project-id uint) (volunteer-id uint))
    (let
        (
            (project (unwrap! (map-get? conservation-projects { project-id: project-id }) err-not-found))
            (volunteer (unwrap! (map-get? volunteers { volunteer-id: volunteer-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get volunteer-address volunteer)) err-unauthorized)
        (asserts! (get active volunteer) err-not-active)
        
        (map-set conservation-projects
            { project-id: project-id }
            (merge project {
                volunteers-registered: (+ (get volunteers-registered project) u1)
            })
        )
        (ok true)
    )
)

;; Update volunteer hours
(define-public (update-volunteer-hours (volunteer-id uint) (hours uint))
    (let
        (
            (volunteer (unwrap! (map-get? volunteers { volunteer-id: volunteer-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set volunteers
            { volunteer-id: volunteer-id }
            (merge volunteer {
                hours-contributed: (+ (get hours-contributed volunteer) hours)
            })
        )
        (ok true)
    )
)

;; Record biodiversity metrics
(define-public (record-biodiversity-metrics
    (corridor-id uint)
    (period uint)
    (species-count uint)
    (observation-count uint)
    (diversity-index uint)
    (population-trend (string-ascii 50)))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set biodiversity-metrics
            { corridor-id: corridor-id, period: period }
            {
                species-count: species-count,
                observation-count: observation-count,
                diversity-index: diversity-index,
                population-trend: population-trend
            }
        )
        (ok true)
    )
)

