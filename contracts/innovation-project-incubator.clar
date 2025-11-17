;; Innovation Project Incubator
;; Community innovation platform for inventors and maker projects

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-inactive (err u105))

;; Data Variables
(define-data-var project-nonce uint u0)
(define-data-var challenge-nonce uint u0)
(define-data-var resource-nonce uint u0)

;; Data Maps

;; Innovation projects
(define-map projects
    uint
    {
        inventor: principal,
        title: (string-ascii 100),
        description: (string-ascii 500),
        category: (string-ascii 50),
        funding-goal: uint,
        funding-received: uint,
        status: (string-ascii 20),
        collaborators: uint,
        created-at: uint
    }
)

;; Project collaborators
(define-map collaborators
    {project-id: uint, collaborator: principal}
    {
        role: (string-ascii 50),
        joined-at: uint,
        contributions: uint
    }
)

;; Community challenges
(define-map challenges
    uint
    {
        proposer: principal,
        title: (string-ascii 100),
        description: (string-ascii 500),
        category: (string-ascii 50),
        bounty: uint,
        solutions: uint,
        solved: bool,
        created-at: uint
    }
)

;; Challenge solutions
(define-map solutions
    {challenge-id: uint, solver: principal}
    {
        project-id: uint,
        description: (string-ascii 300),
        submitted-at: uint,
        selected: bool
    }
)

;; Maker resources
(define-map resources
    uint
    {
        owner: principal,
        name: (string-ascii 100),
        resource-type: (string-ascii 50),
        availability: bool,
        usage-cost: uint,
        bookings: uint
    }
)

;; Resource bookings
(define-map bookings
    {resource-id: uint, user: principal, booking-date: uint}
    {
        duration: uint,
        purpose: (string-ascii 200),
        completed: bool
    }
)

;; Inventor profiles
(define-map inventors
    principal
    {
        projects-created: uint,
        projects-collaborated: uint,
        challenges-solved: uint,
        reputation: uint,
        joined-at: uint
    }
)

;; Read-only functions

(define-read-only (get-project (project-id uint))
    (map-get? projects project-id)
)

(define-read-only (get-challenge (challenge-id uint))
    (map-get? challenges challenge-id)
)

(define-read-only (get-resource (resource-id uint))
    (map-get? resources resource-id)
)

(define-read-only (get-inventor (inventor principal))
    (map-get? inventors inventor)
)

(define-read-only (get-collaborator (project-id uint) (collaborator principal))
    (map-get? collaborators {project-id: project-id, collaborator: collaborator})
)

(define-read-only (get-solution (challenge-id uint) (solver principal))
    (map-get? solutions {challenge-id: challenge-id, solver: solver})
)

;; Public functions

;; Create innovation project
(define-public (create-project
    (title (string-ascii 100))
    (description (string-ascii 500))
    (category (string-ascii 50))
    (funding-goal uint))
    (let
        (
            (project-id (+ (var-get project-nonce) u1))
            (inventor tx-sender)
        )
        (asserts! (> (len title) u0) err-invalid-input)
        
        (map-set projects project-id {
            inventor: inventor,
            title: title,
            description: description,
            category: category,
            funding-goal: funding-goal,
            funding-received: u0,
            status: "active",
            collaborators: u0,
            created-at: stacks-block-height
        })
        
        (match (map-get? inventors inventor)
            inventor-data
                (map-set inventors inventor
                    (merge inventor-data
                        {projects-created: (+ (get projects-created inventor-data) u1)}))
            (map-set inventors inventor {
                projects-created: u1,
                projects-collaborated: u0,
                challenges-solved: u0,
                reputation: u50,
                joined-at: stacks-block-height
            })
        )
        
        (var-set project-nonce project-id)
        (ok project-id)
    )
)

;; Join project as collaborator
(define-public (join-project (project-id uint) (role (string-ascii 50)))
    (let
        (
            (collaborator tx-sender)
        )
        (match (map-get? projects project-id)
            project-data
                (begin
                    (asserts! (is-eq (get status project-data) "active") err-inactive)
                    (asserts! (is-none (map-get? collaborators {project-id: project-id, collaborator: collaborator})) err-already-exists)
                    
                    (map-set collaborators {project-id: project-id, collaborator: collaborator} {
                        role: role,
                        joined-at: stacks-block-height,
                        contributions: u0
                    })
                    
                    (map-set projects project-id
                        (merge project-data
                            {collaborators: (+ (get collaborators project-data) u1)}))
                    
                    (match (map-get? inventors collaborator)
                        inventor-data
                            (begin
                                (map-set inventors collaborator
                                    (merge inventor-data
                                        {projects-collaborated: (+ (get projects-collaborated inventor-data) u1)}))
                                true)
                        (begin
                            (map-set inventors collaborator {
                                projects-created: u0,
                                projects-collaborated: u1,
                                challenges-solved: u0,
                                reputation: u50,
                                joined-at: stacks-block-height
                            })
                            true)
                    )
                    
                    (ok true)
                )
            err-not-found
        )
    )
)

;; Create community challenge
(define-public (create-challenge
    (title (string-ascii 100))
    (description (string-ascii 500))
    (category (string-ascii 50))
    (bounty uint))
    (let
        (
            (challenge-id (+ (var-get challenge-nonce) u1))
            (proposer tx-sender)
        )
        (asserts! (> (len title) u0) err-invalid-input)
        
        (map-set challenges challenge-id {
            proposer: proposer,
            title: title,
            description: description,
            category: category,
            bounty: bounty,
            solutions: u0,
            solved: false,
            created-at: stacks-block-height
        })
        
        (var-set challenge-nonce challenge-id)
        (ok challenge-id)
    )
)

;; Submit solution to challenge
(define-public (submit-solution
    (challenge-id uint)
    (project-id uint)
    (description (string-ascii 300)))
    (let
        (
            (solver tx-sender)
        )
        (match (map-get? challenges challenge-id)
            challenge-data
                (begin
                    (asserts! (not (get solved challenge-data)) err-inactive)
                    (asserts! (is-none (map-get? solutions {challenge-id: challenge-id, solver: solver})) err-already-exists)
                    
                    (map-set solutions {challenge-id: challenge-id, solver: solver} {
                        project-id: project-id,
                        description: description,
                        submitted-at: stacks-block-height,
                        selected: false
                    })
                    
                    (map-set challenges challenge-id
                        (merge challenge-data
                            {solutions: (+ (get solutions challenge-data) u1)}))
                    
                    (ok true)
                )
            err-not-found
        )
    )
)

;; Add maker resource
(define-public (add-resource
    (name (string-ascii 100))
    (resource-type (string-ascii 50))
    (usage-cost uint))
    (let
        (
            (resource-id (+ (var-get resource-nonce) u1))
            (owner tx-sender)
        )
        (asserts! (> (len name) u0) err-invalid-input)
        
        (map-set resources resource-id {
            owner: owner,
            name: name,
            resource-type: resource-type,
            availability: true,
            usage-cost: usage-cost,
            bookings: u0
        })
        
        (var-set resource-nonce resource-id)
        (ok resource-id)
    )
)

;; Book resource
(define-public (book-resource
    (resource-id uint)
    (duration uint)
    (purpose (string-ascii 200)))
    (let
        (
            (user tx-sender)
        )
        (match (map-get? resources resource-id)
            resource-data
                (begin
                    (asserts! (get availability resource-data) err-inactive)
                    
                    (map-set bookings {resource-id: resource-id, user: user, booking-date: stacks-block-height} {
                        duration: duration,
                        purpose: purpose,
                        completed: false
                    })
                    
                    (map-set resources resource-id
                        (merge resource-data
                            {bookings: (+ (get bookings resource-data) u1)}))
                    
                    (ok true)
                )
            err-not-found
        )
    )
)

;; Update project status
(define-public (update-project-status (project-id uint) (status (string-ascii 20)))
    (match (map-get? projects project-id)
        project-data
            (begin
                (asserts! (is-eq tx-sender (get inventor project-data)) err-unauthorized)
                (ok (map-set projects project-id
                    (merge project-data {status: status})))
            )
        err-not-found
    )
)

;; Select winning solution
(define-public (select-solution (challenge-id uint) (solver principal))
    (match (map-get? challenges challenge-id)
        challenge-data
            (begin
                (asserts! (is-eq tx-sender (get proposer challenge-data)) err-unauthorized)
                
                (match (map-get? solutions {challenge-id: challenge-id, solver: solver})
                    solution-data
                        (begin
                            (map-set solutions {challenge-id: challenge-id, solver: solver}
                                (merge solution-data {selected: true}))
                            
                            (map-set challenges challenge-id
                                (merge challenge-data {solved: true}))
                            
                            (match (map-get? inventors solver)
                                inventor-data
                                    (begin
                                        (map-set inventors solver
                                            (merge inventor-data
                                                {challenges-solved: (+ (get challenges-solved inventor-data) u1),
                                                 reputation: (+ (get reputation inventor-data) u10)}))
                                        true)
                                true
                            )
                            
                            (ok true)
                        )
                    err-not-found
                )
            )
        err-not-found
    )
)
