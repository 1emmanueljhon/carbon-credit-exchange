;; Credit Verification Smart Contract
;; Verify and mint carbon credits from approved projects

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u500))
(define-constant err-not-found (err u501))
(define-constant err-already-exists (err u502))
(define-constant err-invalid-parameters (err u503))
(define-constant err-unauthorized (err u504))
(define-constant err-project-not-approved (err u505))

;; data structures
(define-map carbon-projects uint {
    project-name: (string-ascii 100),
    project-owner: principal,
    project-type: (string-ascii 50),
    location: (string-ascii 100),
    verification-standard: (string-ascii 50),
    total-credits-authorized: uint,
    credits-minted: uint,
    credits-available: uint,
    verification-status: (string-ascii 20),
    verifier: (optional principal),
    created-at: uint,
    verified-at: (optional uint),
    expiry-date: uint
})

(define-map carbon-credits uint {
    project-id: uint,
    credit-id: (string-ascii 50),
    owner: principal,
    vintage-year: uint,
    verification-date: uint,
    co2-amount: uint,
    status: (string-ascii 20),
    retirement-reason: (optional (string-ascii 200)),
    retired-at: (optional uint),
    retired-by: (optional principal)
})

(define-map verifiers principal {
    verifier-name: (string-ascii 100),
    certification: (string-ascii 50),
    is-approved: bool,
    projects-verified: uint,
    reputation-score: uint,
    added-at: uint
})

;; data vars
(define-data-var next-project-id uint u1)
(define-data-var next-credit-id uint u1)
(define-data-var total-projects uint u0)
(define-data-var total-credits-minted uint u0)
(define-data-var total-credits-retired uint u0)
(define-data-var contract-active bool true)

;; private functions
(define-private (is-approved-verifier (verifier principal))
    (match (map-get? verifiers verifier)
        verifier-data (get is-approved verifier-data)
        false))

;; public functions
(define-public (submit-project (project-name (string-ascii 100)) (project-type (string-ascii 50))
                              (location (string-ascii 100)) (verification-standard (string-ascii 50))
                              (total-credits uint) (expiry-date uint))
    (let ((project-id (var-get next-project-id)))
        (asserts! (var-get contract-active) err-unauthorized)
        (asserts! (> total-credits u0) err-invalid-parameters)
        (asserts! (> expiry-date stacks-block-height) err-invalid-parameters)
        
        (map-set carbon-projects project-id {
            project-name: project-name,
            project-owner: tx-sender,
            project-type: project-type,
            location: location,
            verification-standard: verification-standard,
            total-credits-authorized: total-credits,
            credits-minted: u0,
            credits-available: u0,
            verification-status: "pending",
            verifier: none,
            created-at: stacks-block-height,
            verified-at: none,
            expiry-date: expiry-date
        })
        
        (var-set next-project-id (+ project-id u1))
        (var-set total-projects (+ (var-get total-projects) u1))
        (ok project-id)))

(define-public (mint-credits (project-id uint) (credit-id (string-ascii 50)) (vintage-year uint) (co2-amount uint))
    (let ((project-data (unwrap! (map-get? carbon-projects project-id) err-not-found))
          (new-credit-id (var-get next-credit-id)))
        
        (asserts! (is-eq tx-sender (get project-owner project-data)) err-unauthorized)
        (asserts! (is-eq (get verification-status project-data) "approved") err-project-not-approved)
        (asserts! (> co2-amount u0) err-invalid-parameters)
        
        (map-set carbon-credits new-credit-id {
            project-id: project-id,
            credit-id: credit-id,
            owner: tx-sender,
            vintage-year: vintage-year,
            verification-date: stacks-block-height,
            co2-amount: co2-amount,
            status: "active",
            retirement-reason: none,
            retired-at: none,
            retired-by: none
        })
        
        (var-set next-credit-id (+ new-credit-id u1))
        (var-set total-credits-minted (+ (var-get total-credits-minted) co2-amount))
        (ok new-credit-id)))

(define-public (retire-credits (credit-id uint) (reason (string-ascii 200)))
    (let ((credit-data (unwrap! (map-get? carbon-credits credit-id) err-not-found)))
        (asserts! (is-eq tx-sender (get owner credit-data)) err-unauthorized)
        (asserts! (is-eq (get status credit-data) "active") err-invalid-parameters)
        
        (map-set carbon-credits credit-id (merge credit-data {
            status: "retired",
            retirement-reason: (some reason),
            retired-at: (some stacks-block-height),
            retired-by: (some tx-sender)
        }))
        
        (var-set total-credits-retired (+ (var-get total-credits-retired) (get co2-amount credit-data)))
        (ok true)))

;; read-only functions
(define-read-only (get-project-details (project-id uint))
    (map-get? carbon-projects project-id))

(define-read-only (get-credit-details (credit-id uint))
    (map-get? carbon-credits credit-id))

(define-read-only (get-contract-stats)
    {
        total-projects: (var-get total-projects),
        total-credits-minted: (var-get total-credits-minted),
        total-credits-retired: (var-get total-credits-retired),
        contract-active: (var-get contract-active)
    })

