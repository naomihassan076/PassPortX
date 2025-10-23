;; PassPortX - Borderless Passport System
;; A decentralized identification system for global digital identity management

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-PASSPORT-EXISTS (err u101))
(define-constant ERR-PASSPORT-NOT-FOUND (err u102))
(define-constant ERR-INVALID-STATUS (err u103))
(define-constant ERR-DOCUMENT-NOT-FOUND (err u104))
(define-constant ERR-INVALID-VERIFICATION-LEVEL (err u105))
(define-constant ERR-INSUFFICIENT-REPUTATION (err u106))
(define-constant ERR-PASSPORT-SUSPENDED (err u107))
(define-constant ERR-EMERGENCY-LOCKED (err u108))
(define-constant ERR-INVALID-BIOMETRIC (err u109))
(define-constant ERR-VERIFICATION-FAILED (err u110))

;; Status constants
(define-constant STATUS-ACTIVE u1)
(define-constant STATUS-PENDING u2)
(define-constant STATUS-SUSPENDED u3)
(define-constant STATUS-REVOKED u4)
(define-constant STATUS-EMERGENCY-LOCKED u5)

;; Verification levels
(define-constant VERIFICATION-BASIC u1)
(define-constant VERIFICATION-ENHANCED u2)
(define-constant VERIFICATION-PREMIUM u3)

;; Data Variables
(define-data-var passport-counter uint u0)
(define-data-var verification-fee uint u100)
(define-data-var contract-paused bool false)

;; Data Maps

;; Main passport registry
(define-map passports
    { passport-id: uint }
    {
        owner: principal,
        first-name: (string-ascii 50),
        last-name: (string-ascii 50),
        date-of-birth: (string-ascii 10),
        nationality: (string-ascii 30),
        passport-number: (string-ascii 20),
        issue-date: uint,
        expiry-date: uint,
        status: uint,
        verification-level: uint,
        reputation-score: uint,
        biometric-hash: (buff 32),
        created-at: uint,
        updated-at: uint
    }
)

;; Owner to passport ID mapping
(define-map owner-passports
    { owner: principal }
    { passport-id: uint }
)

;; Document storage
(define-map documents
    { passport-id: uint, document-type: (string-ascii 20) }
    {
        document-hash: (buff 32),
        ipfs-hash: (string-ascii 64),
        verified: bool,
        verifier: (optional principal),
        verification-date: (optional uint),
        expiry-date: (optional uint)
    }
)

;; Verification requests
(define-map verification-requests
    { request-id: uint }
    {
        passport-id: uint,
        requester: principal,
        verification-type: (string-ascii 30),
        status: (string-ascii 10),
        created-at: uint,
        processed-at: (optional uint),
        verifier: (optional principal)
    }
)

;; Verifier registry
(define-map authorized-verifiers
    { verifier: principal }
    {
        name: (string-ascii 100),
        verification-types: (list 10 (string-ascii 30)),
        reputation: uint,
        active: bool,
        registered-at: uint
    }
)

;; Emergency contacts
(define-map emergency-contacts
    { passport-id: uint }
    {
        contact-address: principal,
        relationship: (string-ascii 20),
        verification-required: bool
    }
)

;; Reputation tracking
(define-map reputation-events
    { passport-id: uint, event-id: uint }
    {
        event-type: (string-ascii 20),
        score-change: int,
        verifier: principal,
        timestamp: uint,
        details: (string-ascii 100)
    }
)

;; Read-only functions

;; Get passport by ID
(define-read-only (get-passport (passport-id uint))
    (map-get? passports { passport-id: passport-id })
)

;; Get passport by owner
(define-read-only (get-passport-by-owner (owner principal))
    (match (map-get? owner-passports { owner: owner })
        passport-map (get-passport (get passport-id passport-map))
        none
    )
)

;; Get document information
(define-read-only (get-document (passport-id uint) (document-type (string-ascii 20)))
    (map-get? documents { passport-id: passport-id, document-type: document-type })
)

;; Check if user has passport
(define-read-only (has-passport (owner principal))
    (is-some (map-get? owner-passports { owner: owner }))
)

;; Get passport status
(define-read-only (get-passport-status (passport-id uint))
    (match (get-passport passport-id)
        passport-data (ok (get status passport-data))
        ERR-PASSPORT-NOT-FOUND
    )
)

;; Get verification level
(define-read-only (get-verification-level (passport-id uint))
    (match (get-passport passport-id)
        passport-data (ok (get verification-level passport-data))
        ERR-PASSPORT-NOT-FOUND
    )
)

;; Get reputation score
(define-read-only (get-reputation-score (passport-id uint))
    (match (get-passport passport-id)
        passport-data (ok (get reputation-score passport-data))
        ERR-PASSPORT-NOT-FOUND
    )
)

;; Check if verifier is authorized
(define-read-only (is-authorized-verifier (verifier principal))
    (match (map-get? authorized-verifiers { verifier: verifier })
        verifier-data (get active verifier-data)
        false
    )
)

;; Get current passport counter
(define-read-only (get-passport-counter)
    (var-get passport-counter)
)

;; Check if contract is paused
(define-read-only (is-contract-paused)
    (var-get contract-paused)
)

;; Public functions

;; Create new passport
(define-public (create-passport
    (first-name (string-ascii 50))
    (last-name (string-ascii 50))
    (date-of-birth (string-ascii 10))
    (nationality (string-ascii 30))
    (passport-number (string-ascii 20))
    (expiry-date uint)
    (biometric-hash (buff 32))
)
    (let
        (
            (new-passport-id (+ (var-get passport-counter) u1))
            (current-time (+ u1000000 new-passport-id))
        )
        (asserts! (not (var-get contract-paused)) ERR-NOT-AUTHORIZED)
        (asserts! (not (has-passport tx-sender)) ERR-PASSPORT-EXISTS)
        
        ;; Create passport entry
        (map-set passports
            { passport-id: new-passport-id }
            {
                owner: tx-sender,
                first-name: first-name,
                last-name: last-name,
                date-of-birth: date-of-birth,
                nationality: nationality,
                passport-number: passport-number,
                issue-date: current-time,
                expiry-date: expiry-date,
                status: STATUS-PENDING,
                verification-level: VERIFICATION-BASIC,
                reputation-score: u100,
                biometric-hash: biometric-hash,
                created-at: current-time,
                updated-at: current-time
            }
        )
        
        ;; Map owner to passport
        (map-set owner-passports
            { owner: tx-sender }
            { passport-id: new-passport-id }
        )
        
        ;; Update counter
        (var-set passport-counter new-passport-id)
        
        (ok new-passport-id)
    )
)

;; Update passport status (admin only)
(define-public (update-passport-status (passport-id uint) (new-status uint))
    (let
        (
            (passport-data (unwrap! (get-passport passport-id) ERR-PASSPORT-NOT-FOUND))
            (current-time (+ u2000000 passport-id))
        )
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (asserts! (<= new-status STATUS-EMERGENCY-LOCKED) ERR-INVALID-STATUS)
        
        (map-set passports
            { passport-id: passport-id }
            (merge passport-data { status: new-status, updated-at: current-time })
        )
        
        (ok true)
    )
)

;; Add document to passport
(define-public (add-document
    (passport-id uint)
    (document-type (string-ascii 20))
    (document-hash (buff 32))
    (ipfs-hash (string-ascii 64))
    (expiry-date (optional uint))
)
    (let
        (
            (passport-data (unwrap! (get-passport passport-id) ERR-PASSPORT-NOT-FOUND))
        )
        (asserts! (is-eq (get owner passport-data) tx-sender) ERR-NOT-AUTHORIZED)
        (asserts! (not (is-eq (get status passport-data) STATUS-SUSPENDED)) ERR-PASSPORT-SUSPENDED)
        
        (map-set documents
            { passport-id: passport-id, document-type: document-type }
            {
                document-hash: document-hash,
                ipfs-hash: ipfs-hash,
                verified: false,
                verifier: none,
                verification-date: none,
                expiry-date: expiry-date
            }
        )
        
        (ok true)
    )
)

;; Verify document (authorized verifiers only)
(define-public (verify-document
    (passport-id uint)
    (document-type (string-ascii 20))
)
    (let
        (
            (document-data (unwrap! (get-document passport-id document-type) ERR-DOCUMENT-NOT-FOUND))
            (current-time (+ u3000000 passport-id))
        )
        (asserts! (is-authorized-verifier tx-sender) ERR-NOT-AUTHORIZED)
        
        (map-set documents
            { passport-id: passport-id, document-type: document-type }
            (merge document-data {
                verified: true,
                verifier: (some tx-sender),
                verification-date: (some current-time)
            })
        )
        
        ;; Update reputation score
        (unwrap-panic (update-reputation-score passport-id 10))
        
        (ok true)
    )
)

;; Register as authorized verifier (admin only)
(define-public (register-verifier
    (verifier principal)
    (name (string-ascii 100))
    (verification-types (list 10 (string-ascii 30)))
)
    (let
        (
            (current-time (+ u4000000 (var-get passport-counter)))
        )
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        
        (map-set authorized-verifiers
            { verifier: verifier }
            {
                name: name,
                verification-types: verification-types,
                reputation: u100,
                active: true,
                registered-at: current-time
            }
        )
        
        (ok true)
    )
)

;; Update reputation score (internal function)
(define-private (update-reputation-score (passport-id uint) (score-change int))
    (let
        (
            (passport-data (unwrap! (get-passport passport-id) ERR-PASSPORT-NOT-FOUND))
            (current-score (get reputation-score passport-data))
            (new-score (if (> score-change 0)
                          (+ current-score (to-uint score-change))
                          (if (>= current-score (to-uint (- score-change)))
                              (- current-score (to-uint (- score-change)))
                              u0)))
            (current-time (+ u5000000 passport-id))
        )
        
        (map-set passports
            { passport-id: passport-id }
            (merge passport-data { reputation-score: new-score, updated-at: current-time })
        )
        
        (ok new-score)
    )
)

;; Emergency lock passport
(define-public (emergency-lock (passport-id uint))
    (let
        (
            (passport-data (unwrap! (get-passport passport-id) ERR-PASSPORT-NOT-FOUND))
            (emergency-contact (map-get? emergency-contacts { passport-id: passport-id }))
        )
        (asserts! (or 
                   (is-eq (get owner passport-data) tx-sender)
                   (match emergency-contact
                       contact-data (is-eq (get contact-address contact-data) tx-sender)
                       false))
               ERR-NOT-AUTHORIZED)
        
        (unwrap-panic (update-passport-status passport-id STATUS-EMERGENCY-LOCKED))
        
        (ok true)
    )
)

;; Set emergency contact
(define-public (set-emergency-contact
    (passport-id uint)
    (contact-address principal)
    (relationship (string-ascii 20))
)
    (let
        (
            (passport-data (unwrap! (get-passport passport-id) ERR-PASSPORT-NOT-FOUND))
        )
        (asserts! (is-eq (get owner passport-data) tx-sender) ERR-NOT-AUTHORIZED)
        
        (map-set emergency-contacts
            { passport-id: passport-id }
            {
                contact-address: contact-address,
                relationship: relationship,
                verification-required: true
            }
        )
        
        (ok true)
    )
)

;; Upgrade verification level (requires higher reputation)
(define-public (upgrade-verification-level (passport-id uint) (new-level uint))
    (let
        (
            (passport-data (unwrap! (get-passport passport-id) ERR-PASSPORT-NOT-FOUND))
            (current-reputation (get reputation-score passport-data))
            (required-reputation (if (is-eq new-level VERIFICATION-ENHANCED) u200 u500))
        )
        (asserts! (is-eq (get owner passport-data) tx-sender) ERR-NOT-AUTHORIZED)
        (asserts! (<= new-level VERIFICATION-PREMIUM) ERR-INVALID-VERIFICATION-LEVEL)
        (asserts! (>= current-reputation required-reputation) ERR-INSUFFICIENT-REPUTATION)
        
        (let
            (
                (current-time (+ u6000000 passport-id))
            )
            (map-set passports
                { passport-id: passport-id }
                (merge passport-data { 
                    verification-level: new-level, 
                    updated-at: current-time 
                })
            )
        )
        
        (ok true)
    )
)

;; Admin functions

;; Pause contract
(define-public (pause-contract)
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (var-set contract-paused true)
        (ok true)
    )
)

;; Resume contract
(define-public (resume-contract)
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (var-set contract-paused false)
        (ok true)
    )
)

;; Update verification fee
(define-public (set-verification-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (var-set verification-fee new-fee)
        (ok true)
    )
)

;; Get verification fee
(define-read-only (get-verification-fee)
    (var-get verification-fee)
)

