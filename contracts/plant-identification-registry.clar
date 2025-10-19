;; Plant Identification Registry Smart Contract
;; Catalog plant identification markers with species information, QR codes, and educational content

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_OWNER_ONLY (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_INPUT (err u103))
(define-constant ERR_UNAUTHORIZED (err u104))

;; Data Variables
(define-data-var next-plant-id uint u1)
(define-data-var registry-active bool true)
(define-data-var total-plants uint u0)
(define-data-var admin-count uint u1)

;; Data Maps
(define-map plant-records
  uint
  {
    species-name: (string-ascii 100),
    scientific-name: (string-ascii 100),
    family: (string-ascii 50),
    description: (string-ascii 500),
    location: (string-ascii 100),
    qr-code-hash: (string-ascii 64),
    image-url: (string-ascii 200),
    discovery-date: uint,
    discoverer: principal,
    status: (string-ascii 20),
    care-instructions: (string-ascii 300),
    bloom-season: (string-ascii 50),
    height-range: (string-ascii 30),
    sun-requirements: (string-ascii 30),
    water-needs: (string-ascii 30)
  }
)

(define-map plant-locations
  (string-ascii 100)
  (list 50 uint)
)

(define-map plant-families
  (string-ascii 50)
  (list 100 uint)
)

(define-map qr-code-registry
  (string-ascii 64)
  uint
)

(define-map user-contributions
  principal
  {
    plants-registered: uint,
    last-contribution: uint,
    reputation-score: uint,
    verified-contributor: bool
  }
)

(define-map admins principal bool)

;; Initialize contract owner as admin
(map-set admins CONTRACT_OWNER true)

;; Public Functions

;; Register a new plant species
(define-public (register-plant
  (species-name (string-ascii 100))
  (scientific-name (string-ascii 100))
  (family (string-ascii 50))
  (description (string-ascii 500))
  (location (string-ascii 100))
  (qr-code-hash (string-ascii 64))
  (image-url (string-ascii 200))
  (care-instructions (string-ascii 300))
  (bloom-season (string-ascii 50))
  (height-range (string-ascii 30))
  (sun-requirements (string-ascii 30))
  (water-needs (string-ascii 30))
)
  (let
    (
      (plant-id (var-get next-plant-id))
      (current-block-height stacks-block-height)
    )
    (asserts! (var-get registry-active) (err u105))
    (asserts! (> (len species-name) u0) ERR_INVALID_INPUT)
    (asserts! (> (len scientific-name) u0) ERR_INVALID_INPUT)
    (asserts! (is-none (map-get? qr-code-registry qr-code-hash)) ERR_ALREADY_EXISTS)
    
    ;; Store plant record
    (map-set plant-records plant-id
      {
        species-name: species-name,
        scientific-name: scientific-name,
        family: family,
        description: description,
        location: location,
        qr-code-hash: qr-code-hash,
        image-url: image-url,
        discovery-date: current-block-height,
        discoverer: tx-sender,
        status: "active",
        care-instructions: care-instructions,
        bloom-season: bloom-season,
        height-range: height-range,
        sun-requirements: sun-requirements,
        water-needs: water-needs
      }
    )
    
    ;; Update QR code registry
    (map-set qr-code-registry qr-code-hash plant-id)
    
    ;; Update location index
    (map-set plant-locations location
      (unwrap-panic (as-max-len?
        (append
          (default-to (list) (map-get? plant-locations location))
          plant-id
        ) u50
      ))
    )
    
    ;; Update family index
    (map-set plant-families family
      (unwrap-panic (as-max-len?
        (append
          (default-to (list) (map-get? plant-families family))
          plant-id
        ) u100
      ))
    )
    
    ;; Update user contributions
    (let
      (
        (current-contributions (default-to 
          { plants-registered: u0, last-contribution: u0, reputation-score: u0, verified-contributor: false }
          (map-get? user-contributions tx-sender)
        ))
      )
      (map-set user-contributions tx-sender
        (merge current-contributions
          {
            plants-registered: (+ (get plants-registered current-contributions) u1),
            last-contribution: current-block-height,
            reputation-score: (+ (get reputation-score current-contributions) u10)
          }
        )
      )
    )
    
    ;; Update counters
    (var-set next-plant-id (+ plant-id u1))
    (var-set total-plants (+ (var-get total-plants) u1))
    
    (print { event: "plant-registered", plant-id: plant-id, species: species-name, discoverer: tx-sender })
    (ok plant-id)
  )
)

;; Update plant information (only by discoverer or admin)
(define-public (update-plant-info
  (plant-id uint)
  (field (string-ascii 50))
  (value (string-ascii 500))
)
  (let
    (
      (plant-data (unwrap! (map-get? plant-records plant-id) ERR_NOT_FOUND))
      (is-discoverer (is-eq tx-sender (get discoverer plant-data)))
      (is-admin (default-to false (map-get? admins tx-sender)))
    )
    (asserts! (or is-discoverer is-admin) ERR_UNAUTHORIZED)
    (asserts! (var-get registry-active) (err u105))
    
    ;; Update specific field (simplified for demonstration)
    (if (is-eq field "description")
      (map-set plant-records plant-id (merge plant-data { description: value }))
      (if (is-eq field "care-instructions")
        (map-set plant-records plant-id (merge plant-data { care-instructions: (unwrap-panic (as-max-len? value u300)) }))
        (if (is-eq field "status")
          (map-set plant-records plant-id (merge plant-data { status: (unwrap-panic (as-max-len? value u20)) }))
          false
        )
      )
    )
    
    (print { event: "plant-updated", plant-id: plant-id, field: field, updater: tx-sender })
    (ok true)
  )
)

;; Add admin (only by existing admin)
(define-public (add-admin (new-admin principal))
  (begin
    (asserts! (default-to false (map-get? admins tx-sender)) ERR_OWNER_ONLY)
    (map-set admins new-admin true)
    (var-set admin-count (+ (var-get admin-count) u1))
    (print { event: "admin-added", admin: new-admin, added-by: tx-sender })
    (ok true)
  )
)

;; Toggle registry status (admin only)
(define-public (toggle-registry-status)
  (begin
    (asserts! (default-to false (map-get? admins tx-sender)) ERR_OWNER_ONLY)
    (var-set registry-active (not (var-get registry-active)))
    (print { event: "registry-status-toggled", active: (var-get registry-active), by: tx-sender })
    (ok (var-get registry-active))
  )
)

;; Verify contributor status (admin only)
(define-public (verify-contributor (contributor principal))
  (let
    (
      (current-data (default-to
        { plants-registered: u0, last-contribution: u0, reputation-score: u0, verified-contributor: false }
        (map-get? user-contributions contributor)
      ))
    )
    (asserts! (default-to false (map-get? admins tx-sender)) ERR_OWNER_ONLY)
    (map-set user-contributions contributor
      (merge current-data { verified-contributor: true, reputation-score: (+ (get reputation-score current-data) u50) })
    )
    (print { event: "contributor-verified", contributor: contributor, by: tx-sender })
    (ok true)
  )
)

;; Read-only Functions

;; Get plant by ID
(define-read-only (get-plant-by-id (plant-id uint))
  (map-get? plant-records plant-id)
)

;; Get plant by QR code hash
(define-read-only (get-plant-by-qr-code (qr-hash (string-ascii 64)))
  (match (map-get? qr-code-registry qr-hash)
    plant-id (map-get? plant-records plant-id)
    none
  )
)

;; Get plants by location
(define-read-only (get-plants-by-location (location (string-ascii 100)))
  (map-get? plant-locations location)
)

;; Get plants by family
(define-read-only (get-plants-by-family (family (string-ascii 50)))
  (map-get? plant-families family)
)

;; Get user contributions
(define-read-only (get-user-contributions (user principal))
  (map-get? user-contributions user)
)

;; Get registry statistics
(define-read-only (get-registry-stats)
  {
    total-plants: (var-get total-plants),
    next-plant-id: (var-get next-plant-id),
    registry-active: (var-get registry-active),
    admin-count: (var-get admin-count)
  }
)

;; Check if user is admin
(define-read-only (is-admin (user principal))
  (default-to false (map-get? admins user))
)

;; Get contract info
(define-read-only (get-contract-info)
  {
    name: "Plant Identification Registry",
    version: "1.0.0",
    owner: CONTRACT_OWNER,
    description: "Catalog plant identification markers with species information and QR codes"
  }
)

;; title: plant-identification-registry
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

