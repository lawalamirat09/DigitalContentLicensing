;; DigitalContentLicensing - Content Registry Contract
;; Registers original digital content with creator attribution and manages licensing

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_CONTENT_NOT_FOUND (err u404))
(define-constant ERR_CONTENT_ALREADY_EXISTS (err u403))
(define-constant ERR_INVALID_CONTENT_DATA (err u400))
(define-constant ERR_LICENSE_NOT_FOUND (err u405))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u406))
(define-constant ERR_LICENSE_EXPIRED (err u407))
(define-constant ERR_USAGE_EXCEEDED (err u408))

;; Data structures
(define-map digital-content
  { content-id: (string-ascii 64) }
  {
    creator: principal,
    title: (string-ascii 100),
    description: (string-ascii 200),
    content-type: (string-ascii 50),
    content-hash: (string-ascii 64),
    creation-date: uint,
    copyright-year: uint,
    tags: (list 10 (string-ascii 30)),
    price-per-license: uint,
    total-licenses-issued: uint,
    total-revenue: uint,
    status: (string-ascii 20)
  }
)

(define-map content-licenses
  { content-id: (string-ascii 64), license-id: uint }
  {
    licensee: principal,
    license-type: (string-ascii 30),
    start-date: uint,
    end-date: (optional uint),
    usage-limit: (optional uint),
    usage-count: uint,
    territory: (string-ascii 50),
    price-paid: uint,
    royalty-percentage: uint,
    status: (string-ascii 20)
  }
)

(define-map royalty-splits
  { content-id: (string-ascii 64) }
  {
    primary-creator: principal,
    primary-percentage: uint,
    collaborators: (list 5 { collaborator: principal, percentage: uint }),
    platform-fee: uint
  }
)

(define-map usage-records
  { content-id: (string-ascii 64), license-id: uint, usage-id: uint }
  {
    platform: (string-ascii 50),
    usage-date: uint,
    usage-type: (string-ascii 30),
    revenue-generated: uint,
    territory: (string-ascii 50),
    audience-reach: uint
  }
)

(define-map creator-profiles
  { creator: principal }
  {
    name: (string-ascii 100),
    bio: (string-ascii 200),
    verified: bool,
    registration-date: uint,
    total-content: uint,
    total-revenue: uint,
    reputation-score: uint
  }
)

(define-map license-templates
  { template-id: uint }
  {
    name: (string-ascii 50),
    description: (string-ascii 200),
    default-price: uint,
    default-duration: (optional uint),
    usage-rights: (list 10 (string-ascii 30)),
    restrictions: (list 10 (string-ascii 50)),
    royalty-percentage: uint
  }
)

;; Data variables
(define-data-var next-license-id uint u1)
(define-data-var next-usage-id uint u1)
(define-data-var next-template-id uint u1)
(define-data-var total-content uint u0)
(define-data-var total-revenue uint u0)
(define-data-var platform-fee-percentage uint u10) ;; 10%

;; Private functions
(define-private (is-content-creator (content-id (string-ascii 64)) (user principal))
  (match (map-get? digital-content { content-id: content-id })
    content-data (is-eq (get creator content-data) user)
    false
  )
)

(define-private (is-valid-license (content-id (string-ascii 64)) (license-id uint))
  (match (map-get? content-licenses { content-id: content-id, license-id: license-id })
    license-data 
      (and 
        (is-eq (get status license-data) "active")
        (match (get end-date license-data)
          end-date (<= stacks-block-height end-date)
          true
        )
      )
    false
  )
)

(define-private (calculate-royalty-payment (content-id (string-ascii 64)) (revenue uint))
  (match (map-get? royalty-splits { content-id: content-id })
    splits
      (let
        (
          (platform-fee (/ (* revenue (var-get platform-fee-percentage)) u100))
          (creator-share (/ (* (- revenue platform-fee) (get primary-percentage splits)) u100))
        )
        {
          platform-fee: platform-fee,
          creator-share: creator-share,
          remaining: (- revenue platform-fee creator-share)
        }
      )
    { platform-fee: u0, creator-share: revenue, remaining: u0 }
  )
)

(define-private (update-content-revenue (content-id (string-ascii 64)) (additional-revenue uint))
  (match (map-get? digital-content { content-id: content-id })
    content-data
      (map-set digital-content
        { content-id: content-id }
        (merge content-data {
          total-revenue: (+ (get total-revenue content-data) additional-revenue)
        })
      )
    false
  )
)

(define-private (increment-usage-count (content-id (string-ascii 64)) (license-id uint))
  (match (map-get? content-licenses { content-id: content-id, license-id: license-id })
    license-data
      (let
        (
          (new-count (+ (get usage-count license-data) u1))
          (usage-limit (get usage-limit license-data))
        )
        (asserts! (or (is-none usage-limit) (<= new-count (unwrap-panic usage-limit))) ERR_USAGE_EXCEEDED)
        (ok (map-set content-licenses
          { content-id: content-id, license-id: license-id }
          (merge license-data { usage-count: new-count })
        ))
      )
    ERR_LICENSE_NOT_FOUND
  )
)

;; Public functions
(define-public (register-creator 
  (name (string-ascii 100)) 
  (bio (string-ascii 200))
)
  (begin
    (map-set creator-profiles
      { creator: tx-sender }
      {
        name: name,
        bio: bio,
        verified: false,
        registration-date: stacks-block-height,
        total-content: u0,
        total-revenue: u0,
        reputation-score: u100
      }
    )
    (ok tx-sender)
  )
)

(define-public (register-content
  (content-id (string-ascii 64))
  (title (string-ascii 100))
  (description (string-ascii 200))
  (content-type (string-ascii 50))
  (content-hash (string-ascii 64))
  (copyright-year uint)
  (tags (list 10 (string-ascii 30)))
  (price-per-license uint)
)
  (begin
    (asserts! (is-none (map-get? digital-content { content-id: content-id })) ERR_CONTENT_ALREADY_EXISTS)
    (asserts! (> price-per-license u0) ERR_INVALID_CONTENT_DATA)
    
    (map-set digital-content
      { content-id: content-id }
      {
        creator: tx-sender,
        title: title,
        description: description,
        content-type: content-type,
        content-hash: content-hash,
        creation-date: stacks-block-height,
        copyright-year: copyright-year,
        tags: tags,
        price-per-license: price-per-license,
        total-licenses-issued: u0,
        total-revenue: u0,
        status: "active"
      }
    )
    
    ;; Set default royalty split (100% to creator, 0% platform fee for now)
    (map-set royalty-splits
      { content-id: content-id }
      {
        primary-creator: tx-sender,
        primary-percentage: u90,
        collaborators: (list),
        platform-fee: u10
      }
    )
    
    ;; Update creator profile
    (match (map-get? creator-profiles { creator: tx-sender })
      profile
        (map-set creator-profiles
          { creator: tx-sender }
          (merge profile { total-content: (+ (get total-content profile) u1) })
        )
      true ;; Profile doesn't exist, ignore for now
    )
    
    (var-set total-content (+ (var-get total-content) u1))
    (ok content-id)
  )
)

(define-public (purchase-license
  (content-id (string-ascii 64))
  (license-type (string-ascii 30))
  (duration-blocks (optional uint))
  (usage-limit (optional uint))
  (territory (string-ascii 50))
)
  (let
    (
      (content-data (unwrap! (map-get? digital-content { content-id: content-id }) ERR_CONTENT_NOT_FOUND))
      (license-id (var-get next-license-id))
      (price (get price-per-license content-data))
      (end-date (match duration-blocks
        duration (some (+ stacks-block-height duration))
        none
      ))
    )
    (asserts! (is-eq (get status content-data) "active") ERR_INVALID_CONTENT_DATA)
    ;; In a real implementation, payment would be handled here
    
    (map-set content-licenses
      { content-id: content-id, license-id: license-id }
      {
        licensee: tx-sender,
        license-type: license-type,
        start-date: stacks-block-height,
        end-date: end-date,
        usage-limit: usage-limit,
        usage-count: u0,
        territory: territory,
        price-paid: price,
        royalty-percentage: u10,
        status: "active"
      }
    )
    
    ;; Update content statistics
    (map-set digital-content
      { content-id: content-id }
      (merge content-data {
        total-licenses-issued: (+ (get total-licenses-issued content-data) u1),
        total-revenue: (+ (get total-revenue content-data) price)
      })
    )
    
    (var-set next-license-id (+ license-id u1))
    (var-set total-revenue (+ (var-get total-revenue) price))
    (ok license-id)
  )
)

(define-public (record-usage
  (content-id (string-ascii 64))
  (license-id uint)
  (platform (string-ascii 50))
  (usage-type (string-ascii 30))
  (revenue-generated uint)
  (territory (string-ascii 50))
  (audience-reach uint)
)
  (let
    (
      (license-data (unwrap! (map-get? content-licenses { content-id: content-id, license-id: license-id }) ERR_LICENSE_NOT_FOUND))
      (usage-id (var-get next-usage-id))
    )
    (asserts! (is-eq (get licensee license-data) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-valid-license content-id license-id) ERR_LICENSE_EXPIRED)
    
    ;; Record usage
    (map-set usage-records
      { content-id: content-id, license-id: license-id, usage-id: usage-id }
      {
        platform: platform,
        usage-date: stacks-block-height,
        usage-type: usage-type,
        revenue-generated: revenue-generated,
        territory: territory,
        audience-reach: audience-reach
      }
    )
    
    ;; Increment usage count
    (unwrap! (increment-usage-count content-id license-id) ERR_USAGE_EXCEEDED)
    
    ;; Update revenue if applicable
    (if (> revenue-generated u0)
      (update-content-revenue content-id revenue-generated)
      true
    )
    
    (var-set next-usage-id (+ usage-id u1))
    (ok usage-id)
  )
)

(define-public (update-content-price
  (content-id (string-ascii 64))
  (new-price uint)
)
  (let
    (
      (content-data (unwrap! (map-get? digital-content { content-id: content-id }) ERR_CONTENT_NOT_FOUND))
    )
    (asserts! (is-content-creator content-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> new-price u0) ERR_INVALID_CONTENT_DATA)
    
    (ok (map-set digital-content
      { content-id: content-id }
      (merge content-data { price-per-license: new-price })
    ))
  )
)

(define-public (set-royalty-splits
  (content-id (string-ascii 64))
  (collaborators (list 5 { collaborator: principal, percentage: uint }))
)
  (begin
    (asserts! (is-content-creator content-id tx-sender) ERR_UNAUTHORIZED)
    
    (map-set royalty-splits
      { content-id: content-id }
      {
        primary-creator: tx-sender,
        primary-percentage: u70, ;; Fixed for simplicity
        collaborators: collaborators,
        platform-fee: u10
      }
    )
    (ok true)
  )
)

(define-public (verify-creator (creator principal))
  (let
    (
      (profile-data (unwrap! (map-get? creator-profiles { creator: creator }) ERR_CONTENT_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (ok (map-set creator-profiles
      { creator: creator }
      (merge profile-data { verified: true, reputation-score: u200 })
    ))
  )
)

;; Read-only functions
(define-read-only (get-content-info (content-id (string-ascii 64)))
  (map-get? digital-content { content-id: content-id })
)

(define-read-only (get-license-info (content-id (string-ascii 64)) (license-id uint))
  (map-get? content-licenses { content-id: content-id, license-id: license-id })
)

(define-read-only (get-creator-profile (creator principal))
  (map-get? creator-profiles { creator: creator })
)

(define-read-only (get-royalty-splits (content-id (string-ascii 64)))
  (map-get? royalty-splits { content-id: content-id })
)

(define-read-only (get-usage-record (content-id (string-ascii 64)) (license-id uint) (usage-id uint))
  (map-get? usage-records { content-id: content-id, license-id: license-id, usage-id: usage-id })
)

(define-read-only (verify-content-ownership (content-id (string-ascii 64)) (claimed-creator principal))
  (match (map-get? digital-content { content-id: content-id })
    content-data (is-eq (get creator content-data) claimed-creator)
    false
  )
)

(define-read-only (check-license-validity (content-id (string-ascii 64)) (license-id uint))
  (match (map-get? content-licenses { content-id: content-id, license-id: license-id })
    license-data
      (some {
        valid: (is-valid-license content-id license-id),
        expires-at: (get end-date license-data),
        usage-remaining: (match (get usage-limit license-data)
          limit (some (- limit (get usage-count license-data)))
          none
        ),
        status: (get status license-data)
      })
    none
  )
)

(define-read-only (get-content-analytics (content-id (string-ascii 64)))
  (match (map-get? digital-content { content-id: content-id })
    content-data
      (some {
        total-licenses: (get total-licenses-issued content-data),
        total-revenue: (get total-revenue content-data),
        price-per-license: (get price-per-license content-data),
        creation-date: (get creation-date content-data),
        status: (get status content-data)
      })
    none
  )
)

(define-read-only (get-platform-stats)
  {
    total-content: (var-get total-content),
    total-revenue: (var-get total-revenue),
    next-license-id: (var-get next-license-id),
    platform-fee-percentage: (var-get platform-fee-percentage)
  }
)

;; title: content-registry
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

