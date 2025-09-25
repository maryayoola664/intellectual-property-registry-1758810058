;; ip-registration
;; Register patents, trademarks, and copyrights with immutable timestamp records

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u3001))
(define-constant ERR-IP-NOT-FOUND (err u3002))
(define-constant ERR-ALREADY-EXISTS (err u3003))
(define-constant ERR-INVALID-TYPE (err u3004))
(define-constant ERR-INVALID-HASH (err u3005))
(define-constant ERR-TRANSFER-FAILED (err u3006))
(define-constant ERR-NOT-OWNER (err u3007))
(define-constant ERR-EXPIRED (err u3008))
(define-constant ERR-RENEWAL-FAILED (err u3009))
(define-constant ERR-LICENSE-EXISTS (err u3010))

;; IP Types
(define-constant IP-TYPE-PATENT "patent")
(define-constant IP-TYPE-TRADEMARK "trademark")
(define-constant IP-TYPE-COPYRIGHT "copyright")
(define-constant IP-TYPE-TRADE-SECRET "trade-secret")
(define-constant IP-TYPE-DESIGN "design")

;; Registration fees (in microSTX)
(define-constant PATENT-FEE u1000000) ;; 1 STX
(define-constant TRADEMARK-FEE u500000) ;; 0.5 STX
(define-constant COPYRIGHT-FEE u100000) ;; 0.1 STX
(define-constant TRADE-SECRET-FEE u250000) ;; 0.25 STX
(define-constant DESIGN-FEE u300000) ;; 0.3 STX

;; data vars
(define-data-var next-ip-id uint u1)
(define-data-var registry-treasury principal tx-sender)
(define-data-var total-registrations uint u0)
(define-data-var total-revenue uint u0)

;; IP Registration structure
(define-map ip-registrations
  uint ;; ip-id
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    ip-type: (string-ascii 20),
    owner: principal,
    content-hash: (buff 32),
    metadata-hash: (optional (buff 32)),
    registration-date: uint,
    expiry-date: (optional uint),
    status: (string-ascii 20), ;; "active", "expired", "transferred", "revoked"
    renewal-count: uint,
    license-count: uint,
    transfer-count: uint
  }
)

;; Content hash index for uniqueness
(define-map content-hash-registry
  (buff 32) ;; content-hash
  {
    ip-id: uint,
    registered-at: uint
  }
)

;; Owner IP tracking
(define-map owner-ip-list
  { owner: principal, index: uint }
  uint ;; ip-id
)

(define-map owner-ip-count
  principal ;; owner
  uint ;; count
)

;; IP Licensing system
(define-map ip-licenses
  { ip-id: uint, licensee: principal }
  {
    license-type: (string-ascii 20), ;; "exclusive", "non-exclusive", "limited"
    royalty-rate: uint, ;; percentage in basis points (100 = 1%)
    start-date: uint,
    end-date: (optional uint),
    terms: (string-ascii 300),
    status: (string-ascii 20), ;; "active", "expired", "revoked"
    created-at: uint
  }
)

;; IP Transfer history
(define-map ip-transfers
  { ip-id: uint, transfer-index: uint }
  {
    from-owner: principal,
    to-owner: principal,
    transfer-date: uint,
    consideration: (optional uint),
    notes: (string-ascii 200)
  }
)

;; Prior art claims
(define-map prior-art-claims
  { ip-id: uint, claimant: principal }
  {
    claim-hash: (buff 32),
    evidence-description: (string-ascii 300),
    claim-date: uint,
    status: (string-ascii 20), ;; "pending", "validated", "rejected"
    resolution: (optional (string-ascii 200))
  }
)

;; User profiles for IP creators
(define-map user-profiles
  principal ;; user
  {
    total-registrations: uint,
    active-registrations: uint,
    total-licenses-granted: uint,
    total-transfers: uint,
    reputation-score: uint,
    verification-status: (string-ascii 20), ;; "unverified", "verified", "premium"
    joined-at: uint
  }
)

;; IP Categories and classifications
(define-map ip-categories
  { ip-id: uint, category-index: uint }
  (string-ascii 50) ;; category-name
)

;; Search index for IP discovery
(define-map search-index
  (string-ascii 50) ;; search-term
  { count: uint, last-updated: uint }
)

;; private functions
(define-private (is-ip-owner (ip-id uint) (user principal))
  (match (map-get? ip-registrations ip-id)
    ip-reg (is-eq user (get owner ip-reg))
    false
  )
)

(define-private (is-valid-ip-type (ip-type (string-ascii 20)))
  (or
    (is-eq ip-type IP-TYPE-PATENT)
    (is-eq ip-type IP-TYPE-TRADEMARK)
    (is-eq ip-type IP-TYPE-COPYRIGHT)
    (is-eq ip-type IP-TYPE-TRADE-SECRET)
    (is-eq ip-type IP-TYPE-DESIGN)
  )
)

(define-private (get-registration-fee (ip-type (string-ascii 20)))
  (if (is-eq ip-type IP-TYPE-PATENT)
    PATENT-FEE
    (if (is-eq ip-type IP-TYPE-TRADEMARK)
      TRADEMARK-FEE
      (if (is-eq ip-type IP-TYPE-COPYRIGHT)
        COPYRIGHT-FEE
        (if (is-eq ip-type IP-TYPE-TRADE-SECRET)
          TRADE-SECRET-FEE
          (if (is-eq ip-type IP-TYPE-DESIGN)
            DESIGN-FEE
            u0
          )
        )
      )
    )
  )
)

(define-private (calculate-expiry-date (ip-type (string-ascii 20)) (registration-date uint))
  (if (is-eq ip-type IP-TYPE-PATENT)
    (some (+ registration-date u175320)) ;; 20 years (approx blocks)
    (if (is-eq ip-type IP-TYPE-TRADEMARK)
      (some (+ registration-date u87660)) ;; 10 years (approx blocks)
      (if (is-eq ip-type IP-TYPE-DESIGN)
        (some (+ registration-date u131490)) ;; 15 years (approx blocks)
        none ;; Copyrights and trade secrets don't expire
      )
    )
  )
)

(define-private (update-user-stats (user principal) (registration-delta uint))
  (let
    (
      (current-profile (default-to 
        { total-registrations: u0, active-registrations: u0, total-licenses-granted: u0, total-transfers: u0, reputation-score: u100, verification-status: "unverified", joined-at: burn-block-height }
        (map-get? user-profiles user)
      ))
    )
    (map-set user-profiles user
      (merge current-profile
        {
          total-registrations: (+ (get total-registrations current-profile) registration-delta),
          active-registrations: (+ (get active-registrations current-profile) registration-delta)
        }
      )
    )
  )
)

(define-private (add-to-owner-list (owner principal) (ip-id uint))
  (let
    (
      (current-count (default-to u0 (map-get? owner-ip-count owner)))
      (new-index (+ current-count u1))
    )
    (map-set owner-ip-list { owner: owner, index: new-index } ip-id)
    (map-set owner-ip-count owner new-index)
  )
)

(define-private (is-hash-unique (content-hash (buff 32)))
  (is-none (map-get? content-hash-registry content-hash))
)

;; public functions

;; Register new intellectual property
(define-public (register-ip (title (string-ascii 100)) (description (string-ascii 500)) (ip-type (string-ascii 20)) (content-hash (buff 32)) (metadata-hash (optional (buff 32))))
  (let
    (
      (ip-id (var-get next-ip-id))
      (registration-fee (get-registration-fee ip-type))
      (current-block burn-block-height)
      (expiry-date (calculate-expiry-date ip-type current-block))
    )
    (asserts! (is-valid-ip-type ip-type) ERR-INVALID-TYPE)
    (asserts! (> (len content-hash) u0) ERR-INVALID-HASH)
    (asserts! (is-hash-unique content-hash) ERR-ALREADY-EXISTS)
    
    ;; Collect registration fee
    (if (> registration-fee u0)
      (try! (stx-transfer? registration-fee tx-sender (var-get registry-treasury)))
      true
    )
    
    ;; Create IP registration
    (map-set ip-registrations ip-id
      {
        title: title,
        description: description,
        ip-type: ip-type,
        owner: tx-sender,
        content-hash: content-hash,
        metadata-hash: metadata-hash,
        registration-date: current-block,
        expiry-date: expiry-date,
        status: "active",
        renewal-count: u0,
        license-count: u0,
        transfer-count: u0
      }
    )
    
    ;; Register content hash
    (map-set content-hash-registry content-hash
      {
        ip-id: ip-id,
        registered-at: current-block
      }
    )
    
    ;; Update tracking variables
    (add-to-owner-list tx-sender ip-id)
    (update-user-stats tx-sender u1)
    (var-set next-ip-id (+ ip-id u1))
    (var-set total-registrations (+ (var-get total-registrations) u1))
    (var-set total-revenue (+ (var-get total-revenue) registration-fee))
    
    (ok ip-id)
  )
)

;; Transfer IP ownership
(define-public (transfer-ip (ip-id uint) (new-owner principal) (consideration (optional uint)) (notes (string-ascii 200)))
  (let
    (
      (ip-reg (unwrap! (map-get? ip-registrations ip-id) ERR-IP-NOT-FOUND))
      (current-transfers (get transfer-count ip-reg))
    )
    (asserts! (is-ip-owner ip-id tx-sender) ERR-NOT-OWNER)
    (asserts! (is-eq (get status ip-reg) "active") ERR-INVALID-TYPE)
    
    ;; Record transfer in history
    (map-set ip-transfers
      { ip-id: ip-id, transfer-index: (+ current-transfers u1) }
      {
        from-owner: tx-sender,
        to-owner: new-owner,
        transfer-date: burn-block-height,
        consideration: consideration,
        notes: notes
      }
    )
    
    ;; Update IP registration
    (map-set ip-registrations ip-id
      (merge ip-reg
        {
          owner: new-owner,
          transfer-count: (+ current-transfers u1),
          status: "transferred"
        }
      )
    )
    
    ;; Update owner lists
    (add-to-owner-list new-owner ip-id)
    
    ;; Update user stats
    (let
      (
        (old-owner-profile (default-to 
          { total-registrations: u0, active-registrations: u0, total-licenses-granted: u0, total-transfers: u0, reputation-score: u100, verification-status: "unverified", joined-at: burn-block-height }
          (map-get? user-profiles tx-sender)
        ))
      )
      (map-set user-profiles tx-sender
        (merge old-owner-profile
          {
            active-registrations: (if (> (get active-registrations old-owner-profile) u0) (- (get active-registrations old-owner-profile) u1) u0),
            total-transfers: (+ (get total-transfers old-owner-profile) u1)
          }
        )
      )
    )
    
    (update-user-stats new-owner u1)
    
    (ok new-owner)
  )
)

;; Grant license for IP usage
(define-public (grant-license (ip-id uint) (licensee principal) (license-type (string-ascii 20)) (royalty-rate uint) (duration-blocks (optional uint)) (terms (string-ascii 300)))
  (let
    (
      (ip-reg (unwrap! (map-get? ip-registrations ip-id) ERR-IP-NOT-FOUND))
      (current-block burn-block-height)
      (end-date (match duration-blocks
        blocks (some (+ current-block blocks))
        none
      ))
    )
    (asserts! (is-ip-owner ip-id tx-sender) ERR-NOT-OWNER)
    (asserts! (is-eq (get status ip-reg) "active") ERR-INVALID-TYPE)
    (asserts! (is-none (map-get? ip-licenses { ip-id: ip-id, licensee: licensee })) ERR-LICENSE-EXISTS)
    
    ;; Create license
    (map-set ip-licenses
      { ip-id: ip-id, licensee: licensee }
      {
        license-type: license-type,
        royalty-rate: royalty-rate,
        start-date: current-block,
        end-date: end-date,
        terms: terms,
        status: "active",
        created-at: current-block
      }
    )
    
    ;; Update IP registration license count
    (map-set ip-registrations ip-id
      (merge ip-reg
        { license-count: (+ (get license-count ip-reg) u1) }
      )
    )
    
    ;; Update owner stats
    (let
      (
        (owner-profile (default-to 
          { total-registrations: u0, active-registrations: u0, total-licenses-granted: u0, total-transfers: u0, reputation-score: u100, verification-status: "unverified", joined-at: burn-block-height }
          (map-get? user-profiles tx-sender)
        ))
      )
      (map-set user-profiles tx-sender
        (merge owner-profile
          { total-licenses-granted: (+ (get total-licenses-granted owner-profile) u1) }
        )
      )
    )
    
    (ok true)
  )
)

;; Renew IP registration (for patents, trademarks, designs)
(define-public (renew-ip (ip-id uint))
  (let
    (
      (ip-reg (unwrap! (map-get? ip-registrations ip-id) ERR-IP-NOT-FOUND))
      (renewal-fee (get-registration-fee (get ip-type ip-reg)))
      (current-block burn-block-height)
      (new-expiry (calculate-expiry-date (get ip-type ip-reg) current-block))
    )
    (asserts! (is-ip-owner ip-id tx-sender) ERR-NOT-OWNER)
    (asserts! (is-some (get expiry-date ip-reg)) ERR-INVALID-TYPE)
    
    ;; Collect renewal fee
    (if (> renewal-fee u0)
      (try! (stx-transfer? renewal-fee tx-sender (var-get registry-treasury)))
      true
    )
    
    ;; Update IP registration
    (map-set ip-registrations ip-id
      (merge ip-reg
        {
          expiry-date: new-expiry,
          status: "active",
          renewal-count: (+ (get renewal-count ip-reg) u1)
        }
      )
    )
    
    (var-set total-revenue (+ (var-get total-revenue) renewal-fee))
    
    (ok new-expiry)
  )
)

;; Verify IP ownership and authenticity
(define-public (verify-ip-ownership (ip-id uint) (claimed-owner principal))
  (let ((ip-reg (unwrap! (map-get? ip-registrations ip-id) ERR-IP-NOT-FOUND)))
    (ok (is-eq (get owner ip-reg) claimed-owner))
  )
)

;; Submit prior art claim
(define-public (submit-prior-art (ip-id uint) (claim-hash (buff 32)) (evidence-description (string-ascii 300)))
  (let ((ip-reg (unwrap! (map-get? ip-registrations ip-id) ERR-IP-NOT-FOUND)))
    (asserts! (not (is-ip-owner ip-id tx-sender)) ERR-NOT-AUTHORIZED)
    
    (map-set prior-art-claims
      { ip-id: ip-id, claimant: tx-sender }
      {
        claim-hash: claim-hash,
        evidence-description: evidence-description,
        claim-date: burn-block-height,
        status: "pending",
        resolution: none
      }
    )
    
    (ok true)
  )
)

;; Read-only functions

(define-read-only (get-ip-registration (ip-id uint))
  (map-get? ip-registrations ip-id)
)

(define-read-only (get-ip-by-hash (content-hash (buff 32)))
  (match (map-get? content-hash-registry content-hash)
    hash-info (map-get? ip-registrations (get ip-id hash-info))
    none
  )
)

(define-read-only (get-user-profile (user principal))
  (map-get? user-profiles user)
)

(define-read-only (get-ip-license (ip-id uint) (licensee principal))
  (map-get? ip-licenses { ip-id: ip-id, licensee: licensee })
)

(define-read-only (get-ip-transfer (ip-id uint) (transfer-index uint))
  (map-get? ip-transfers { ip-id: ip-id, transfer-index: transfer-index })
)

(define-read-only (get-prior-art-claim (ip-id uint) (claimant principal))
  (map-get? prior-art-claims { ip-id: ip-id, claimant: claimant })
)

(define-read-only (get-owner-ip-count (owner principal))
  (default-to u0 (map-get? owner-ip-count owner))
)

(define-read-only (get-owner-ip-by-index (owner principal) (index uint))
  (map-get? owner-ip-list { owner: owner, index: index })
)

(define-read-only (get-registry-stats)
  {
    total-registrations: (var-get total-registrations),
    total-revenue: (var-get total-revenue),
    next-ip-id: (var-get next-ip-id),
    registry-treasury: (var-get registry-treasury)
  }
)

(define-read-only (check-ip-validity (ip-id uint))
  (match (map-get? ip-registrations ip-id)
    ip-reg
    (let
      (
        (current-block burn-block-height)
        (expiry (get expiry-date ip-reg))
      )
      {
        exists: true,
        active: (is-eq (get status ip-reg) "active"),
        expired: (match expiry
          exp-date (>= current-block exp-date)
          false
        ),
        owner: (get owner ip-reg),
        registration-date: (get registration-date ip-reg)
      }
    )
    { exists: false, active: false, expired: false, owner: tx-sender, registration-date: u0 }
  )
)
