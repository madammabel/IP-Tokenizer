;; BioPatent Intellectual Property Tokenization Platform
;; Comprehensive smart contract for tokenizing biotechnology IP assets

;; TOKEN DEFINITION & CONSTANTS
(define-fungible-token biopatent-token)

(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-INSUFFICIENT-PRIVILEGES (err u101))
(define-constant ERR-INVALID-AMOUNT (err u102))
(define-constant ERR-INSUFFICIENT-BALANCE (err u103))
(define-constant ERR-NOT-FOUND (err u104))
(define-constant ERR-ALREADY-EXISTS (err u105))
(define-constant ERR-INVALID-RECIPIENT (err u106))
(define-constant ERR-PAUSED (err u107))
(define-constant ERR-INVALID-PERCENTAGE (err u108))
(define-constant ERR-EXPIRED (err u111))
(define-constant ERR-INVALID-INPUT (err u113))
(define-constant ERR-INVALID-DURATION (err u114))

(define-constant MAX-ROYALTY u10000) ;; 100% in basis points
(define-constant MIN-DURATION u144000) ;; ~1 year
(define-constant MAX-DURATION u5256000) ;; ~36.5 years max duration
(define-constant PLATFORM-FEE u250) ;; 2.5%
(define-constant MAX-FEE u1000000000) ;; Maximum license fee

;; STATE VARIABLES
(define-data-var admin principal tx-sender)
(define-data-var paused bool false)
(define-data-var total-supply uint u0)
(define-data-var next-patent-id uint u1)
(define-data-var next-license-id uint u1)

(define-data-var token-name (string-ascii 32) "BioPatent Token")
(define-data-var token-symbol (string-ascii 10) "BPAT")
(define-data-var token-decimals uint u6)

;; DATA MAPS
(define-map patents
  { id: uint }
  {
    holder: principal,
    title: (string-utf8 128),
    description: (string-utf8 256),
    patent-number: (string-ascii 32),
    registration-block: uint,
    expiration-block: uint,
    shares-issued: uint,
    royalty-rate: uint,
    active: bool,
    category: (string-ascii 16)
  }
)

(define-map ownership
  { holder: principal, patent-id: uint }
  { 
    shares: uint,
    acquired-block: uint,
    dividends: uint
  }
)

(define-map licenses
  { id: uint }
  {
    patent-id: uint,
    licensee: principal,
    licensor: principal,
    fee: uint,
    royalty-rate: uint,
    start-block: uint,
    end-block: uint,
    active: bool
  }
)

(define-map revenue-pools
  { patent-id: uint }
  { 
    total-revenue: uint, 
    pending-amount: uint,
    last-distribution: uint
  }
)

(define-map authorized-minters
  { minter: principal }
  { 
    authorized: bool,
    quota: uint,
    minted: uint
  }
)

;; VALIDATION FUNCTIONS
(define-private (is-valid-principal (addr principal))
  (not (is-eq addr tx-sender))
)

(define-private (is-valid-amount (amount uint))
  (and (> amount u0) (<= amount u1000000000000))
)

(define-private (is-valid-fee (fee uint))
  (and (>= fee u0) (<= fee MAX-FEE))
)

(define-private (is-valid-duration (duration uint))
  (and (>= duration MIN-DURATION) (<= duration MAX-DURATION))
)

(define-private (is-valid-category (category (string-ascii 16)))
  (and 
    (> (len category) u0) 
    (<= (len category) u16)
  )
)

(define-private (is-admin)
  (is-eq tx-sender (var-get admin))
)

(define-private (is-authorized-minter)
  (default-to false 
    (get authorized 
      (map-get? authorized-minters { minter: tx-sender })))
)

(define-private (is-operational)
  (not (var-get paused))
)

(define-private (owns-patent (patent-id uint) (owner principal))
  (match (map-get? patents { id: patent-id })
    patent-data (is-eq (get holder patent-data) owner)
    false
  )
)

(define-private (is-patent-active (patent-id uint))
  (match (map-get? patents { id: patent-id })
    patent-data (and 
      (get active patent-data)
      (> (get expiration-block patent-data) stacks-block-height))
    false
  )
)

(define-private (is-safe-principal (addr principal))
  (and 
    (is-valid-principal addr)
    (not (is-eq addr (var-get admin)))
  )
)

;; SIP-010 TRAIT IMPLEMENTATION
(define-read-only (get-name)
  (ok (var-get token-name))
)

(define-read-only (get-symbol)
  (ok (var-get token-symbol))
)

(define-read-only (get-decimals)
  (ok (var-get token-decimals))
)

(define-read-only (get-balance (account principal))
  (ok (ft-get-balance biopatent-token account))
)

(define-read-only (get-total-supply)
  (ok (var-get total-supply))
)

(define-read-only (get-token-uri)
  (ok none)
)

(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
  (begin
    (asserts! (is-operational) ERR-PAUSED)
    (asserts! (is-valid-amount amount) ERR-INVALID-AMOUNT)
    (asserts! (is-eq sender tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-valid-principal recipient) ERR-INVALID-RECIPIENT)
    
    (ft-transfer? biopatent-token amount sender recipient)
  )
)

;; ADMIN FUNCTIONS
(define-public (set-admin (new-admin principal))
  (begin
    (asserts! (is-admin) ERR-UNAUTHORIZED)
    (asserts! (is-valid-principal new-admin) ERR-INVALID-INPUT)
    (var-set admin new-admin)
    (ok true)
  )
)

(define-public (pause-contract)
  (begin
    (asserts! (is-admin) ERR-UNAUTHORIZED)
    (var-set paused true)
    (ok true)
  )
)

(define-public (unpause-contract)
  (begin
    (asserts! (is-admin) ERR-UNAUTHORIZED)
    (var-set paused false)
    (ok true)
  )
)

(define-public (authorize-minter (minter-addr principal) (quota uint))
  (begin
    (asserts! (is-admin) ERR-UNAUTHORIZED)
    (asserts! (is-valid-principal minter-addr) ERR-INVALID-INPUT)
    (asserts! (is-valid-amount quota) ERR-INVALID-AMOUNT)
    
    (map-set authorized-minters 
      { minter: minter-addr } 
      { 
        authorized: true,
        quota: quota,
        minted: u0
      })
    (ok true)
  )
)

(define-public (revoke-minter (minter-addr principal))
  (begin
    (asserts! (is-admin) ERR-UNAUTHORIZED)
    ;; Validate the minter address before using it
    (asserts! (is-safe-principal minter-addr) ERR-INVALID-INPUT)
    
    (match (map-get? authorized-minters { minter: minter-addr })
      minter-data (map-set authorized-minters
        { minter: minter-addr }
        (merge minter-data { authorized: false }))
      true)
    (ok true)
  )
)

;; PATENT MANAGEMENT
(define-public (register-patent
  (title (string-utf8 128))
  (description (string-utf8 256))
  (patent-number (string-ascii 32))
  (expiration-block uint)
  (royalty-rate uint)
  (category (string-ascii 16)))
  (let (
    (patent-id (var-get next-patent-id))
  )
    (begin
      (asserts! (is-operational) ERR-PAUSED)
      (asserts! (> (len title) u0) ERR-INVALID-INPUT)
      (asserts! (> (len description) u0) ERR-INVALID-INPUT)
      (asserts! (> (len patent-number) u0) ERR-INVALID-INPUT)
      (asserts! (<= royalty-rate MAX-ROYALTY) ERR-INVALID-PERCENTAGE)
      (asserts! (> expiration-block (+ stacks-block-height MIN-DURATION)) ERR-EXPIRED)
      ;; Validate category input
      (asserts! (is-valid-category category) ERR-INVALID-INPUT)
      
      (asserts! (is-none (map-get? patents { id: patent-id })) ERR-ALREADY-EXISTS)
      
      (map-set patents 
        { id: patent-id }
        {
          holder: tx-sender,
          title: title,
          description: description,
          patent-number: patent-number,
          registration-block: stacks-block-height,
          expiration-block: expiration-block,
          shares-issued: u0,
          royalty-rate: royalty-rate,
          active: true,
          category: category
        }
      )
      
      (map-set revenue-pools
        { patent-id: patent-id }
        { 
          total-revenue: u0, 
          pending-amount: u0,
          last-distribution: stacks-block-height
        }
      )
      
      (var-set next-patent-id (+ patent-id u1))
      (ok patent-id)
    )
  )
)

(define-public (mint-tokens (patent-id uint) (amount uint) (recipient principal))
  (let (
    (patent-data (unwrap! (map-get? patents { id: patent-id }) ERR-NOT-FOUND))
    (current-shares (get shares-issued patent-data))
  )
    (begin
      (asserts! (is-operational) ERR-PAUSED)
      (asserts! (is-valid-amount amount) ERR-INVALID-AMOUNT)
      (asserts! (is-valid-principal recipient) ERR-INVALID-RECIPIENT)
      (asserts! (is-patent-active patent-id) ERR-NOT-FOUND)
      (asserts! (or (owns-patent patent-id tx-sender) (is-authorized-minter)) ERR-UNAUTHORIZED)
      
      (unwrap! (ft-mint? biopatent-token amount recipient) ERR-INVALID-AMOUNT)
      
      (var-set total-supply (+ (var-get total-supply) amount))
      
      (map-set patents
        { id: patent-id }
        (merge patent-data { shares-issued: (+ current-shares amount) })
      )
      
      (let (
        (existing-ownership (default-to 
          { shares: u0, acquired-block: stacks-block-height, dividends: u0 }
          (map-get? ownership { holder: recipient, patent-id: patent-id })))
      )
        (map-set ownership
          { holder: recipient, patent-id: patent-id }
          (merge existing-ownership 
            { shares: (+ (get shares existing-ownership) amount) })
        )
      )
      
      (if (is-authorized-minter)
        (let (
          (minter-record (unwrap-panic (map-get? authorized-minters { minter: tx-sender })))
        )
          (map-set authorized-minters
            { minter: tx-sender }
            (merge minter-record 
              { minted: (+ (get minted minter-record) amount) }))
        )
        true
      )
      
      (ok true)
    )
  )
)

(define-public (deactivate-patent (patent-id uint))
  (let (
    (patent-data (unwrap! (map-get? patents { id: patent-id }) ERR-NOT-FOUND))
  )
    (begin
      (asserts! (is-operational) ERR-PAUSED)
      (asserts! (owns-patent patent-id tx-sender) ERR-UNAUTHORIZED)
      
      (map-set patents
        { id: patent-id }
        (merge patent-data { active: false })
      )
      (ok true)
    )
  )
)

;; LICENSING SYSTEM
(define-public (create-license 
  (patent-id uint) 
  (licensee principal) 
  (fee uint) 
  (royalty-rate uint)
  (duration-blocks uint))
  (let (
    (license-id (var-get next-license-id))
    (validated-end-block (+ stacks-block-height duration-blocks))
  )
    (begin
      (asserts! (is-operational) ERR-PAUSED)
      (asserts! (is-patent-active patent-id) ERR-NOT-FOUND)
      (asserts! (owns-patent patent-id tx-sender) ERR-UNAUTHORIZED)
      (asserts! (is-valid-principal licensee) ERR-INVALID-RECIPIENT)
      (asserts! (<= royalty-rate MAX-ROYALTY) ERR-INVALID-PERCENTAGE)
      ;; Validate fee input
      (asserts! (is-valid-fee fee) ERR-INVALID-AMOUNT)
      ;; Validate duration input and prevent overflow
      (asserts! (is-valid-duration duration-blocks) ERR-INVALID-DURATION)
      (asserts! (> validated-end-block stacks-block-height) ERR-INVALID-DURATION)
      
      (map-set licenses
        { id: license-id }
        {
          patent-id: patent-id,
          licensee: licensee,
          licensor: tx-sender,
          fee: fee,
          royalty-rate: royalty-rate,
          start-block: stacks-block-height,
          end-block: validated-end-block,
          active: true
        }
      )
      
      (var-set next-license-id (+ license-id u1))
      (ok license-id)
    )
  )
)

;; REVENUE DISTRIBUTION
(define-public (distribute-revenue (patent-id uint) (beneficiary principal) (amount uint))
  (let (
    (patent-data (unwrap! (map-get? patents { id: patent-id }) ERR-NOT-FOUND))
    (revenue-data (unwrap! (map-get? revenue-pools { patent-id: patent-id }) ERR-NOT-FOUND))
    (ownership-data (unwrap! (map-get? ownership { holder: beneficiary, patent-id: patent-id }) ERR-INSUFFICIENT-BALANCE))
  )
    (begin
      (asserts! (is-operational) ERR-PAUSED)
      (asserts! (is-valid-amount amount) ERR-INVALID-AMOUNT)
      (asserts! (is-valid-principal beneficiary) ERR-INVALID-RECIPIENT)
      (asserts! (owns-patent patent-id tx-sender) ERR-UNAUTHORIZED)
      (asserts! (<= amount (get pending-amount revenue-data)) ERR-INSUFFICIENT-BALANCE)
      (asserts! (> (get shares ownership-data) u0) ERR-INSUFFICIENT-BALANCE)
      
      (unwrap! (as-contract (stx-transfer? amount tx-sender beneficiary)) ERR-INSUFFICIENT-BALANCE)
      
      (map-set revenue-pools
        { patent-id: patent-id }
        (merge revenue-data { 
          pending-amount: (- (get pending-amount revenue-data) amount)
        })
      )
      
      (map-set ownership
        { holder: beneficiary, patent-id: patent-id }
        (merge ownership-data { 
          dividends: (+ (get dividends ownership-data) amount) 
        })
      )
      
      (ok true)
    )
  )
)

(define-public (burn-tokens (amount uint))
  (begin
    (asserts! (is-operational) ERR-PAUSED)
    (asserts! (is-valid-amount amount) ERR-INVALID-AMOUNT)
    
    (unwrap! (ft-burn? biopatent-token amount tx-sender) ERR-INSUFFICIENT-BALANCE)
    (var-set total-supply (- (var-get total-supply) amount))
    (ok true)
  )
)

;; READ-ONLY FUNCTIONS
(define-read-only (get-patent-details (patent-id uint))
  (map-get? patents { id: patent-id })
)

(define-read-only (get-ownership-details (holder principal) (patent-id uint))
  (map-get? ownership { holder: holder, patent-id: patent-id })
)

(define-read-only (get-license-details (license-id uint))
  (map-get? licenses { id: license-id })
)

(define-read-only (get-revenue-pool (patent-id uint))
  (map-get? revenue-pools { patent-id: patent-id })
)

(define-read-only (get-minter-status (minter-addr principal))
  (map-get? authorized-minters { minter: minter-addr })
)

(define-read-only (get-admin)
  (var-get admin)
)

(define-read-only (is-paused)
  (var-get paused)
)

(define-read-only (get-next-patent-id)
  (var-get next-patent-id)
)

(define-read-only (get-platform-config)
  (ok {
    max-royalty: MAX-ROYALTY,
    min-duration: MIN-DURATION,
    max-duration: MAX-DURATION,
    platform-fee: PLATFORM-FEE,
    max-fee: MAX-FEE,
    total-supply: (var-get total-supply)
  })
)