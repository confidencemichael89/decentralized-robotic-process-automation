;; Automation Workflow Exchange
;; Exchange robotic process automation workflows, manage automation licensing, coordinate process improvements,
;; verify workflow effectiveness, and enable collaborative automation development

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-INVALID-DATA (err u402))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-INSUFFICIENT-FUNDS (err u405))
(define-constant ERR-WORKFLOW-INACTIVE (err u406))

;; Process Categories
(define-constant CATEGORY-FINANCE u1)
(define-constant CATEGORY-HR u2)
(define-constant CATEGORY-SUPPLY-CHAIN u3)
(define-constant CATEGORY-CUSTOMER-SERVICE u4)
(define-constant CATEGORY-DATA-PROCESSING u5)

;; Data Variables
(define-data-var next-workflow-id uint u1)
(define-data-var next-license-id uint u1)
(define-data-var platform-fee-percentage uint u300) ;; 3% in basis points
(define-data-var total-workflows uint u0)

;; Workflow Registry
(define-map automation-workflows
  { workflow-id: uint }
  {
    creator: principal,
    name: (string-ascii 128),
    category: uint,
    description: (string-ascii 512),
    version: (string-ascii 32),
    complexity-score: uint, ;; 1-10
    efficiency-rating: uint, ;; 0-100
    creation-date: uint,
    last-updated: uint,
    is-active: bool,
    total-downloads: uint,
    revenue-generated: uint
  }
)

;; Workflow Metadata
(define-map workflow-metadata
  { workflow-id: uint }
  {
    file-hash: (buff 32),
    file-size: uint,
    required-tools: (string-ascii 256),
    input-requirements: (string-ascii 256),
    output-specifications: (string-ascii 256),
    execution-time: uint, ;; minutes
    resource-requirements: (string-ascii 128),
    validation-status: (string-ascii 32)
  }
)

;; Licensing Terms
(define-map workflow-licensing
  { workflow-id: uint }
  {
    license-type: (string-ascii 32),
    base-price: uint, ;; Price in microSTX
    royalty-percentage: uint, ;; Basis points
    usage-restrictions: (string-ascii 256),
    support-included: bool,
    update-policy: (string-ascii 128),
    commercial-use: bool,
    redistribution-allowed: bool
  }
)

;; Active Licenses
(define-map workflow-licenses
  { license-id: uint }
  {
    workflow-id: uint,
    licensee: principal,
    licensor: principal,
    purchase-date: uint,
    expiry-date: uint,
    price-paid: uint,
    usage-count: uint,
    is-active: bool,
    support-level: (string-ascii 32)
  }
)

;; Workflow Performance
(define-map workflow-performance
  { workflow-id: uint, period: uint }
  {
    execution-count: uint,
    success-rate: uint, ;; percentage
    average-execution-time: uint, ;; minutes
    error-count: uint,
    cost-savings: uint, ;; estimated microSTX
    efficiency-score: uint, ;; 0-100
    user-satisfaction: uint, ;; 1-5 stars
    improvement-suggestions: uint
  }
)

;; Process Improvements
(define-map process-improvements
  { workflow-id: uint, improvement-id: uint }
  {
    contributor: principal,
    improvement-type: (string-ascii 64),
    description: (string-ascii 512),
    efficiency-gain: uint, ;; percentage
    implementation-complexity: uint, ;; 1-5
    approval-status: (string-ascii 32),
    contribution-date: uint,
    reward-earned: uint
  }
)

;; Collaboration Projects
(define-map collaboration-projects
  { project-id: uint }
  {
    lead-contributor: principal,
    participating-workflows: (list 10 uint),
    project-name: (string-ascii 128),
    objective: (string-ascii 512),
    start-date: uint,
    target-completion: uint,
    budget-allocated: uint,
    current-status: (string-ascii 32)
  }
)

;; Workflow Reviews
(define-map workflow-reviews
  { workflow-id: uint, reviewer: principal }
  {
    rating: uint, ;; 1-5 stars
    review-text: (string-ascii 512),
    effectiveness-rating: uint, ;; 1-5
    ease-of-use-rating: uint, ;; 1-5
    support-rating: uint, ;; 1-5
    review-date: uint,
    verified-user: bool,
    helpful-votes: uint
  }
)

;; Usage Analytics
(define-map usage-analytics
  { workflow-id: uint }
  {
    total-executions: uint,
    unique-users: uint,
    average-monthly-usage: uint,
    peak-usage-periods: (string-ascii 128),
    geographic-distribution: (string-ascii 256),
    industry-adoption: (string-ascii 256),
    retention-rate: uint ;; percentage
  }
)

;; Private Functions

(define-private (is-valid-category (category uint))
  (and (>= category u1) (<= category u5))
)

(define-private (is-workflow-creator (workflow-id uint) (user principal))
  (match (map-get? automation-workflows { workflow-id: workflow-id })
    workflow-info (is-eq (get creator workflow-info) user)
    false
  )
)

(define-private (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-percentage)) u10000)
)

(define-private (increment-workflow-id)
  (let ((current-id (var-get next-workflow-id)))
    (var-set next-workflow-id (+ current-id u1))
    current-id
  )
)

(define-private (increment-license-id)
  (let ((current-id (var-get next-license-id)))
    (var-set next-license-id (+ current-id u1))
    current-id
  )
)

(define-private (update-workflow-revenue (workflow-id uint) (revenue uint))
  (match (map-get? automation-workflows { workflow-id: workflow-id })
    workflow-info
    (map-set automation-workflows
      { workflow-id: workflow-id }
      (merge workflow-info {
        revenue-generated: (+ (get revenue-generated workflow-info) revenue),
        total-downloads: (+ (get total-downloads workflow-info) u1)
      })
    )
    false
  )
)

;; Public Functions

;; Register new automation workflow
(define-public (register-workflow (name (string-ascii 128)) (category uint) (description (string-ascii 512)) (version (string-ascii 32)) (complexity-score uint))
  (let
    (
      (workflow-id (increment-workflow-id))
      (creator tx-sender)
    )
    (asserts! (> (len name) u0) ERR-INVALID-DATA)
    (asserts! (is-valid-category category) ERR-INVALID-DATA)
    (asserts! (and (>= complexity-score u1) (<= complexity-score u10)) ERR-INVALID-DATA)
    
    ;; Register the workflow
    (map-set automation-workflows
      { workflow-id: workflow-id }
      {
        creator: creator,
        name: name,
        category: category,
        description: description,
        version: version,
        complexity-score: complexity-score,
        efficiency-rating: u75, ;; Default rating
        creation-date: block-height,
        last-updated: block-height,
        is-active: true,
        total-downloads: u0,
        revenue-generated: u0
      }
    )
    
    ;; Update total workflows count
    (var-set total-workflows (+ (var-get total-workflows) u1))
    
    (ok workflow-id)
  )
)

;; Set workflow metadata
(define-public (set-workflow-metadata (workflow-id uint) (file-hash (buff 32)) (file-size uint) (required-tools (string-ascii 256)) (execution-time uint))
  (let
    (
      (user tx-sender)
    )
    (asserts! (is-workflow-creator workflow-id user) ERR-NOT-AUTHORIZED)
    (asserts! (> (len required-tools) u0) ERR-INVALID-DATA)
    (asserts! (> execution-time u0) ERR-INVALID-DATA)
    
    (map-set workflow-metadata
      { workflow-id: workflow-id }
      {
        file-hash: file-hash,
        file-size: file-size,
        required-tools: required-tools,
        input-requirements: "CSV_FILES,DATABASE_CONNECTION,API_ACCESS",
        output-specifications: "AUTOMATED_REPORTS,DATA_UPDATES,NOTIFICATIONS",
        execution-time: execution-time,
        resource-requirements: "4GB_RAM,DUAL_CORE_CPU",
        validation-status: "PENDING"
      }
    )
    
    (ok true)
  )
)

;; Set licensing terms
(define-public (set-licensing-terms (workflow-id uint) (license-type (string-ascii 32)) (base-price uint) (royalty-percentage uint) (commercial-use bool))
  (let
    (
      (user tx-sender)
    )
    (asserts! (is-workflow-creator workflow-id user) ERR-NOT-AUTHORIZED)
    (asserts! (> base-price u0) ERR-INVALID-DATA)
    (asserts! (<= royalty-percentage u500) ERR-INVALID-DATA) ;; Max 5%
    
    (map-set workflow-licensing
      { workflow-id: workflow-id }
      {
        license-type: license-type,
        base-price: base-price,
        royalty-percentage: royalty-percentage,
        usage-restrictions: "SINGLE_ORGANIZATION_USE",
        support-included: true,
        update-policy: "FREE_UPDATES_1_YEAR",
        commercial-use: commercial-use,
        redistribution-allowed: false
      }
    )
    
    (ok true)
  )
)

;; Purchase workflow license
(define-public (purchase-workflow-license (workflow-id uint))
  (let
    (
      (license-id (increment-license-id))
      (licensee tx-sender)
      (expiry-date (+ block-height u52560)) ;; ~1 year
    )
    (match (map-get? automation-workflows { workflow-id: workflow-id })
      workflow-info
      (match (map-get? workflow-licensing { workflow-id: workflow-id })
        licensing-terms
        (begin
          (asserts! (get is-active workflow-info) ERR-WORKFLOW-INACTIVE)
          
          (let
            (
              (license-price (get base-price licensing-terms))
              (platform-fee (calculate-platform-fee license-price))
              (creator-revenue (- license-price platform-fee))
            )
            ;; Create license record
            (map-set workflow-licenses
              { license-id: license-id }
              {
                workflow-id: workflow-id,
                licensee: licensee,
                licensor: (get creator workflow-info),
                purchase-date: block-height,
                expiry-date: expiry-date,
                price-paid: license-price,
                usage-count: u0,
                is-active: true,
                support-level: "STANDARD"
              }
            )
            
            ;; Update workflow revenue
            (update-workflow-revenue workflow-id creator-revenue)
            
            (ok license-id)
          )
        )
        ERR-NOT-FOUND
      )
      ERR-NOT-FOUND
    )
  )
)

;; Submit process improvement
(define-public (submit-process-improvement (workflow-id uint) (improvement-type (string-ascii 64)) (description (string-ascii 512)) (efficiency-gain uint))
  (let
    (
      (contributor tx-sender)
      (improvement-id block-height) ;; Using block height as improvement ID
    )
    (asserts! (<= efficiency-gain u100) ERR-INVALID-DATA)
    (asserts! (> (len description) u0) ERR-INVALID-DATA)
    
    (match (map-get? automation-workflows { workflow-id: workflow-id })
      workflow-info
      (begin
        (asserts! (get is-active workflow-info) ERR-WORKFLOW-INACTIVE)
        
        (map-set process-improvements
          { workflow-id: workflow-id, improvement-id: improvement-id }
          {
            contributor: contributor,
            improvement-type: improvement-type,
            description: description,
            efficiency-gain: efficiency-gain,
            implementation-complexity: u3, ;; Default medium complexity
            approval-status: "PENDING",
            contribution-date: block-height,
            reward-earned: u0
          }
        )
        
        (ok improvement-id)
      )
      ERR-NOT-FOUND
    )
  )
)

;; Record workflow performance
(define-public (record-workflow-performance (workflow-id uint) (execution-count uint) (success-rate uint) (avg-execution-time uint) (cost-savings uint))
  (let
    (
      (user tx-sender)
      (period (/ block-height u1440)) ;; Daily periods
    )
    (asserts! (<= success-rate u100) ERR-INVALID-DATA)
    (asserts! (> execution-count u0) ERR-INVALID-DATA)
    
    (map-set workflow-performance
      { workflow-id: workflow-id, period: period }
      {
        execution-count: execution-count,
        success-rate: success-rate,
        average-execution-time: avg-execution-time,
        error-count: (- execution-count (/ (* execution-count success-rate) u100)),
        cost-savings: cost-savings,
        efficiency-score: success-rate, ;; Simplified calculation
        user-satisfaction: u4, ;; Default 4 stars
        improvement-suggestions: u2 ;; Default value
      }
    )
    
    (ok true)
  )
)

;; Submit workflow review
(define-public (submit-workflow-review (workflow-id uint) (rating uint) (review-text (string-ascii 512)) (effectiveness-rating uint) (ease-of-use-rating uint))
  (let
    (
      (reviewer tx-sender)
    )
    (asserts! (and (>= rating u1) (<= rating u5)) ERR-INVALID-DATA)
    (asserts! (and (>= effectiveness-rating u1) (<= effectiveness-rating u5)) ERR-INVALID-DATA)
    (asserts! (and (>= ease-of-use-rating u1) (<= ease-of-use-rating u5)) ERR-INVALID-DATA)
    
    (match (map-get? automation-workflows { workflow-id: workflow-id })
      workflow-info
      (begin
        (asserts! (get is-active workflow-info) ERR-WORKFLOW-INACTIVE)
        
        (map-set workflow-reviews
          { workflow-id: workflow-id, reviewer: reviewer }
          {
            rating: rating,
            review-text: review-text,
            effectiveness-rating: effectiveness-rating,
            ease-of-use-rating: ease-of-use-rating,
            support-rating: u4, ;; Default value
            review-date: block-height,
            verified-user: true, ;; Simplified verification
            helpful-votes: u0
          }
        )
        
        (ok true)
      )
      ERR-NOT-FOUND
    )
  )
)

;; Update workflow version
(define-public (update-workflow-version (workflow-id uint) (new-version (string-ascii 32)) (efficiency-rating uint))
  (let
    (
      (user tx-sender)
    )
    (asserts! (is-workflow-creator workflow-id user) ERR-NOT-AUTHORIZED)
    (asserts! (<= efficiency-rating u100) ERR-INVALID-DATA)
    
    (match (map-get? automation-workflows { workflow-id: workflow-id })
      workflow-info
      (begin
        (map-set automation-workflows
          { workflow-id: workflow-id }
          (merge workflow-info {
            version: new-version,
            efficiency-rating: efficiency-rating,
            last-updated: block-height
          })
        )
        
        (ok true)
      )
      ERR-NOT-FOUND
    )
  )
)

;; Read-only functions

;; Get workflow information
(define-read-only (get-workflow-info (workflow-id uint))
  (map-get? automation-workflows { workflow-id: workflow-id })
)

;; Get workflow metadata
(define-read-only (get-workflow-metadata (workflow-id uint))
  (map-get? workflow-metadata { workflow-id: workflow-id })
)

;; Get licensing terms
(define-read-only (get-licensing-terms (workflow-id uint))
  (map-get? workflow-licensing { workflow-id: workflow-id })
)

;; Get license information
(define-read-only (get-license-info (license-id uint))
  (map-get? workflow-licenses { license-id: license-id })
)

;; Get workflow performance
(define-read-only (get-workflow-performance (workflow-id uint) (period uint))
  (map-get? workflow-performance { workflow-id: workflow-id, period: period })
)

;; Get workflow review
(define-read-only (get-workflow-review (workflow-id uint) (reviewer principal))
  (map-get? workflow-reviews { workflow-id: workflow-id, reviewer: reviewer })
)

;; Get process improvement
(define-read-only (get-process-improvement (workflow-id uint) (improvement-id uint))
  (map-get? process-improvements { workflow-id: workflow-id, improvement-id: improvement-id })
)

;; Calculate workflow ROI
(define-read-only (calculate-workflow-roi (workflow-id uint))
  (match (map-get? automation-workflows { workflow-id: workflow-id })
    workflow-info
    (let
      (
        (revenue (get revenue-generated workflow-info))
        (estimated-cost u10000) ;; Simplified cost estimate
      )
      (if (> estimated-cost u0)
        (ok (/ (* revenue u100) estimated-cost))
        (ok u0)
      )
    )
    ERR-NOT-FOUND
  )
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-workflows: (var-get total-workflows),
    platform-fee-percentage: (var-get platform-fee-percentage),
    next-workflow-id: (var-get next-workflow-id),
    next-license-id: (var-get next-license-id)
  }
)

