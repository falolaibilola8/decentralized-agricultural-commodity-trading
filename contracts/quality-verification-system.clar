;; Quality Verification System Contract
;; Verify agricultural commodity quality and standards, manage testing protocols, coordinate inspections,
;; ensure grade compliance, and provide quality certifications

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-invalid-input (err u202))
(define-constant err-insufficient-permissions (err u203))
(define-constant err-verification-failed (err u204))
(define-constant err-expired-certificate (err u205))
(define-constant err-invalid-grade (err u206))

;; Data Variables
(define-data-var next-standard-id uint u1)
(define-data-var next-verification-id uint u1)
(define-data-var next-certificate-id uint u1)
(define-data-var next-inspector-id uint u1)
(define-data-var contract-admin principal tx-sender)
(define-data-var total-verifications uint u0)
(define-data-var total-certificates-issued uint u0)

;; Data Maps
(define-map quality-standards
  { standard-id: uint }
  {
    commodity-type: (string-ascii 50),
    grade-name: (string-ascii 30),
    minimum-requirements: (string-ascii 400),
    testing-protocol-info: (string-ascii 300),
    certification-criteria: (string-ascii 300),
    validity-period-days: uint,
    created-by: principal,
    created-date: uint,
    active: bool
  }
)

(define-map verification-requests
  { verification-id: uint }
  {
    commodity-id: uint,
    supplier: principal,
    batch-id: (string-ascii 50),
    quantity: uint,
    requested-grade: (string-ascii 30),
    sample-location: (string-ascii 200),
    request-date: uint,
    preferred-inspector: principal,
    urgency-level: (string-ascii 20),
    status: (string-ascii 30)
  }
)

(define-map quality-inspectors
  { inspector-id: uint }
  {
    inspector-name: (string-ascii 100),
    organization: (string-ascii 100),
    certifications: (string-ascii 300),
    specialties: (string-ascii 200),
    location: (string-ascii 100),
    reputation-score: uint,
    total-inspections: uint,
    registration-date: uint,
    active: bool
  }
)

(define-map inspection-results
  { verification-id: uint }
  {
    inspector-id: uint,
    inspection-date: uint,
    test-results: (string-ascii 500),
    grade-assigned: (string-ascii 30),
    compliance-status: bool,
    defects-found: (string-ascii 300),
    recommendations: (string-ascii 300),
    photos-hash: (string-ascii 100),
    lab-report-hash: (string-ascii 100)
  }
)

(define-map quality-certificates
  { certificate-id: uint }
  {
    verification-id: uint,
    commodity-id: uint,
    supplier: principal,
    batch-id: (string-ascii 50),
    certified-grade: (string-ascii 30),
    quantity-certified: uint,
    issue-date: uint,
    expiry-date: uint,
    inspector-id: uint,
    certificate-hash: (string-ascii 100),
    status: (string-ascii 20)
  }
)

(define-map testing-protocols
  { commodity-type: (string-ascii 50), test-type: (string-ascii 50) }
  {
    protocol-name: (string-ascii 100),
    description: (string-ascii 400),
    equipment-required: (string-ascii 200),
    sample-size: uint,
    testing-duration: uint,
    accuracy-standards: (string-ascii 200),
    cost-per-test: uint,
    certified-labs: (string-ascii 300)
  }
)

(define-map grade-classifications
  { commodity-type: (string-ascii 50) }
  {
    premium-grade: (string-ascii 30),
    standard-grade: (string-ascii 30),
    commercial-grade: (string-ascii 30),
    grade-descriptions: (string-ascii 500),
    pricing-differentials: (string-ascii 200),
    market-acceptance: (string-ascii 300)
  }
)

;; Private Functions

;; Authorization checks
(define-private (is-contract-admin (user principal))
  (is-eq user (var-get contract-admin))
)

(define-private (is-certified-inspector (inspector principal))
  ;; Simplified check - in production would verify against inspector registry
  true ;; For now, allow any principal to be an inspector
)

;; Quality assessment helpers
(define-private (calculate-quality-score 
  (moisture-content uint) (protein-content uint) (foreign-matter uint)
)
  (let (
    (moisture-score (if (<= moisture-content u15) u30 
                     (if (<= moisture-content u20) u20 u10)))
    (protein-score (if (>= protein-content u12) u40 
                    (if (>= protein-content u10) u25 u10)))
    (foreign-score (if (<= foreign-matter u2) u30 
                    (if (<= foreign-matter u5) u15 u5)))
  )
    (+ moisture-score protein-score foreign-score)
  )
)

(define-private (determine-grade (quality-score uint))
  (if (>= quality-score u85) "premium"
    (if (>= quality-score u70) "standard" "commercial")
  )
)

;; Public Functions

;; Register quality standard
(define-public (register-quality-standard
  (commodity-type (string-ascii 50))
  (grade-name (string-ascii 30))
  (minimum-requirements (string-ascii 400))
  (testing-protocol-desc (string-ascii 300))
  (certification-criteria (string-ascii 300))
  (validity-period-days uint)
)
  (let (
    (standard-id (var-get next-standard-id))
  )
    (asserts! (is-contract-admin tx-sender) err-owner-only)
    (asserts! (> (len commodity-type) u0) err-invalid-input)
    (asserts! (> validity-period-days u0) err-invalid-input)
    
    (map-set quality-standards
      { standard-id: standard-id }
      {
        commodity-type: commodity-type,
        grade-name: grade-name,
        minimum-requirements: minimum-requirements,
    testing-protocol-info: testing-protocol-desc,
        certification-criteria: certification-criteria,
        validity-period-days: validity-period-days,
        created-by: tx-sender,
        created-date: stacks-block-height,
        active: true
      }
    )
    
    (var-set next-standard-id (+ standard-id u1))
    (ok standard-id)
  )
)

;; Register quality inspector
(define-public (register-inspector
  (inspector-name (string-ascii 100))
  (organization (string-ascii 100))
  (certifications (string-ascii 300))
  (specialties (string-ascii 200))
  (location (string-ascii 100))
)
  (let (
    (inspector-id (var-get next-inspector-id))
  )
    (asserts! (> (len inspector-name) u0) err-invalid-input)
    (asserts! (> (len organization) u0) err-invalid-input)
    
    (map-set quality-inspectors
      { inspector-id: inspector-id }
      {
        inspector-name: inspector-name,
        organization: organization,
        certifications: certifications,
        specialties: specialties,
        location: location,
        reputation-score: u100, ;; Starting score
        total-inspections: u0,
        registration-date: stacks-block-height,
        active: true
      }
    )
    
    (var-set next-inspector-id (+ inspector-id u1))
    (ok inspector-id)
  )
)

;; Request quality verification
(define-public (request-verification
  (commodity-id uint)
  (batch-id (string-ascii 50))
  (quantity uint)
  (requested-grade (string-ascii 30))
  (sample-location (string-ascii 200))
  (preferred-inspector principal)
  (urgency-level (string-ascii 20))
)
  (let (
    (verification-id (var-get next-verification-id))
  )
    (asserts! (> quantity u0) err-invalid-input)
    (asserts! (> (len batch-id) u0) err-invalid-input)
    
    (map-set verification-requests
      { verification-id: verification-id }
      {
        commodity-id: commodity-id,
        supplier: tx-sender,
        batch-id: batch-id,
        quantity: quantity,
        requested-grade: requested-grade,
        sample-location: sample-location,
        request-date: stacks-block-height,
        preferred-inspector: preferred-inspector,
        urgency-level: urgency-level,
        status: "pending"
      }
    )
    
    (var-set next-verification-id (+ verification-id u1))
    (ok verification-id)
  )
)

;; Submit inspection results
(define-public (submit-inspection-results
  (verification-id uint)
  (inspector-id uint)
  (test-results (string-ascii 500))
  (grade-assigned (string-ascii 30))
  (compliance-status bool)
  (defects-found (string-ascii 300))
  (recommendations (string-ascii 300))
  (photos-hash (string-ascii 100))
  (lab-report-hash (string-ascii 100))
)
  (let (
    (verification (unwrap! (map-get? verification-requests { verification-id: verification-id }) err-not-found))
    (inspector (unwrap! (map-get? quality-inspectors { inspector-id: inspector-id }) err-not-found))
  )
    (asserts! (is-certified-inspector tx-sender) err-insufficient-permissions)
    (asserts! (> (len test-results) u0) err-invalid-input)
    
    (map-set inspection-results
      { verification-id: verification-id }
      {
        inspector-id: inspector-id,
        inspection-date: stacks-block-height,
        test-results: test-results,
        grade-assigned: grade-assigned,
        compliance-status: compliance-status,
        defects-found: defects-found,
        recommendations: recommendations,
        photos-hash: photos-hash,
        lab-report-hash: lab-report-hash
      }
    )
    
    ;; Update verification status
    (map-set verification-requests
      { verification-id: verification-id }
      (merge verification { status: "completed" })
    )
    
    ;; Update inspector statistics
    (map-set quality-inspectors
      { inspector-id: inspector-id }
      (merge inspector { 
        total-inspections: (+ (get total-inspections inspector) u1)
      })
    )
    
    (var-set total-verifications (+ (var-get total-verifications) u1))
    (ok true)
  )
)

;; Issue quality certificate
(define-public (issue-certificate (verification-id uint))
  (let (
    (certificate-id (var-get next-certificate-id))
    (verification (unwrap! (map-get? verification-requests { verification-id: verification-id }) err-not-found))
    (inspection (unwrap! (map-get? inspection-results { verification-id: verification-id }) err-not-found))
    (expiry-date (+ stacks-block-height u14400)) ;; Approximately 100 days
  )
    (asserts! (is-contract-admin tx-sender) err-owner-only)
    (asserts! (get compliance-status inspection) err-verification-failed)
    
    (map-set quality-certificates
      { certificate-id: certificate-id }
      {
        verification-id: verification-id,
        commodity-id: (get commodity-id verification),
        supplier: (get supplier verification),
        batch-id: (get batch-id verification),
        certified-grade: (get grade-assigned inspection),
        quantity-certified: (get quantity verification),
        issue-date: stacks-block-height,
        expiry-date: expiry-date,
        inspector-id: (get inspector-id inspection),
        certificate-hash: "", ;; Would be computed hash
        status: "valid"
      }
    )
    
    (var-set next-certificate-id (+ certificate-id u1))
    (var-set total-certificates-issued (+ (var-get total-certificates-issued) u1))
    (ok certificate-id)
  )
)

;; Set testing protocol
(define-public (set-testing-protocol
  (commodity-type (string-ascii 50))
  (test-type (string-ascii 50))
  (protocol-name (string-ascii 100))
  (description (string-ascii 400))
  (equipment-required (string-ascii 200))
  (sample-size uint)
  (testing-duration uint)
  (cost-per-test uint)
)
  (begin
    (asserts! (is-contract-admin tx-sender) err-owner-only)
    (asserts! (> (len protocol-name) u0) err-invalid-input)
    (asserts! (> sample-size u0) err-invalid-input)
    
    (map-set testing-protocols
      { commodity-type: commodity-type, test-type: test-type }
      {
        protocol-name: protocol-name,
        description: description,
        equipment-required: equipment-required,
        sample-size: sample-size,
        testing-duration: testing-duration,
        accuracy-standards: "ISO standards compliant",
        cost-per-test: cost-per-test,
        certified-labs: "Accredited laboratories network"
      }
    )
    
    (ok true)
  )
)

;; Verify certificate validity
(define-public (verify-certificate (certificate-id uint))
  (let (
    (certificate (unwrap! (map-get? quality-certificates { certificate-id: certificate-id }) err-not-found))
  )
    (asserts! (<= stacks-block-height (get expiry-date certificate)) err-expired-certificate)
    (asserts! (is-eq (get status certificate) "valid") err-verification-failed)
    
    (ok {
      valid: true,
      grade: (get certified-grade certificate),
      quantity: (get quantity-certified certificate),
      expiry: (get expiry-date certificate)
    })
  )
)

;; Read-only Functions
(define-read-only (get-quality-standard (standard-id uint))
  (map-get? quality-standards { standard-id: standard-id })
)

(define-read-only (get-verification-request (verification-id uint))
  (map-get? verification-requests { verification-id: verification-id })
)

(define-read-only (get-inspector (inspector-id uint))
  (map-get? quality-inspectors { inspector-id: inspector-id })
)

(define-read-only (get-inspection-results (verification-id uint))
  (map-get? inspection-results { verification-id: verification-id })
)

(define-read-only (get-certificate (certificate-id uint))
  (map-get? quality-certificates { certificate-id: certificate-id })
)

(define-read-only (get-testing-protocol (commodity-type (string-ascii 50)) (test-type (string-ascii 50)))
  (map-get? testing-protocols { commodity-type: commodity-type, test-type: test-type })
)

(define-read-only (get-verification-stats)
  {
    admin: (var-get contract-admin),
    total-standards: (- (var-get next-standard-id) u1),
    total-verifications: (- (var-get next-verification-id) u1),
    total-certificates: (- (var-get next-certificate-id) u1),
    total-inspectors: (- (var-get next-inspector-id) u1),
    verifications-completed: (var-get total-verifications),
    certificates-issued: (var-get total-certificates-issued)
  }
)

