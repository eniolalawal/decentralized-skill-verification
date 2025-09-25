;; Skill Verification System Contract
;; Conduct skill assessments, verify competencies, and maintain professional skill records

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-UNAUTHORIZED (err u102))
(define-constant ERR-INVALID-SCORE (err u103))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u104))
(define-constant ERR-ALREADY-EXISTS (err u105))
(define-constant ERR-ASSESSMENT-CLOSED (err u106))
(define-constant ERR-INSUFFICIENT-VALIDATORS (err u107))
(define-constant ERR-ALREADY-VALIDATED (err u108))
(define-constant ERR-INVALID-STATUS (err u109))

;; Assessment Status
(define-constant STATUS-DRAFT u0)
(define-constant STATUS-ACTIVE u1)
(define-constant STATUS-COMPLETED u2)
(define-constant STATUS-VERIFIED u3)
(define-constant STATUS-DISPUTED u4)

;; Skill Levels
(define-constant LEVEL-BEGINNER u1)
(define-constant LEVEL-INTERMEDIATE u2)
(define-constant LEVEL-ADVANCED u3)
(define-constant LEVEL-EXPERT u4)
(define-constant LEVEL-MASTER u5)

;; Fee Structure
(define-constant ASSESSMENT-FEE u2000000) ;; 2 STX in microSTX
(define-constant VALIDATION-REWARD u200000) ;; 0.2 STX per validation
(define-constant MIN-PASSING-SCORE u70) ;; 70% minimum to pass
(define-constant MIN-VALIDATORS u3) ;; Minimum validators required

;; Data Variables
(define-data-var next-skill-id uint u1)
(define-data-var next-assessment-id uint u1)
(define-data-var next-validation-id uint u1)
(define-data-var total-assessments uint u0)
(define-data-var total-certifications uint u0)

;; Skill Registry - Available skills for assessment
(define-map skill-registry
  { skill-id: uint }
  {
    name: (string-ascii 100),
    description: (string-ascii 500),
    category: (string-ascii 50),
    difficulty-level: uint,
    assessment-criteria: (string-ascii 64), ;; IPFS hash
    creator: principal,
    creation-time: uint,
    active: bool,
    total-assessments: uint
  }
)

;; Assessment Registry - Individual skill assessments
(define-map assessments
  { assessment-id: uint }
  {
    candidate: principal,
    skill-id: uint,
    assessment-data: (string-ascii 64), ;; IPFS hash of assessment submission
    submission-time: uint,
    status: uint,
    final-score: uint,
    validation-count: uint,
    fee-paid: bool,
    certificate-issued: bool
  }
)

;; Validation Records - Validator assessments of submissions
(define-map validations
  { validation-id: uint }
  {
    assessment-id: uint,
    validator: principal,
    score: uint,
    feedback-hash: (string-ascii 64), ;; IPFS hash of detailed feedback
    validation-time: uint,
    reward-claimed: bool
  }
)

;; Validator Registry - Qualified skill validators
(define-map validators
  { validator: principal }
  {
    reputation-score: uint,
    total-validations: uint,
    accurate-validations: uint,
    specializations: (list 10 uint), ;; List of skill IDs they can validate
    registration-time: uint,
    active: bool,
    total-rewards-earned: uint
  }
)

;; Candidate Profiles - Individual skill portfolios
(define-map candidate-profiles
  { candidate: principal }
  {
    total-assessments: uint,
    passed-assessments: uint,
    total-certifications: uint,
    skill-points: uint,
    registration-time: uint,
    profile-hash: (string-ascii 64) ;; IPFS hash of profile data
  }
)

;; Skill Certifications - Issued certificates
(define-map certifications
  { candidate: principal, skill-id: uint }
  {
    certification-id: uint,
    score: uint,
    level-achieved: uint,
    issue-date: uint,
    expiry-date: uint,
    certificate-hash: (string-ascii 64), ;; IPFS hash of certificate
    verified: bool
  }
)

;; Assessment Participation Tracking
(define-map assessment-validators
  { assessment-id: uint, validator: principal }
  { participated: bool, validation-id: uint }
)

;; Skill Level Requirements
(define-map skill-level-requirements
  { skill-id: uint, level: uint }
  { min-score: uint, prerequisites: (list 5 uint) }
)

;; Read-only functions

;; Get skill details
(define-read-only (get-skill (skill-id uint))
  (map-get? skill-registry { skill-id: skill-id })
)

;; Get assessment details
(define-read-only (get-assessment (assessment-id uint))
  (map-get? assessments { assessment-id: assessment-id })
)

;; Get validation details
(define-read-only (get-validation (validation-id uint))
  (map-get? validations { validation-id: validation-id })
)

;; Get validator profile
(define-read-only (get-validator (validator principal))
  (map-get? validators { validator: validator })
)

;; Get candidate profile
(define-read-only (get-candidate-profile (candidate principal))
  (map-get? candidate-profiles { candidate: candidate })
)

;; Get certification
(define-read-only (get-certification (candidate principal) (skill-id uint))
  (map-get? certifications { candidate: candidate, skill-id: skill-id })
)

;; Check if validator participated in assessment
(define-read-only (has-validator-participated (assessment-id uint) (validator principal))
  (default-to false
    (get participated
      (map-get? assessment-validators
        { assessment-id: assessment-id, validator: validator }
      )
    )
  )
)

;; Calculate candidate skill level based on score
(define-read-only (calculate-skill-level (score uint))
  (if (<= score u40)
    LEVEL-BEGINNER
    (if (<= score u60)
      LEVEL-INTERMEDIATE
      (if (<= score u80)
        LEVEL-ADVANCED
        (if (<= score u95)
          LEVEL-EXPERT
          LEVEL-MASTER
        )
      )
    )
  )
)

;; Get system statistics
(define-read-only (get-system-stats)
  {
    total-skills: (- (var-get next-skill-id) u1),
    total-assessments: (var-get total-assessments),
    total-certifications: (var-get total-certifications),
    next-assessment-id: (var-get next-assessment-id)
  }
)

;; Public functions

;; Register a new skill for assessment
(define-public (register-skill
    (name (string-ascii 100))
    (description (string-ascii 500))
    (category (string-ascii 50))
    (difficulty-level uint)
    (assessment-criteria (string-ascii 64))
  )
  (let (
    (skill-id (var-get next-skill-id))
    (current-time block-height)
  )
    ;; Validate inputs
    (asserts! (and (>= difficulty-level LEVEL-BEGINNER) (<= difficulty-level LEVEL-MASTER)) ERR-INVALID-SCORE)
    
    ;; Register skill
    (map-set skill-registry
      { skill-id: skill-id }
      {
        name: name,
        description: description,
        category: category,
        difficulty-level: difficulty-level,
        assessment-criteria: assessment-criteria,
        creator: tx-sender,
        creation-time: current-time,
        active: true,
        total-assessments: u0
      }
    )
    
    ;; Update counter
    (var-set next-skill-id (+ skill-id u1))
    
    (ok skill-id)
  )
)

;; Register as a validator
(define-public (register-validator
    (specializations (list 10 uint))
    (profile-hash (string-ascii 64))
  )
  (let (
    (current-time block-height)
  )
    ;; Check if validator already registered
    (asserts! (is-none (map-get? validators { validator: tx-sender })) ERR-ALREADY-EXISTS)
    
    ;; Register validator
    (map-set validators
      { validator: tx-sender }
      {
        reputation-score: u100, ;; Starting reputation
        total-validations: u0,
        accurate-validations: u0,
        specializations: specializations,
        registration-time: current-time,
        active: true,
        total-rewards-earned: u0
      }
    )
    
    (ok true)
  )
)

;; Submit assessment for skill verification
(define-public (submit-assessment
    (skill-id uint)
    (assessment-data (string-ascii 64))
  )
  (let (
    (assessment-id (var-get next-assessment-id))
    (skill (unwrap! (map-get? skill-registry { skill-id: skill-id }) ERR-NOT-FOUND))
    (current-time block-height)
  )
    ;; Validate skill is active
    (asserts! (get active skill) ERR-INVALID-STATUS)
    (asserts! (>= (stx-get-balance tx-sender) ASSESSMENT-FEE) ERR-INSUFFICIENT-PAYMENT)
    
    ;; Pay assessment fee
    (try! (stx-transfer? ASSESSMENT-FEE tx-sender CONTRACT-OWNER))
    
    ;; Create assessment
    (map-set assessments
      { assessment-id: assessment-id }
      {
        candidate: tx-sender,
        skill-id: skill-id,
        assessment-data: assessment-data,
        submission-time: current-time,
        status: STATUS-ACTIVE,
        final-score: u0,
        validation-count: u0,
        fee-paid: true,
        certificate-issued: false
      }
    )
    
    ;; Update candidate profile
    (map-set candidate-profiles
      { candidate: tx-sender }
      (merge
        (default-to
          { total-assessments: u0, passed-assessments: u0, total-certifications: u0, 
            skill-points: u0, registration-time: current-time, profile-hash: "" }
          (map-get? candidate-profiles { candidate: tx-sender })
        )
        { total-assessments: (+ (get total-assessments
          (default-to
            { total-assessments: u0, passed-assessments: u0, total-certifications: u0, 
              skill-points: u0, registration-time: current-time, profile-hash: "" }
            (map-get? candidate-profiles { candidate: tx-sender })
          )
        ) u1) }
      )
    )
    
    ;; Update skill statistics
    (map-set skill-registry
      { skill-id: skill-id }
      (merge skill { total-assessments: (+ (get total-assessments skill) u1) })
    )
    
    ;; Update counters
    (var-set next-assessment-id (+ assessment-id u1))
    (var-set total-assessments (+ (var-get total-assessments) u1))
    
    (ok assessment-id)
  )
)

;; Validate an assessment submission
(define-public (validate-assessment
    (assessment-id uint)
    (score uint)
    (feedback-hash (string-ascii 64))
  )
  (let (
    (assessment (unwrap! (map-get? assessments { assessment-id: assessment-id }) ERR-NOT-FOUND))
    (validator-info (unwrap! (map-get? validators { validator: tx-sender }) ERR-UNAUTHORIZED))
    (validation-id (var-get next-validation-id))
    (current-time block-height)
  )
    ;; Validate inputs and permissions
    (asserts! (and (<= score u100) (>= score u0)) ERR-INVALID-SCORE)
    (asserts! (get active validator-info) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status assessment) STATUS-ACTIVE) ERR-ASSESSMENT-CLOSED)
    (asserts! (not (has-validator-participated assessment-id tx-sender)) ERR-ALREADY-VALIDATED)
    (asserts! (not (is-eq tx-sender (get candidate assessment))) ERR-UNAUTHORIZED)
    
    ;; Record validation
    (map-set validations
      { validation-id: validation-id }
      {
        assessment-id: assessment-id,
        validator: tx-sender,
        score: score,
        feedback-hash: feedback-hash,
        validation-time: current-time,
        reward-claimed: false
      }
    )
    
    ;; Mark validator participation
    (map-set assessment-validators
      { assessment-id: assessment-id, validator: tx-sender }
      { participated: true, validation-id: validation-id }
    )
    
    ;; Update assessment validation count
    (let (
      (new-validation-count (+ (get validation-count assessment) u1))
    )
      (map-set assessments
        { assessment-id: assessment-id }
        (merge assessment { validation-count: new-validation-count })
      )
      
      ;; Check if minimum validations reached
      (if (>= new-validation-count MIN-VALIDATORS)
        (begin
          (try! (finalize-assessment assessment-id))
          true
        )
        true
      )
    )
    
    ;; Update validator statistics
    (map-set validators
      { validator: tx-sender }
      (merge validator-info
        { total-validations: (+ (get total-validations validator-info) u1) }
      )
    )
    
    ;; Update counters
    (var-set next-validation-id (+ validation-id u1))
    
    (ok validation-id)
  )
)

;; Finalize assessment and calculate final score
(define-public (finalize-assessment (assessment-id uint))
  (let (
    (assessment (unwrap! (map-get? assessments { assessment-id: assessment-id }) ERR-NOT-FOUND))
  )
    ;; Only finalize if enough validations
    (asserts! (>= (get validation-count assessment) MIN-VALIDATORS) ERR-INSUFFICIENT-VALIDATORS)
    (asserts! (is-eq (get status assessment) STATUS-ACTIVE) ERR-INVALID-STATUS)
    
    ;; Calculate average score (simplified - would need iteration in full implementation)
    (let (
      (final-score u75) ;; Placeholder - would calculate from all validations
      (passed (>= final-score MIN-PASSING-SCORE))
    )
      ;; Update assessment status
      (map-set assessments
        { assessment-id: assessment-id }
        (merge assessment
          {
            status: STATUS-COMPLETED,
            final-score: final-score
          }
        )
      )
      
      ;; Issue certificate if passed and return result
      (if passed
        (begin
          (try! (issue-certificate (get candidate assessment) (get skill-id assessment) final-score))
          (ok true)
        )
        (ok false)
      )
    )
  )
)

;; Issue skill certificate
(define-public (issue-certificate (candidate principal) (skill-id uint) (score uint))
  (let (
    (current-time block-height)
    (skill-level (calculate-skill-level score))
    (expiry-time (+ current-time u52560)) ;; 1 year expiry (approximate blocks)
    (cert-id (var-get total-certifications))
  )
    ;; Validate inputs
    (asserts! (and (<= score u100) (>= score u0)) ERR-INVALID-SCORE)
    
    ;; Issue certification
    (map-set certifications
      { candidate: candidate, skill-id: skill-id }
      {
        certification-id: cert-id,
        score: score,
        level-achieved: skill-level,
        issue-date: current-time,
        expiry-date: expiry-time,
        certificate-hash: "", ;; Would be generated
        verified: true
      }
    )
    
    ;; Update candidate profile
    (let (
      (current-profile (default-to
        { total-assessments: u0, passed-assessments: u0, total-certifications: u0, 
          skill-points: u0, registration-time: current-time, profile-hash: "" }
        (map-get? candidate-profiles { candidate: candidate })
      ))
    )
      (map-set candidate-profiles
        { candidate: candidate }
        (merge current-profile
          {
            passed-assessments: (+ (get passed-assessments current-profile) u1),
            total-certifications: (+ (get total-certifications current-profile) u1),
            skill-points: (+ (get skill-points current-profile) score)
          }
        )
      )
    )
    
    ;; Update global counter
    (var-set total-certifications (+ cert-id u1))
    
    (ok cert-id)
  )
)

;; Claim validation reward
(define-public (claim-validation-reward (validation-id uint))
  (let (
    (validation (unwrap! (map-get? validations { validation-id: validation-id }) ERR-NOT-FOUND))
    (assessment (unwrap! (map-get? assessments { assessment-id: (get assessment-id validation) }) ERR-NOT-FOUND))
  )
    ;; Validate claim
    (asserts! (is-eq tx-sender (get validator validation)) ERR-UNAUTHORIZED)
    (asserts! (not (get reward-claimed validation)) ERR-ALREADY-EXISTS)
    (asserts! (is-eq (get status assessment) STATUS-COMPLETED) ERR-INVALID-STATUS)
    
    ;; Transfer reward
    (try! (stx-transfer? VALIDATION-REWARD CONTRACT-OWNER tx-sender))
    
    ;; Mark reward claimed
    (map-set validations
      { validation-id: validation-id }
      (merge validation { reward-claimed: true })
    )
    
    ;; Update validator statistics
    (let (
      (validator-info (unwrap! (map-get? validators { validator: tx-sender }) ERR-NOT-FOUND))
    )
      (map-set validators
        { validator: tx-sender }
        (merge validator-info
          { total-rewards-earned: (+ (get total-rewards-earned validator-info) VALIDATION-REWARD) }
        )
      )
    )
    
    (ok VALIDATION-REWARD)
  )
)

;; Admin functions

;; Update skill status (admin only)
(define-public (update-skill-status (skill-id uint) (active bool))
  (let (
    (skill (unwrap! (map-get? skill-registry { skill-id: skill-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    
    (map-set skill-registry
      { skill-id: skill-id }
      (merge skill { active: active })
    )
    
    (ok true)
  )
)

;; Update validator status (admin only)
(define-public (update-validator-status (validator principal) (active bool))
  (let (
    (validator-info (unwrap! (map-get? validators { validator: validator }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    
    (map-set validators
      { validator: validator }
      (merge validator-info { active: active })
    )
    
    (ok true)
  )
)


;; title: skill-verification-system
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

