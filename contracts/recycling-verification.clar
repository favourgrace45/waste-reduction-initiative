;; recycling-verification  
;; Verify proper recycling and composting practices

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u800))
(define-constant ERR_INVALID_SUBMISSION (err u801))
(define-constant ERR_ALREADY_VERIFIED (err u802))

;; data vars
(define-data-var verification-counter uint u0)
(define-data-var verification-reward uint u25)

;; data maps
(define-map recycling-submissions
  uint
  {
    user: principal,
    material-type: (string-ascii 30),
    quantity: uint,
    photo-evidence: (buff 32),
    location: (string-ascii 100),
    timestamp: uint,
    verified: bool,
    verifier: (optional principal),
    verification-notes: (string-utf8 200)
  }
)

(define-map user-recycling-stats
  principal
  {
    total-submissions: uint,
    verified-submissions: uint,
    total-recycled: uint,
    verification-score: uint,
    rewards-earned: uint
  }
)

(define-map recycling-facilities
  (string-ascii 50)
  {
    name: (string-utf8 100),
    location: (string-ascii 100),
    accepted-materials: (list 20 (string-ascii 30)),
    verification-required: bool,
    active: bool
  }
)

;; public functions

;; Submit recycling activity for verification
(define-public (submit-recycling
  (material-type (string-ascii 30))
  (quantity uint)
  (photo-evidence (buff 32))
  (location (string-ascii 100)))
  (let (
    (submission-id (+ (var-get verification-counter) u1))
    (user-stats (default-to 
      { total-submissions: u0, verified-submissions: u0, total-recycled: u0, verification-score: u100, rewards-earned: u0 }
      (map-get? user-recycling-stats tx-sender)
    ))
  )
    (asserts! (> quantity u0) ERR_INVALID_SUBMISSION)
    (asserts! (is-valid-material-type material-type) ERR_INVALID_SUBMISSION)
    
    (map-set recycling-submissions submission-id {
      user: tx-sender,
      material-type: material-type,
      quantity: quantity,
      photo-evidence: photo-evidence,
      location: location,
      timestamp: stacks-block-height,
      verified: false,
      verifier: none,
      verification-notes: u""
    })
    
    (map-set user-recycling-stats tx-sender
      (merge user-stats {
        total-submissions: (+ (get total-submissions user-stats) u1)
      })
    )
    
    (var-set verification-counter submission-id)
    (ok submission-id)
  )
)

;; Verify a recycling submission
(define-public (verify-submission
  (submission-id uint)
  (approved bool)
  (notes (string-utf8 200)))
  (let (
    (submission (unwrap! (map-get? recycling-submissions submission-id) ERR_INVALID_SUBMISSION))
    (user (get user submission))
    (user-stats (unwrap-panic (map-get? user-recycling-stats user)))
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (not (get verified submission)) ERR_ALREADY_VERIFIED)
    
    (map-set recycling-submissions submission-id
      (merge submission {
        verified: true,
        verifier: (some tx-sender),
        verification-notes: notes
      })
    )
    
    (if approved
      (begin
        (let (
          (reward (* (get quantity submission) (var-get verification-reward)))
        )
          (map-set user-recycling-stats user
            (merge user-stats {
              verified-submissions: (+ (get verified-submissions user-stats) u1),
              total-recycled: (+ (get total-recycled user-stats) (get quantity submission)),
              rewards-earned: (+ (get rewards-earned user-stats) reward)
            })
          )
        )
      )
      false
    )
    
    (ok approved)
  )
)

;; Register recycling facility
(define-public (register-facility
  (facility-id (string-ascii 50))
  (name (string-utf8 100))
  (location (string-ascii 100))
  (accepted-materials (list 20 (string-ascii 30)))
  (verification-required bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (map-set recycling-facilities facility-id {
      name: name,
      location: location,
      accepted-materials: accepted-materials,
      verification-required: verification-required,
      active: true
    })
    
    (ok true)
  )
)

;; Update verification reward
(define-public (update-verification-reward (new-reward uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set verification-reward new-reward)
    (ok true)
  )
)

;; read only functions

(define-read-only (get-submission (submission-id uint))
  (map-get? recycling-submissions submission-id)
)

(define-read-only (get-user-stats (user principal))
  (map-get? user-recycling-stats user)
)

(define-read-only (get-facility (facility-id (string-ascii 50)))
  (map-get? recycling-facilities facility-id)
)

(define-read-only (get-verification-count)
  (var-get verification-counter)
)

(define-read-only (get-current-reward-rate)
  (var-get verification-reward)
)

;; private functions

(define-private (is-valid-material-type (material-type (string-ascii 30)))
  (or
    (is-eq material-type "plastic")
    (is-eq material-type "glass")
    (is-eq material-type "metal")
    (is-eq material-type "paper")
    (is-eq material-type "cardboard")
    (is-eq material-type "electronics")
    (is-eq material-type "organic")
    (is-eq material-type "textile")
  )
)

