;; waste-tracking
;; Track household and business waste reduction efforts

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u700))
(define-constant ERR_USER_NOT_FOUND (err u701))
(define-constant ERR_INVALID_DATA (err u702))
(define-constant ERR_ALREADY_SUBMITTED (err u703))

;; data vars
(define-data-var waste-log-count uint u0)
(define-data-var reward-rate uint u50) ;; reward per kg reduction
(define-data-var total-waste-saved uint u0)

;; data maps
(define-map waste-logs
  uint
  {
    user: principal,
    waste-type: (string-ascii 20), ;; landfill, recycling, compost
    amount: uint, ;; in grams
    previous-amount: uint, ;; to track reduction
    timestamp: uint,
    verified: bool,
    verification-method: (string-ascii 30),
    location-data: (optional (buff 32)),
    photo-hash: (optional (buff 32)),
    notes: (string-utf8 200)
  }
)

(define-map user-profiles
  principal
  {
    name: (string-utf8 100),
    household-size: uint,
    account-type: (string-ascii 20), ;; residential, business, institutional
    baseline-waste: uint,
    total-logs: uint,
    total-reduction: uint,
    reward-points: uint,
    verified-status: bool
  }
)

(define-map weekly-records
  { user: principal, year: uint, week: uint }
  {
    landfill: uint,
    recycling: uint,
    compost: uint,
    total-waste: uint,
    reduction-from-previous: int,
    completed: bool
  }
)

(define-map waste-categories
  (string-ascii 30)
  {
    description: (string-utf8 200),
    waste-factor: uint, ;; environmental impact factor
    recyclable: bool,
    compostable: bool
  }
)

(define-map community-challenges
  uint 
  {
    title: (string-utf8 100),
    description: (string-utf8 500),
    start-date: uint,
    end-date: uint,
    target-reduction: uint,
    current-progress: uint,
    participants: uint,
    reward-pool: uint,
    status: (string-ascii 20) ;; active, completed, failed
  }
)

;; public functions

;; Register new user profile
(define-public (register-user
  (name (string-utf8 100))
  (household-size uint)
  (account-type (string-ascii 20))
  (baseline-waste uint))
  (begin
    (asserts! (> (len name) u0) ERR_INVALID_DATA)
    (asserts! (> household-size u0) ERR_INVALID_DATA)
    (asserts! (is-valid-account-type account-type) ERR_INVALID_DATA)
    (asserts! (>= baseline-waste u1000) ERR_INVALID_DATA) ;; at least 1kg baseline
    
    (map-set user-profiles tx-sender {
      name: name,
      household-size: household-size,
      account-type: account-type,
      baseline-waste: baseline-waste,
      total-logs: u0,
      total-reduction: u0,
      reward-points: u0,
      verified-status: false
    })
    
    (ok true)
  )
)

;; Log waste data
(define-public (log-waste
  (waste-type (string-ascii 20))
  (amount uint)
  (previous-amount uint)
  (photo-hash (optional (buff 32)))
  (location-data (optional (buff 32)))
  (notes (string-utf8 200)))
  (let (
    (log-id (+ (var-get waste-log-count) u1))
    (user-data (unwrap! (map-get? user-profiles tx-sender) ERR_USER_NOT_FOUND))
  )
    (asserts! (is-valid-waste-type waste-type) ERR_INVALID_DATA)
    
    ;; Record the waste log
    (map-set waste-logs log-id {
      user: tx-sender,
      waste-type: waste-type,
      amount: amount,
      previous-amount: previous-amount,
      timestamp: stacks-block-height,
      verified: false,
      verification-method: "self-reported",
      location-data: location-data,
      photo-hash: photo-hash,
      notes: notes
    })
    
    ;; Calculate reduction
    (let (
      (reduction (if (> previous-amount amount) (- previous-amount amount) u0))
    )
      ;; Update user statistics
      (map-set user-profiles tx-sender
        (merge user-data {
          total-logs: (+ (get total-logs user-data) u1),
          total-reduction: (+ (get total-reduction user-data) reduction),
          reward-points: (+ (get reward-points user-data) (calculate-rewards reduction))
        })
      )
      
      ;; Update global waste reduction statistics
      (var-set total-waste-saved (+ (var-get total-waste-saved) reduction))
      
      ;; Update weekly records (simplified implementation)
      (update-weekly-records tx-sender waste-type amount reduction)
      
      (var-set waste-log-count log-id)
      (ok { log-id: log-id, reduction: reduction, rewards-earned: (calculate-rewards reduction) })
    )
  )
)

;; Verify waste log (by authorized verifier)
(define-public (verify-waste-log
  (log-id uint)
  (verification-method (string-ascii 30)))
  (let (
    (waste-log (unwrap! (map-get? waste-logs log-id) ERR_USER_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED) ;; In real system would check for verifier status
    (asserts! (not (get verified waste-log)) ERR_ALREADY_SUBMITTED)
    
    ;; Update the waste log
    (map-set waste-logs log-id
      (merge waste-log {
        verified: true,
        verification-method: verification-method
      })
    )
    
    ;; Update user verified status if this is their first verification
    (let (
      (user (get user waste-log))
      (user-profile (unwrap-panic (map-get? user-profiles user)))
    )
      (if (not (get verified-status user-profile))
        (map-set user-profiles user
          (merge user-profile { verified-status: true })
        )
        true
      )
    )
    
    (ok true)
  )
)

;; Add new waste category
(define-public (add-waste-category
  (category-name (string-ascii 30))
  (description (string-utf8 200))
  (waste-factor uint)
  (recyclable bool)
  (compostable bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (> (len category-name) u0) ERR_INVALID_DATA)
    
    (map-set waste-categories category-name {
      description: description,
      waste-factor: waste-factor,
      recyclable: recyclable,
      compostable: compostable
    })
    
    (ok true)
  )
)

;; Create community challenge
(define-public (create-challenge
  (title (string-utf8 100))
  (description (string-utf8 500))
  (start-date uint)
  (end-date uint)
  (target-reduction uint)
  (reward-pool uint))
  (let (
    (challenge-id (+ (var-get waste-log-count) u10000)) ;; Use separate ID range
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED) 
    (asserts! (> end-date start-date) ERR_INVALID_DATA)
    (asserts! (> target-reduction u0) ERR_INVALID_DATA)
    
    (map-set community-challenges challenge-id {
      title: title,
      description: description,
      start-date: start-date,
      end-date: end-date,
      target-reduction: target-reduction,
      current-progress: u0,
      participants: u0,
      reward-pool: reward-pool,
      status: "active"
    })
    
    (ok challenge-id)
  )
)

;; Join community challenge
(define-public (join-challenge (challenge-id uint))
  (let (
    (challenge (unwrap! (map-get? community-challenges challenge-id) ERR_USER_NOT_FOUND))
    (current-block stacks-block-height)
  )
    (asserts! (is-some (map-get? user-profiles tx-sender)) ERR_USER_NOT_FOUND)
    (asserts! (is-eq (get status challenge) "active") ERR_INVALID_DATA)
    (asserts! (and (>= current-block (get start-date challenge)) (< current-block (get end-date challenge))) ERR_INVALID_DATA)
    
    (map-set community-challenges challenge-id
      (merge challenge { participants: (+ (get participants challenge) u1) })
    )
    
    (ok true)
  )
)

;; Update challenge progress
(define-public (update-challenge-progress (challenge-id uint) (additional-reduction uint))
  (let (
    (challenge (unwrap! (map-get? community-challenges challenge-id) ERR_USER_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status challenge) "active") ERR_INVALID_DATA)
    
    (let (
      (new-progress (+ (get current-progress challenge) additional-reduction))
      (target-reached (>= new-progress (get target-reduction challenge)))
    )
      (map-set community-challenges challenge-id
        (merge challenge {
          current-progress: new-progress,
          status: (if target-reached "completed" (get status challenge))
        })
      )
      
      (ok { target-reached: target-reached })
    )
  )
)

;; read only functions

;; Get user profile
(define-read-only (get-user-profile (user principal))
  (map-get? user-profiles user)
)

;; Get waste log
(define-read-only (get-waste-log (log-id uint))
  (map-get? waste-logs log-id)
)

;; Get weekly record
(define-read-only (get-weekly-record (user principal) (year uint) (week uint))
  (map-get? weekly-records { user: user, year: year, week: week })
)

;; Get waste category
(define-read-only (get-waste-category (category-name (string-ascii 30)))
  (map-get? waste-categories category-name)
)

;; Get challenge details
(define-read-only (get-challenge (challenge-id uint))
  (map-get? community-challenges challenge-id)
)

;; Get total waste reduction
(define-read-only (get-total-reduction)
  (var-get total-waste-saved)
)

;; Get user ranking (simplified)
(define-read-only (get-user-rank (user principal))
  (match (map-get? user-profiles user)
    profile (get total-reduction profile)
    u0
  )
)

;; private functions

;; Calculate rewards based on reduction
(define-private (calculate-rewards (reduction uint))
  (/ (* reduction (var-get reward-rate)) u1000) ;; 50 points per kg (1000g) of reduction
)

;; Update weekly records
(define-private (update-weekly-records (user principal) (waste-type (string-ascii 20)) (amount uint) (reduction uint))
  (let (
    (year u2023) ;; Simplified - would extract from current time
    (week u1) ;; Simplified - would calculate from current time
    (record (default-to 
      { landfill: u0, recycling: u0, compost: u0, total-waste: u0, reduction-from-previous: 0, completed: false }
      (map-get? weekly-records { user: user, year: year, week: week })
    ))
  )
    ;; Update specific waste type
    (let (
      (updated-record 
        (if (is-eq waste-type "landfill")
          (merge record { landfill: (+ (get landfill record) amount) })
          (if (is-eq waste-type "recycling")
            (merge record { recycling: (+ (get recycling record) amount) })
            (if (is-eq waste-type "compost")
              (merge record { compost: (+ (get compost record) amount) })
              record
            )
          )
        )
      )
      (total-amount (+ (get landfill updated-record) (get recycling updated-record) (get compost updated-record)))
      (reduction-int (to-int reduction)) ;; Convert to signed integer
    )
      (map-set weekly-records 
        { user: user, year: year, week: week }
        (merge updated-record {
          total-waste: total-amount,
          reduction-from-previous: (+ (get reduction-from-previous record) reduction-int)
        })
      )
    )
  )
)

;; Validate account type
(define-private (is-valid-account-type (account-type (string-ascii 20)))
  (or
    (is-eq account-type "residential")
    (is-eq account-type "business")
    (is-eq account-type "institutional")
  )
)

;; Validate waste type
(define-private (is-valid-waste-type (waste-type (string-ascii 20)))
  (or
    (is-eq waste-type "landfill")
    (is-eq waste-type "recycling")
    (is-eq waste-type "compost")
    (is-eq waste-type "hazardous")
    (is-eq waste-type "electronic")
  )
)

