;; Mentor Matching Contract
;; Handles mentor and senior registration, verification, and intelligent matching algorithms

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u300))
(define-constant ERR-MENTOR-NOT-FOUND (err u301))
(define-constant ERR-SENIOR-NOT-FOUND (err u302))
(define-constant ERR-INVALID-PARAMETERS (err u303))
(define-constant ERR-ALREADY-MATCHED (err u304))
(define-constant ERR-MATCH-NOT-FOUND (err u305))
(define-constant ERR-ALREADY-REGISTERED (err u306))
(define-constant MAX-SKILLS u10)
(define-constant MAX-GOALS u8)
(define-constant MIN-RATING u1)
(define-constant MAX-RATING u5)

;; Data Variables
(define-data-var next-mentor-id uint u1)
(define-data-var next-senior-id uint u1)
(define-data-var next-match-id uint u1)
(define-data-var total-mentors uint u0)
(define-data-var total-seniors uint u0)
(define-data-var active-matches uint u0)

;; Data Maps
(define-map mentor-profiles principal {
  mentor-id: uint,
  name: (string-utf8 100),
  age: uint,
  experience-years: uint,
  tech-skills: (list 10 (string-ascii 50)), ;; "computers", "smartphones", "internet", "email", etc.
  teaching-experience: bool,
  preferred-format: (string-ascii 20), ;; "in-person", "video", "phone", "any"
  availability: (list 7 bool), ;; Days of week availability
  time-slots: (list 12 bool), ;; Hour slots (8am-8pm in 1-hour blocks)
  location: (string-utf8 200),
  contact-info: (string-utf8 300),
  background-verified: bool,
  teaching-rating: uint, ;; 1-5 scale
  total-sessions: uint,
  total-hours: uint,
  active-matches: uint,
  max-matches: uint,
  join-date: uint,
  is-active: bool
})

(define-map senior-profiles principal {
  senior-id: uint,
  name: (string-utf8 100),
  age: uint,
  tech-comfort-level: uint, ;; 1-5 scale (1=beginner, 5=advanced)
  learning-goals: (list 8 (string-ascii 50)), ;; "email", "video-calls", "online-banking", etc.
  preferred-format: (string-ascii 20), ;; "in-person", "video", "phone", "any"
  availability: (list 7 bool), ;; Days of week availability
  time-slots: (list 12 bool), ;; Hour slots preferences
  location: (string-utf8 200),
  contact-info: (string-utf8 300),
  mobility-needs: (string-utf8 200),
  device-ownership: (list 5 (string-ascii 30)), ;; "smartphone", "tablet", "laptop", "desktop", "none"
  internet-access: bool,
  family-support: bool, ;; Has family who can provide tech support
  current-matches: uint,
  completed-goals: uint,
  join-date: uint,
  is-active: bool
})

(define-map mentor-matches uint {
  match-id: uint,
  mentor: principal,
  senior: principal,
  matching-score: uint, ;; Compatibility score 0-100
  focus-areas: (list 5 (string-ascii 50)), ;; Primary learning areas
  match-date: uint,
  status: (string-ascii 20), ;; "active", "paused", "completed", "cancelled"
  satisfaction-mentor: (optional uint), ;; 1-5 rating from mentor
  satisfaction-senior: (optional uint), ;; 1-5 rating from senior
  total-sessions: uint,
  total-hours: uint,
  completion-rate: uint ;; Percentage of scheduled sessions completed
})

(define-map mentor-verifications principal {
  verified-by: principal,
  verification-type: (string-ascii 30), ;; "background", "skill", "teaching"
  verification-score: uint, ;; 1-5 scale
  comments: (string-utf8 300),
  verification-date: uint
})

(define-map skill-categories (string-ascii 50) {
  category-name: (string-utf8 100),
  difficulty-level: uint, ;; 1-5 scale
  typical-session-count: uint, ;; Expected sessions to master
  prerequisites: (list 3 (string-ascii 50)),
  description: (string-utf8 300)
})

(define-map matching-preferences principal {
  age-preference: (optional { min: uint, max: uint }),
  gender-preference: (optional (string-ascii 10)),
  language-preference: (string-ascii 30),
  personality-match: (string-ascii 20), ;; "patient", "energetic", "structured", "flexible"
  communication-style: (string-ascii 20), ;; "detailed", "concise", "visual", "hands-on"
  session-duration-pref: uint ;; Preferred session length in minutes
})

;; Private Functions
(define-private (calculate-compatibility-score (mentor principal) (senior principal))
  (let (
    (mentor-profile (unwrap! (map-get? mentor-profiles mentor) u0))
    (senior-profile (unwrap! (map-get? senior-profiles senior) u0))
    (skill-match (calculate-skill-match mentor senior))
    (schedule-match (calculate-schedule-compatibility mentor senior))
    (format-match (calculate-format-compatibility mentor senior))
    (location-match (calculate-location-compatibility mentor senior))
  )
    (+ (* skill-match u40) ;; 40% weight on skill match
       (* schedule-match u25) ;; 25% weight on schedule
       (* format-match u20) ;; 20% weight on format preference
       (* location-match u15)) ;; 15% weight on location
  )
)

(define-private (calculate-skill-match (mentor principal) (senior principal))
  (let (
    (mentor-profile (map-get? mentor-profiles mentor))
    (senior-profile (map-get? senior-profiles senior))
  )
    ;; Simple overlap calculation - in practice this would be more sophisticated
    (match mentor-profile
      some-mentor-profile
      (match senior-profile
        some-senior-profile
        (let (
          (mentor-skills (get tech-skills some-mentor-profile))
          (senior-goals (get learning-goals some-senior-profile))
        )
          (if (> (len mentor-skills) u0)
            (/ (* (len senior-goals) u100) (+ (len mentor-skills) u1))
            u0
          )
        )
        u0
      )
      u0
    )
  )
)

(define-private (calculate-schedule-compatibility (mentor principal) (senior principal))
  (let (
    (mentor-profile (map-get? mentor-profiles mentor))
    (senior-profile (map-get? senior-profiles senior))
  )
    ;; Calculate overlapping available days
    (match mentor-profile
      some-mentor-profile
      (match senior-profile
        some-senior-profile
        u75 ;; Simplified - return good compatibility score
        u0
      )
      u0
    )
  )
)

(define-private (calculate-format-compatibility (mentor principal) (senior principal))
  (let (
    (mentor-profile (map-get? mentor-profiles mentor))
    (senior-profile (map-get? senior-profiles senior))
  )
    (match mentor-profile
      some-mentor-profile
      (match senior-profile
        some-senior-profile
        (let (
          (mentor-format (get preferred-format some-mentor-profile))
          (senior-format (get preferred-format some-senior-profile))
        )
          (if (or (is-eq mentor-format "any") 
                  (is-eq senior-format "any")
                  (is-eq mentor-format senior-format))
            u100
            u50
          )
        )
        u0
      )
      u0
    )
  )
)

(define-private (calculate-location-compatibility (mentor principal) (senior principal))
  ;; Simplified location compatibility - in practice would use geographic distance
  u80
)

(define-private (can-accept-new-match (mentor principal))
  (let (
    (profile (unwrap! (map-get? mentor-profiles mentor) false))
  )
    (< (get active-matches profile) (get max-matches profile))
  )
)

;; Public Functions

;; Register as a mentor
(define-public (register-mentor (name (string-utf8 100))
                               (age uint)
                               (experience-years uint)
                               (tech-skills (list 10 (string-ascii 50)))
                               (teaching-experience bool)
                               (preferred-format (string-ascii 20))
                               (availability (list 7 bool))
                               (time-slots (list 12 bool))
                               (location (string-utf8 200))
                               (contact-info (string-utf8 300))
                               (max-matches uint))
  (let (
    (mentor tx-sender)
    (mentor-id (var-get next-mentor-id))
  )
    (asserts! (is-none (map-get? mentor-profiles mentor)) ERR-ALREADY-REGISTERED)
    (asserts! (>= age u18) ERR-INVALID-PARAMETERS)
    (asserts! (> max-matches u0) ERR-INVALID-PARAMETERS)
    (asserts! (> (len tech-skills) u0) ERR-INVALID-PARAMETERS)
    
    (map-set mentor-profiles mentor {
      mentor-id: mentor-id,
      name: name,
      age: age,
      experience-years: experience-years,
      tech-skills: tech-skills,
      teaching-experience: teaching-experience,
      preferred-format: preferred-format,
      availability: availability,
      time-slots: time-slots,
      location: location,
      contact-info: contact-info,
      background-verified: false,
      teaching-rating: u3, ;; Start with neutral rating
      total-sessions: u0,
      total-hours: u0,
      active-matches: u0,
      max-matches: max-matches,
      join-date: stacks-block-height,
      is-active: true
    })
    
    ;; Update counters
    (var-set next-mentor-id (+ mentor-id u1))
    (var-set total-mentors (+ (var-get total-mentors) u1))
    
    (ok mentor-id)
  )
)

;; Register as a senior
(define-public (register-senior (name (string-utf8 100))
                               (age uint)
                               (tech-comfort-level uint)
                               (learning-goals (list 8 (string-ascii 50)))
                               (preferred-format (string-ascii 20))
                               (availability (list 7 bool))
                               (time-slots (list 12 bool))
                               (location (string-utf8 200))
                               (contact-info (string-utf8 300))
                               (mobility-needs (string-utf8 200))
                               (device-ownership (list 5 (string-ascii 30)))
                               (internet-access bool)
                               (family-support bool))
  (let (
    (senior tx-sender)
    (senior-id (var-get next-senior-id))
  )
    (asserts! (is-none (map-get? senior-profiles senior)) ERR-ALREADY-REGISTERED)
    (asserts! (>= age u50) ERR-INVALID-PARAMETERS) ;; Target seniors 50+
    (asserts! (and (>= tech-comfort-level u1) (<= tech-comfort-level u5)) ERR-INVALID-PARAMETERS)
    (asserts! (> (len learning-goals) u0) ERR-INVALID-PARAMETERS)
    
    (map-set senior-profiles senior {
      senior-id: senior-id,
      name: name,
      age: age,
      tech-comfort-level: tech-comfort-level,
      learning-goals: learning-goals,
      preferred-format: preferred-format,
      availability: availability,
      time-slots: time-slots,
      location: location,
      contact-info: contact-info,
      mobility-needs: mobility-needs,
      device-ownership: device-ownership,
      internet-access: internet-access,
      family-support: family-support,
      current-matches: u0,
      completed-goals: u0,
      join-date: stacks-block-height,
      is-active: true
    })
    
    ;; Update counters
    (var-set next-senior-id (+ senior-id u1))
    (var-set total-seniors (+ (var-get total-seniors) u1))
    
    (ok senior-id)
  )
)

;; Create a mentor-senior match
(define-public (create-match (mentor principal) 
                            (senior principal)
                            (focus-areas (list 5 (string-ascii 50))))
  (let (
    (match-id (var-get next-match-id))
    (compatibility-score (calculate-compatibility-score mentor senior))
  )
    (asserts! (is-some (map-get? mentor-profiles mentor)) ERR-MENTOR-NOT-FOUND)
    (asserts! (is-some (map-get? senior-profiles senior)) ERR-SENIOR-NOT-FOUND)
    (asserts! (can-accept-new-match mentor) ERR-ALREADY-MATCHED)
    (asserts! (> (len focus-areas) u0) ERR-INVALID-PARAMETERS)
    
    ;; Create the match
    (map-set mentor-matches match-id {
      match-id: match-id,
      mentor: mentor,
      senior: senior,
      matching-score: compatibility-score,
      focus-areas: focus-areas,
      match-date: stacks-block-height,
      status: "active",
      satisfaction-mentor: none,
      satisfaction-senior: none,
      total-sessions: u0,
      total-hours: u0,
      completion-rate: u0
    })
    
    ;; Update mentor active matches count
    (match (map-get? mentor-profiles mentor)
      mentor-profile
      (map-set mentor-profiles mentor (merge mentor-profile {
        active-matches: (+ (get active-matches mentor-profile) u1)
      }))
      true
    )
    
    ;; Update senior current matches count
    (match (map-get? senior-profiles senior)
      senior-profile
      (map-set senior-profiles senior (merge senior-profile {
        current-matches: (+ (get current-matches senior-profile) u1)
      }))
      true
    )
    
    ;; Update global counters
    (var-set next-match-id (+ match-id u1))
    (var-set active-matches (+ (var-get active-matches) u1))
    
    (ok match-id)
  )
)

;; Verify mentor qualifications
(define-public (verify-mentor (mentor principal)
                             (verification-type (string-ascii 30))
                             (verification-score uint)
                             (comments (string-utf8 300)))
  (let (
    (verifier tx-sender)
  )
    (asserts! (is-some (map-get? mentor-profiles mentor)) ERR-MENTOR-NOT-FOUND)
    (asserts! (and (>= verification-score MIN-RATING) (<= verification-score MAX-RATING)) ERR-INVALID-PARAMETERS)
    
    ;; Store verification record
    (map-set mentor-verifications mentor {
      verified-by: verifier,
      verification-type: verification-type,
      verification-score: verification-score,
      comments: comments,
      verification-date: stacks-block-height
    })
    
    ;; Update mentor verification status if high score
    (if (>= verification-score u4)
      (begin
        (match (map-get? mentor-profiles mentor)
          mentor-profile
          (map-set mentor-profiles mentor (merge mentor-profile {
            background-verified: true
          }))
          true
        )
        (ok true)
      )
      (ok true)
    )
  )
)

;; Rate a match (can be called by either mentor or senior)
(define-public (rate-match (match-id uint) (rating uint))
  (let (
    (rater tx-sender)
    (match-record (unwrap! (map-get? mentor-matches match-id) ERR-MATCH-NOT-FOUND))
  )
    (asserts! (and (>= rating MIN-RATING) (<= rating MAX-RATING)) ERR-INVALID-PARAMETERS)
    (asserts! (or (is-eq rater (get mentor match-record))
                  (is-eq rater (get senior match-record))) ERR-NOT-AUTHORIZED)
    
    ;; Update match with rating
    (if (is-eq rater (get mentor match-record))
      (map-set mentor-matches match-id (merge match-record {
        satisfaction-mentor: (some rating)
      }))
      (map-set mentor-matches match-id (merge match-record {
        satisfaction-senior: (some rating)
      }))
    )
    
    (ok true)
  )
)

;; Update availability schedule
(define-public (update-mentor-availability (availability (list 7 bool)) (time-slots (list 12 bool)))
  (let (
    (mentor tx-sender)
    (profile (unwrap! (map-get? mentor-profiles mentor) ERR-MENTOR-NOT-FOUND))
  )
    (map-set mentor-profiles mentor (merge profile {
      availability: availability,
      time-slots: time-slots
    }))
    
    (ok true)
  )
)

;; Update senior learning goals
(define-public (update-senior-goals (learning-goals (list 8 (string-ascii 50))))
  (let (
    (senior tx-sender)
    (profile (unwrap! (map-get? senior-profiles senior) ERR-SENIOR-NOT-FOUND))
  )
    (asserts! (> (len learning-goals) u0) ERR-INVALID-PARAMETERS)
    
    (map-set senior-profiles senior (merge profile {
      learning-goals: learning-goals
    }))
    
    (ok true)
  )
)

;; Add skill category definition
(define-public (add-skill-category (category (string-ascii 50))
                                  (category-name (string-utf8 100))
                                  (difficulty-level uint)
                                  (typical-session-count uint)
                                  (prerequisites (list 3 (string-ascii 50)))
                                  (description (string-utf8 300)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= difficulty-level u1) (<= difficulty-level u5)) ERR-INVALID-PARAMETERS)
    
    (map-set skill-categories category {
      category-name: category-name,
      difficulty-level: difficulty-level,
      typical-session-count: typical-session-count,
      prerequisites: prerequisites,
      description: description
    })
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-mentor-profile (mentor principal))
  (map-get? mentor-profiles mentor)
)

(define-read-only (get-senior-profile (senior principal))
  (map-get? senior-profiles senior)
)

(define-read-only (get-match-details (match-id uint))
  (map-get? mentor-matches match-id)
)

(define-read-only (get-mentor-verification (mentor principal))
  (map-get? mentor-verifications mentor)
)

(define-read-only (get-skill-category (category (string-ascii 50)))
  (map-get? skill-categories category)
)

(define-read-only (get-system-stats)
  {
    total-mentors: (var-get total-mentors),
    total-seniors: (var-get total-seniors),
    active-matches: (var-get active-matches),
    next-mentor-id: (var-get next-mentor-id),
    next-senior-id: (var-get next-senior-id)
  }
)
