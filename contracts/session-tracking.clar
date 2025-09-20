;; Session Tracking Contract
;; Manages session scheduling, progress monitoring, resource sharing, and achievement tracking

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u400))
(define-constant ERR-SESSION-NOT-FOUND (err u401))
(define-constant ERR-MATCH-NOT-FOUND (err u402))
(define-constant ERR-INVALID-PARAMETERS (err u403))
(define-constant ERR-SESSION-ALREADY-COMPLETED (err u404))
(define-constant ERR-RESOURCE-NOT-FOUND (err u405))
(define-constant ERR-ACHIEVEMENT-NOT-FOUND (err u406))
(define-constant MIN-SESSION-MINUTES u15)
(define-constant MAX-SESSION-MINUTES u180)
(define-constant MIN-RATING u1)
(define-constant MAX-RATING u5)

;; Data Variables
(define-data-var next-session-id uint u1)
(define-data-var next-resource-id uint u1)
(define-data-var next-achievement-id uint u1)
(define-data-var total-sessions uint u0)
(define-data-var total-completed-sessions uint u0)
(define-data-var total-session-hours uint u0)

;; Data Maps
(define-map learning-sessions uint {
  session-id: uint,
  match-id: uint,
  mentor: principal,
  senior: principal,
  scheduled-date: uint,
  scheduled-duration: uint, ;; minutes
  session-format: (string-ascii 20), ;; "in-person", "video", "phone"
  location: (string-utf8 200),
  topics: (list 5 (string-ascii 50)),
  learning-objectives: (list 3 (string-utf8 100)),
  status: (string-ascii 20), ;; "scheduled", "in-progress", "completed", "cancelled", "no-show"
  actual-start-time: (optional uint),
  actual-end-time: (optional uint),
  actual-duration: (optional uint),
  session-notes: (optional (string-utf8 500)),
  homework-assigned: (optional (string-utf8 300)),
  next-session-topics: (optional (list 3 (string-ascii 50))),
  mentor-rating: (optional uint), ;; 1-5 scale from senior
  senior-engagement: (optional uint), ;; 1-5 scale from mentor
  technical-issues: bool,
  created-date: uint
})

(define-map session-progress uint {
  session-id: uint,
  skills-practiced: (list 8 (string-ascii 50)),
  competency-before: (list 8 uint), ;; 1-5 scale for each skill
  competency-after: (list 8 uint), ;; 1-5 scale for each skill
  goals-achieved: (list 5 (string-ascii 50)),
  challenges-faced: (list 3 (string-utf8 150)),
  breakthrough-moments: (optional (string-utf8 200)),
  confidence-level: uint, ;; 1-10 scale
  homework-completion: (optional uint), ;; 0-100 percentage
  practice-time: (optional uint), ;; minutes between sessions
  questions-asked: uint,
  concepts-mastered: (list 5 (string-ascii 50))
})

(define-map learning-resources uint {
  resource-id: uint,
  title: (string-utf8 100),
  resource-type: (string-ascii 30), ;; "video", "article", "tutorial", "practice", "cheat-sheet"
  topic-area: (string-ascii 50),
  difficulty-level: uint, ;; 1-5 scale
  url: (optional (string-utf8 200)),
  description: (string-utf8 300),
  estimated-time: uint, ;; minutes to complete
  prerequisites: (list 3 (string-ascii 50)),
  target-audience: (string-ascii 30), ;; "beginner", "intermediate", "advanced", "all"
  created-by: principal,
  usage-count: uint,
  average-rating: uint, ;; 1-5 scale
  is-active: bool,
  created-date: uint
})

(define-map session-resources { session-id: uint, resource-id: uint } {
  assigned-by: principal,
  assignment-date: uint,
  completion-status: (string-ascii 20), ;; "assigned", "in-progress", "completed", "skipped"
  completion-date: (optional uint),
  usefulness-rating: (optional uint), ;; 1-5 scale
  notes: (optional (string-utf8 200))
})

(define-map achievements uint {
  achievement-id: uint,
  name: (string-utf8 100),
  description: (string-utf8 300),
  category: (string-ascii 30), ;; "milestone", "streak", "skill", "social", "special"
  icon: (string-ascii 50),
  requirements: (string-utf8 400),
  points-value: uint,
  rarity: (string-ascii 20), ;; "common", "uncommon", "rare", "epic", "legendary"
  is-active: bool,
  created-date: uint
})

(define-map senior-achievements { senior: principal, achievement-id: uint } {
  earned-date: uint,
  session-id: (optional uint), ;; Session where achievement was earned
  mentor: (optional principal), ;; Mentor who helped achieve this
  celebration-message: (optional (string-utf8 200))
})

(define-map senior-progress principal {
  total-sessions: uint,
  total-hours: uint,
  current-streak: uint, ;; Consecutive weeks with sessions
  longest-streak: uint,
  skills-learned: (list 15 (string-ascii 50)),
  competency-levels: (list 15 uint), ;; Current level for each skill
  favorite-topics: (list 5 (string-ascii 50)),
  goals-completed: uint,
  total-achievements: uint,
  total-points: uint,
  confidence-growth: uint, ;; Overall confidence improvement
  last-session-date: (optional uint),
  preferred-session-length: uint,
  learning-style: (optional (string-ascii 30)) ;; "visual", "auditory", "kinesthetic", "reading"
})

;; Private Functions
(define-private (calculate-skill-improvement (before-scores (list 8 uint)) (after-scores (list 8 uint)))
  ;; Simplified calculation - sum the improvements
  (let (
    (total-before (fold + before-scores u0))
    (total-after (fold + after-scores u0))
  )
    (if (> total-before u0)
      (/ (* (- total-after total-before) u100) total-before)
      u0
    )
  )
)

(define-private (check-achievement-criteria (senior principal) (achievement-id uint))
  (let (
    (achievement (unwrap! (map-get? achievements achievement-id) false))
    (progress (unwrap! (map-get? senior-progress senior) false))
  )
    ;; Simplified achievement checking - in practice would have complex rules
    (if (is-eq (get category achievement) "milestone")
      (>= (get total-sessions progress) u5) ;; 5 sessions milestone
      (if (is-eq (get category achievement) "streak")
        (>= (get current-streak progress) u4) ;; 4-week streak
        (if (is-eq (get category achievement) "skill")
          (>= (len (get skills-learned progress)) u3) ;; 3 skills learned
          true ;; Default to true for other categories
        )
      )
    )
  )
)

(define-private (award-achievement (senior principal) (achievement-id uint) (session-id (optional uint)))
  (let (
    (achievement (unwrap! (map-get? achievements achievement-id) (ok false)))
  )
    ;; Record the achievement
    (map-set senior-achievements { senior: senior, achievement-id: achievement-id } {
      earned-date: stacks-block-height,
      session-id: session-id,
      mentor: none,
      celebration-message: none
    })
    
    ;; Update senior progress
    (match (map-get? senior-progress senior)
      progress
      (map-set senior-progress senior (merge progress {
        total-achievements: (+ (get total-achievements progress) u1),
        total-points: (+ (get total-points progress) (get points-value achievement))
      }))
      true
    )
    
    (ok true)
  )
)

;; Public Functions

;; Schedule a learning session
(define-public (schedule-session (match-id uint)
                                (scheduled-date uint)
                                (scheduled-duration uint)
                                (session-format (string-ascii 20))
                                (location (string-utf8 200))
                                (topics (list 5 (string-ascii 50)))
                                (learning-objectives (list 3 (string-utf8 100))))
  (let (
    (session-id (var-get next-session-id))
    (scheduler tx-sender)
  )
    (asserts! (and (>= scheduled-duration MIN-SESSION-MINUTES) 
                   (<= scheduled-duration MAX-SESSION-MINUTES)) ERR-INVALID-PARAMETERS)
    (asserts! (> (len topics) u0) ERR-INVALID-PARAMETERS)
    (asserts! (> (len learning-objectives) u0) ERR-INVALID-PARAMETERS)
    
    (map-set learning-sessions session-id {
      session-id: session-id,
      match-id: match-id,
      mentor: scheduler, ;; Assuming scheduler is mentor for now
      senior: scheduler, ;; This would be retrieved from match in practice
      scheduled-date: scheduled-date,
      scheduled-duration: scheduled-duration,
      session-format: session-format,
      location: location,
      topics: topics,
      learning-objectives: learning-objectives,
      status: "scheduled",
      actual-start-time: none,
      actual-end-time: none,
      actual-duration: none,
      session-notes: none,
      homework-assigned: none,
      next-session-topics: none,
      mentor-rating: none,
      senior-engagement: none,
      technical-issues: false,
      created-date: stacks-block-height
    })
    
    ;; Update counters
    (var-set next-session-id (+ session-id u1))
    (var-set total-sessions (+ (var-get total-sessions) u1))
    
    (ok session-id)
  )
)

;; Start a session
(define-public (start-session (session-id uint))
  (let (
    (session (unwrap! (map-get? learning-sessions session-id) ERR-SESSION-NOT-FOUND))
    (starter tx-sender)
  )
    (asserts! (or (is-eq starter (get mentor session)) (is-eq starter (get senior session))) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status session) "scheduled") ERR-INVALID-PARAMETERS)
    
    (map-set learning-sessions session-id (merge session {
      status: "in-progress",
      actual-start-time: (some stacks-block-height)
    }))
    
    (ok true)
  )
)

;; Complete a session with notes and ratings
(define-public (complete-session (session-id uint)
                                (actual-duration uint)
                                (session-notes (string-utf8 500))
                                (homework-assigned (optional (string-utf8 300)))
                                (next-session-topics (optional (list 3 (string-ascii 50))))
                                (technical-issues bool))
  (let (
    (session (unwrap! (map-get? learning-sessions session-id) ERR-SESSION-NOT-FOUND))
    (completer tx-sender)
  )
    (asserts! (or (is-eq completer (get mentor session)) (is-eq completer (get senior session))) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status session) "in-progress") ERR-INVALID-PARAMETERS)
    (asserts! (> actual-duration u0) ERR-INVALID-PARAMETERS)
    
    (map-set learning-sessions session-id (merge session {
      status: "completed",
      actual-end-time: (some stacks-block-height),
      actual-duration: (some actual-duration),
      session-notes: (some session-notes),
      homework-assigned: homework-assigned,
      next-session-topics: next-session-topics,
      technical-issues: technical-issues
    }))
    
    ;; Update global counters
    (var-set total-completed-sessions (+ (var-get total-completed-sessions) u1))
    (var-set total-session-hours (+ (var-get total-session-hours) (/ actual-duration u60)))
    
    ;; Update senior progress
    (match (map-get? senior-progress (get senior session))
      progress
      (map-set senior-progress (get senior session) (merge progress {
        total-sessions: (+ (get total-sessions progress) u1),
        total-hours: (+ (get total-hours progress) (/ actual-duration u60)),
        last-session-date: (some stacks-block-height)
      }))
      ;; Initialize if first session
      (map-set senior-progress (get senior session) {
        total-sessions: u1,
        total-hours: (/ actual-duration u60),
        current-streak: u1,
        longest-streak: u1,
        skills-learned: (list),
        competency-levels: (list),
        favorite-topics: (list),
        goals-completed: u0,
        total-achievements: u0,
        total-points: u0,
        confidence-growth: u0,
        last-session-date: (some stacks-block-height),
        preferred-session-length: actual-duration,
        learning-style: none
      })
    )
    
    (ok true)
  )
)

;; Record session progress and skill improvements
(define-public (record-progress (session-id uint)
                               (skills-practiced (list 8 (string-ascii 50)))
                               (competency-before (list 8 uint))
                               (competency-after (list 8 uint))
                               (goals-achieved (list 5 (string-ascii 50)))
                               (challenges-faced (list 3 (string-utf8 150)))
                               (confidence-level uint)
                               (questions-asked uint)
                               (concepts-mastered (list 5 (string-ascii 50))))
  (let (
    (session (unwrap! (map-get? learning-sessions session-id) ERR-SESSION-NOT-FOUND))
    (recorder tx-sender)
  )
    (asserts! (or (is-eq recorder (get mentor session)) (is-eq recorder (get senior session))) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= confidence-level u1) (<= confidence-level u10)) ERR-INVALID-PARAMETERS)
    (asserts! (is-eq (len competency-before) (len competency-after)) ERR-INVALID-PARAMETERS)
    
    (map-set session-progress session-id {
      session-id: session-id,
      skills-practiced: skills-practiced,
      competency-before: competency-before,
      competency-after: competency-after,
      goals-achieved: goals-achieved,
      challenges-faced: challenges-faced,
      breakthrough-moments: none,
      confidence-level: confidence-level,
      homework-completion: none,
      practice-time: none,
      questions-asked: questions-asked,
      concepts-mastered: concepts-mastered
    })
    
    ;; Check for achievement eligibility
    (let (
      (senior (get senior session))
    )
      ;; Check milestone achievement (5 sessions)
      (if (and (>= (get total-sessions (default-to { total-sessions: u0, total-hours: u0, current-streak: u0, longest-streak: u0, skills-learned: (list), competency-levels: (list), favorite-topics: (list), goals-completed: u0, total-achievements: u0, total-points: u0, confidence-growth: u0, last-session-date: none, preferred-session-length: u60, learning-style: none } (map-get? senior-progress senior))) u5)
               (is-none (map-get? senior-achievements { senior: senior, achievement-id: u1 })))
        (award-achievement senior u1 (some session-id))
        (ok true)
      )
    )
  )
)

;; Rate a session
(define-public (rate-session (session-id uint) (rating uint) (engagement-score (optional uint)))
  (let (
    (rater tx-sender)
    (session (unwrap! (map-get? learning-sessions session-id) ERR-SESSION-NOT-FOUND))
  )
    (asserts! (and (>= rating MIN-RATING) (<= rating MAX-RATING)) ERR-INVALID-PARAMETERS)
    (asserts! (or (is-eq rater (get mentor session)) (is-eq rater (get senior session))) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status session) "completed") ERR-INVALID-PARAMETERS)
    
    ;; Update session with appropriate rating
    (if (is-eq rater (get senior session))
      (map-set learning-sessions session-id (merge session {
        mentor-rating: (some rating)
      }))
      (map-set learning-sessions session-id (merge session {
        senior-engagement: engagement-score
      }))
    )
    
    (ok true)
  )
)

;; Add a learning resource
(define-public (add-resource (title (string-utf8 100))
                            (resource-type (string-ascii 30))
                            (topic-area (string-ascii 50))
                            (difficulty-level uint)
                            (url (optional (string-utf8 200)))
                            (description (string-utf8 300))
                            (estimated-time uint)
                            (prerequisites (list 3 (string-ascii 50)))
                            (target-audience (string-ascii 30)))
  (let (
    (resource-id (var-get next-resource-id))
    (creator tx-sender)
  )
    (asserts! (and (>= difficulty-level u1) (<= difficulty-level u5)) ERR-INVALID-PARAMETERS)
    (asserts! (> estimated-time u0) ERR-INVALID-PARAMETERS)
    
    (map-set learning-resources resource-id {
      resource-id: resource-id,
      title: title,
      resource-type: resource-type,
      topic-area: topic-area,
      difficulty-level: difficulty-level,
      url: url,
      description: description,
      estimated-time: estimated-time,
      prerequisites: prerequisites,
      target-audience: target-audience,
      created-by: creator,
      usage-count: u0,
      average-rating: u3, ;; Start with neutral rating
      is-active: true,
      created-date: stacks-block-height
    })
    
    (var-set next-resource-id (+ resource-id u1))
    (ok resource-id)
  )
)

;; Assign resource to session
(define-public (assign-resource-to-session (session-id uint) (resource-id uint))
  (let (
    (assigner tx-sender)
    (session (unwrap! (map-get? learning-sessions session-id) ERR-SESSION-NOT-FOUND))
  )
    (asserts! (is-some (map-get? learning-resources resource-id)) ERR-RESOURCE-NOT-FOUND)
    (asserts! (or (is-eq assigner (get mentor session)) (is-eq assigner (get senior session))) ERR-NOT-AUTHORIZED)
    
    (map-set session-resources { session-id: session-id, resource-id: resource-id } {
      assigned-by: assigner,
      assignment-date: stacks-block-height,
      completion-status: "assigned",
      completion-date: none,
      usefulness-rating: none,
      notes: none
    })
    
    (ok true)
  )
)

;; Create achievement
(define-public (create-achievement (name (string-utf8 100))
                                 (description (string-utf8 300))
                                 (category (string-ascii 30))
                                 (icon (string-ascii 50))
                                 (requirements (string-utf8 400))
                                 (points-value uint)
                                 (rarity (string-ascii 20)))
  (let (
    (achievement-id (var-get next-achievement-id))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> points-value u0) ERR-INVALID-PARAMETERS)
    
    (map-set achievements achievement-id {
      achievement-id: achievement-id,
      name: name,
      description: description,
      category: category,
      icon: icon,
      requirements: requirements,
      points-value: points-value,
      rarity: rarity,
      is-active: true,
      created-date: stacks-block-height
    })
    
    (var-set next-achievement-id (+ achievement-id u1))
    (ok achievement-id)
  )
)

;; Read-only functions
(define-read-only (get-session-details (session-id uint))
  (map-get? learning-sessions session-id)
)

(define-read-only (get-session-progress (session-id uint))
  (map-get? session-progress session-id)
)

(define-read-only (get-senior-progress (senior principal))
  (map-get? senior-progress senior)
)

(define-read-only (get-learning-resource (resource-id uint))
  (map-get? learning-resources resource-id)
)

(define-read-only (get-achievement (achievement-id uint))
  (map-get? achievements achievement-id)
)

(define-read-only (get-senior-achievement (senior principal) (achievement-id uint))
  (map-get? senior-achievements { senior: senior, achievement-id: achievement-id })
)

(define-read-only (get-system-metrics)
  {
    total-sessions: (var-get total-sessions),
    total-completed-sessions: (var-get total-completed-sessions),
    total-session-hours: (var-get total-session-hours),
    completion-rate: (if (> (var-get total-sessions) u0) 
                      (/ (* (var-get total-completed-sessions) u100) (var-get total-sessions))
                      u0)
  }
)
