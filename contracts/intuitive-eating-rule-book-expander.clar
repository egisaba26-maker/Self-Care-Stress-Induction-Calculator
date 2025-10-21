;; Intuitive Eating Rule Book Expander
;; Monitors how 'listening to your body' becomes a 47-step analytical process

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_INVALID_ENTRY (err u201))
(define-constant ERR_ENTRY_NOT_FOUND (err u202))
(define-constant ERR_INVALID_COMPLEXITY (err u203))
(define-constant ERR_ALREADY_EXISTS (err u204))
(define-constant MAX_COMPLEXITY_SCORE u100)
(define-constant MAX_RULES u50)
(define-constant MAX_ANALYSIS_TIME u1440) ;; 24 hours in minutes

;; Data structures
(define-map user-eating-profiles
  { user: principal }
  {
    total-eating-sessions: uint,
    total-analysis-time: uint,
    average-complexity: uint,
    rule-count: uint,
    paralysis-incidents: uint,
    intuition-override-count: uint,
    simplicity-score: uint
  }
)

(define-map eating-decisions
  { user: principal, session-id: uint }
  {
    hunger-level: uint,
    food-choice: (string-ascii 100),
    analysis-time: uint,
    rules-consulted: (list 20 (string-ascii 50)),
    complexity-score: uint,
    overthinking-indicators: (list 10 (string-ascii 50)),
    intuition-vs-analysis: uint,
    satisfaction-level: uint,
    post-decision-guilt: uint,
    decision-timestamp: uint
  }
)

(define-map rule-evolution
  { user: principal, rule-category: (string-ascii 30) }
  {
    rule-list: (list 15 (string-ascii 100)),
    complexity-trend: uint,
    usage-frequency: uint,
    effectiveness-rating: uint,
    created-timestamp: uint,
    last-modified: uint
  }
)

(define-map analysis-paralysis-events
  { user: principal, event-id: uint }
  {
    trigger-situation: (string-ascii 100),
    analysis-duration: uint,
    rules-considered: uint,
    outcome: (string-ascii 20),
    stress-level: uint,
    resolution-method: (string-ascii 50)
  }
)

;; Data variables
(define-data-var total-users uint u0)
(define-data-var session-counter uint u0)
(define-data-var global-complexity-average uint u0)
(define-data-var most-complex-day uint u0)

;; Private functions
(define-private (calculate-complexity-score 
  (analysis-time uint) 
  (rules-count uint) 
  (overthinking-indicators-count uint)
  (intuition-vs-analysis uint))
  (let
    (
      (time-penalty (if (> analysis-time u30) 
                      (if (< (/ analysis-time u3) u40) (/ analysis-time u3) u40) 
                      u0))
      (rules-penalty (* rules-count u3))
      (overthinking-penalty (* overthinking-indicators-count u5))
      (analysis-bias (if (< intuition-vs-analysis u30) u20 u0))
      (total-complexity (+ time-penalty (+ rules-penalty (+ overthinking-penalty analysis-bias))))
    )
    (if (> total-complexity MAX_COMPLEXITY_SCORE)
      MAX_COMPLEXITY_SCORE
      total-complexity
    )
  )
)

(define-private (update-user-eating-profile (user principal) (complexity-score uint) (analysis-time uint) (rules-count uint))
  (let
    (
      (current-profile (default-to
        { total-eating-sessions: u0, total-analysis-time: u0, average-complexity: u0,
          rule-count: u0, paralysis-incidents: u0, intuition-override-count: u0, simplicity-score: u100 }
        (map-get? user-eating-profiles { user: user })
      ))
      (new-sessions (+ (get total-eating-sessions current-profile) u1))
      (new-total-time (+ (get total-analysis-time current-profile) analysis-time))
      (new-avg-complexity (/ (+ (* (get average-complexity current-profile) (- new-sessions u1)) complexity-score) new-sessions))
      (new-rule-count (if (> (get rule-count current-profile) rules-count)
                        (get rule-count current-profile)
                        rules-count))
      (new-simplicity (if (> new-avg-complexity u50) (- u100 new-avg-complexity) (get simplicity-score current-profile)))
    )
    (map-set user-eating-profiles
      { user: user }
      {
        total-eating-sessions: new-sessions,
        total-analysis-time: new-total-time,
        average-complexity: new-avg-complexity,
        rule-count: new-rule-count,
        paralysis-incidents: (get paralysis-incidents current-profile),
        intuition-override-count: (get intuition-override-count current-profile),
        simplicity-score: new-simplicity
      }
    )
  )
)

(define-private (track-rule-usage (user principal) (category (string-ascii 30)) (rules (list 20 (string-ascii 50))))
  (let
    (
      (current-evolution (map-get? rule-evolution { user: user, rule-category: category }))
      (rules-count (len rules))
    )
    (match current-evolution
      existing-rules
      (map-set rule-evolution
        { user: user, rule-category: category }
        {
          rule-list: (get rule-list existing-rules),
          complexity-trend: (+ (get complexity-trend existing-rules) rules-count),
          usage-frequency: (+ (get usage-frequency existing-rules) u1),
          effectiveness-rating: (get effectiveness-rating existing-rules),
          created-timestamp: (get created-timestamp existing-rules),
          last-modified: stacks-block-height
        }
      )
      (map-set rule-evolution
        { user: user, rule-category: category }
        {
          rule-list: (list),
          complexity-trend: rules-count,
          usage-frequency: u1,
          effectiveness-rating: u50,
          created-timestamp: stacks-block-height,
          last-modified: stacks-block-height
        }
      )
    )
  )
)

;; Public functions
(define-public (record-eating-decision
  (hunger-level uint)
  (food-choice (string-ascii 100))
  (analysis-time uint)
  (rules-consulted (list 20 (string-ascii 50)))
  (overthinking-indicators (list 10 (string-ascii 50)))
  (intuition-vs-analysis uint)
  (satisfaction-level uint)
  (post-decision-guilt uint))
  (let
    (
      (user tx-sender)
      (session-id (+ (var-get session-counter) u1))
      (rules-count (len rules-consulted))
      (overthinking-count (len overthinking-indicators))
      (complexity-score (calculate-complexity-score analysis-time rules-count overthinking-count intuition-vs-analysis))
    )
    (asserts! (<= hunger-level u10) ERR_INVALID_ENTRY)
    (asserts! (<= analysis-time MAX_ANALYSIS_TIME) ERR_INVALID_ENTRY)
    (asserts! (<= intuition-vs-analysis u100) ERR_INVALID_ENTRY)
    (asserts! (<= satisfaction-level u10) ERR_INVALID_ENTRY)
    (asserts! (<= post-decision-guilt u100) ERR_INVALID_ENTRY)
    
    ;; Record the eating decision
    (map-set eating-decisions
      { user: user, session-id: session-id }
      {
        hunger-level: hunger-level,
        food-choice: food-choice,
        analysis-time: analysis-time,
        rules-consulted: rules-consulted,
        complexity-score: complexity-score,
        overthinking-indicators: overthinking-indicators,
        intuition-vs-analysis: intuition-vs-analysis,
        satisfaction-level: satisfaction-level,
        post-decision-guilt: post-decision-guilt,
        decision-timestamp: stacks-block-height
      }
    )
    
    ;; Update user profile
    (update-user-eating-profile user complexity-score analysis-time rules-count)
    
    ;; Track rule usage patterns
    (track-rule-usage user "general" rules-consulted)
    
    ;; Update session counter
    (var-set session-counter session-id)
    
    (ok {
      session-id: session-id,
      complexity-score: complexity-score,
      analysis-category: (if (> complexity-score u70) "Over-analytical" 
                           (if (> complexity-score u40) "Moderately complex" "Intuitive"))
    })
  )
)

(define-public (record-analysis-paralysis
  (trigger-situation (string-ascii 100))
  (analysis-duration uint)
  (rules-considered uint)
  (stress-level uint)
  (resolution-method (string-ascii 50)))
  (let
    (
      (user tx-sender)
      (event-id (+ (var-get session-counter) u1))
      (outcome (if (> stress-level u70) "high-stress" "resolved"))
    )
    (asserts! (<= analysis-duration MAX_ANALYSIS_TIME) ERR_INVALID_ENTRY)
    (asserts! (<= rules-considered MAX_RULES) ERR_INVALID_ENTRY)
    (asserts! (<= stress-level u100) ERR_INVALID_ENTRY)
    
    ;; Record the paralysis event
    (map-set analysis-paralysis-events
      { user: user, event-id: event-id }
      {
        trigger-situation: trigger-situation,
        analysis-duration: analysis-duration,
        rules-considered: rules-considered,
        outcome: outcome,
        stress-level: stress-level,
        resolution-method: resolution-method
      }
    )
    
    ;; Update paralysis count in user profile
    (match (map-get? user-eating-profiles { user: user })
      profile
      (map-set user-eating-profiles
        { user: user }
        (merge profile { paralysis-incidents: (+ (get paralysis-incidents profile) u1) })
      )
      ;; Create new profile if doesn't exist
      (map-set user-eating-profiles
        { user: user }
        { total-eating-sessions: u0, total-analysis-time: u0, average-complexity: u0,
          rule-count: u0, paralysis-incidents: u1, intuition-override-count: u0, simplicity-score: u100 }
      )
    )
    
    (ok event-id)
  )
)

(define-public (add-eating-rule (category (string-ascii 30)) (new-rule (string-ascii 100)))
  (let
    (
      (user tx-sender)
      (current-evolution (map-get? rule-evolution { user: user, rule-category: category }))
    )
    (match current-evolution
      existing
      (let
        (
          (current-rules (get rule-list existing))
          (updated-rules (unwrap! (as-max-len? (append current-rules new-rule) u15) ERR_INVALID_ENTRY))
        )
        (map-set rule-evolution
          { user: user, rule-category: category }
          (merge existing {
            rule-list: updated-rules,
            complexity-trend: (+ (get complexity-trend existing) u1),
            last-modified: stacks-block-height
          })
        )
        (ok (len updated-rules))
      )
      ;; Create new rule category
      (begin
        (map-set rule-evolution
          { user: user, rule-category: category }
          {
            rule-list: (list new-rule),
            complexity-trend: u1,
            usage-frequency: u0,
            effectiveness-rating: u50,
            created-timestamp: stacks-block-height,
            last-modified: stacks-block-height
          }
        )
        (ok u1)
      )
    )
  )
)

(define-public (calculate-intuition-override-ratio (user principal))
  (match (map-get? user-eating-profiles { user: user })
    profile
    (let
      (
        (total-sessions (get total-eating-sessions profile))
        (override-count (get intuition-override-count profile))
        (ratio (if (> total-sessions u0) (/ (* override-count u100) total-sessions) u0))
      )
      (ok {
        override-ratio: ratio,
        total-sessions: total-sessions,
        recommendation: (if (> ratio u60) "Consider trusting your intuition more" "Good balance of analysis and intuition")
      })
    )
    ERR_ENTRY_NOT_FOUND
  )
)

;; Read-only functions
(define-read-only (get-user-eating-profile (user principal))
  (map-get? user-eating-profiles { user: user })
)

(define-read-only (get-eating-decision (user principal) (session-id uint))
  (map-get? eating-decisions { user: user, session-id: session-id })
)

(define-read-only (get-rule-evolution (user principal) (category (string-ascii 30)))
  (map-get? rule-evolution { user: user, rule-category: category })
)

(define-read-only (get-paralysis-event (user principal) (event-id uint))
  (map-get? analysis-paralysis-events { user: user, event-id: event-id })
)

(define-read-only (calculate-eating-complexity-index (user principal))
  (match (map-get? user-eating-profiles { user: user })
    profile
    (let
      (
        (avg-complexity (get average-complexity profile))
        (rule-count (get rule-count profile))
        (paralysis-incidents (get paralysis-incidents profile))
        (total-sessions (get total-eating-sessions profile))
        (paralysis-rate (if (> total-sessions u0) (/ (* paralysis-incidents u100) total-sessions) u0))
        (complexity-index (+ avg-complexity (+ (/ rule-count u2) paralysis-rate)))
      )
      (ok {
        complexity-index: complexity-index,
        category: (if (> complexity-index u80) "Highly Analytical" 
                   (if (> complexity-index u50) "Moderately Complex" 
                    (if (> complexity-index u20) "Balanced" "Intuitive"))),
        simplicity-recommendation: (if (> complexity-index u60) 
                                   "Consider simplifying your eating approach" 
                                   "Your current approach seems manageable")
      })
    )
    ERR_ENTRY_NOT_FOUND
  )
)

(define-read-only (get-global-eating-stats)
  (ok {
    total-users: (var-get total-users),
    session-count: (var-get session-counter),
    global-complexity-avg: (var-get global-complexity-average),
    most-complex-day: (var-get most-complex-day)
  })
)

(define-read-only (analyze-rule-proliferation (user principal))
  (let
    (
      (general-rules (map-get? rule-evolution { user: user, rule-category: "general" }))
      (hunger-rules (map-get? rule-evolution { user: user, rule-category: "hunger" }))
      (timing-rules (map-get? rule-evolution { user: user, rule-category: "timing" }))
    )
    (ok {
      general-rule-count: (match general-rules
                            rule (get complexity-trend rule)
                            u0),
      hunger-rule-count: (match hunger-rules
                           rule (get complexity-trend rule)
                           u0),
      timing-rule-count: (match timing-rules
                           rule (get complexity-trend rule)
                           u0),
      total-rule-complexity: (+ 
        (match general-rules rule (get complexity-trend rule) u0)
        (+ 
          (match hunger-rules rule (get complexity-trend rule) u0)
          (match timing-rules rule (get complexity-trend rule) u0)
        )
      )
    })
  )
)

;; title: intuitive-eating-rule-book-expander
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

