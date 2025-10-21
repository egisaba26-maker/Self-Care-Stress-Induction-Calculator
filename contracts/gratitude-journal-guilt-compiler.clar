;; Gratitude Journal Guilt Compiler
;; Tracks days you feel bad about not feeling grateful enough while writing gratitude lists

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_ENTRY (err u101))
(define-constant ERR_ENTRY_NOT_FOUND (err u102))
(define-constant ERR_INVALID_GUILT_LEVEL (err u103))
(define-constant ERR_ALREADY_EXISTS (err u104))
(define-constant MAX_GUILT_LEVEL u100)
(define-constant MAX_GRATITUDE_ITEMS u50)

;; Data structures
(define-map user-profiles
  { user: principal }
  {
    total-entries: uint,
    total-guilt-score: uint,
    average-guilt: uint,
    streak-days: uint,
    last-entry-day: uint,
    guilt-free-days: uint
  }
)

(define-map gratitude-entries
  { user: principal, day: uint }
  {
    gratitude-items: (list 10 (string-ascii 100)),
    guilt-level: uint,
    completion-time: uint,
    forced-positivity: bool,
    comparison-anxiety: uint,
    perfectionism-score: uint,
    authenticity-doubt: uint
  }
)

(define-map guilt-patterns
  { user: principal, pattern-type: (string-ascii 20) }
  {
    frequency: uint,
    intensity: uint,
    triggers: (list 5 (string-ascii 50)),
    coping-mechanisms: (list 3 (string-ascii 50))
  }
)

(define-map daily-guilt-stats
  { day: uint }
  {
    total-users: uint,
    average-guilt: uint,
    peak-guilt-hour: uint,
    guilt-free-users: uint
  }
)

;; Data variables
(define-data-var total-users uint u0)
(define-data-var current-day uint u0)
(define-data-var global-guilt-average uint u0)
(define-data-var most-guilty-day uint u0)

;; Private functions
(define-private (calculate-guilt-score (forced-positivity bool) (comparison-anxiety uint) (perfectionism uint) (authenticity-doubt uint))
  (let
    (
      (base-score (if forced-positivity u30 u0))
      (comparison-penalty (* comparison-anxiety u2))
      (perfectionism-penalty (* perfectionism u3))
      (authenticity-penalty (* authenticity-doubt u2))
      (total-guilt (+ base-score (+ comparison-penalty (+ perfectionism-penalty authenticity-penalty))))
    )
    (if (> total-guilt MAX_GUILT_LEVEL)
      MAX_GUILT_LEVEL
      total-guilt
    )
  )
)

(define-private (update-user-profile (user principal) (guilt-level uint))
  (let
    (
      (current-profile (default-to
        { total-entries: u0, total-guilt-score: u0, average-guilt: u0, 
          streak-days: u0, last-entry-day: u0, guilt-free-days: u0 }
        (map-get? user-profiles { user: user })
      ))
      (new-total-entries (+ (get total-entries current-profile) u1))
      (new-total-guilt (+ (get total-guilt-score current-profile) guilt-level))
      (new-average (/ new-total-guilt new-total-entries))
      (new-guilt-free-days (if (is-eq guilt-level u0) 
                            (+ (get guilt-free-days current-profile) u1)
                            (get guilt-free-days current-profile)))
    )
    (map-set user-profiles
      { user: user }
      {
        total-entries: new-total-entries,
        total-guilt-score: new-total-guilt,
        average-guilt: new-average,
        streak-days: (get streak-days current-profile),
        last-entry-day: (var-get current-day),
        guilt-free-days: new-guilt-free-days
      }
    )
  )
)

(define-private (update-guilt-pattern (user principal) (pattern-type (string-ascii 20)) (intensity uint))
  (let
    (
      (current-pattern (default-to
        { frequency: u0, intensity: u0, triggers: (list), coping-mechanisms: (list) }
        (map-get? guilt-patterns { user: user, pattern-type: pattern-type })
      ))
      (new-frequency (+ (get frequency current-pattern) u1))
      (new-avg-intensity (/ (+ (* (get intensity current-pattern) (- new-frequency u1)) intensity) new-frequency))
    )
    (map-set guilt-patterns
      { user: user, pattern-type: pattern-type }
      {
        frequency: new-frequency,
        intensity: new-avg-intensity,
        triggers: (get triggers current-pattern),
        coping-mechanisms: (get coping-mechanisms current-pattern)
      }
    )
  )
)

;; Public functions
(define-public (create-gratitude-entry 
  (gratitude-items (list 10 (string-ascii 100)))
  (forced-positivity bool)
  (comparison-anxiety uint)
  (perfectionism-score uint)
  (authenticity-doubt uint))
  (let
    (
      (user tx-sender)
      (day (var-get current-day))
      (guilt-level (calculate-guilt-score forced-positivity comparison-anxiety perfectionism-score authenticity-doubt))
      (completion-time (+ stacks-block-height u1))
    )
    (asserts! (<= comparison-anxiety MAX_GUILT_LEVEL) ERR_INVALID_GUILT_LEVEL)
    (asserts! (<= perfectionism-score MAX_GUILT_LEVEL) ERR_INVALID_GUILT_LEVEL)
    (asserts! (<= authenticity-doubt MAX_GUILT_LEVEL) ERR_INVALID_GUILT_LEVEL)
    (asserts! (is-none (map-get? gratitude-entries { user: user, day: day })) ERR_ALREADY_EXISTS)
    
    ;; Create the entry
    (map-set gratitude-entries
      { user: user, day: day }
      {
        gratitude-items: gratitude-items,
        guilt-level: guilt-level,
        completion-time: completion-time,
        forced-positivity: forced-positivity,
        comparison-anxiety: comparison-anxiety,
        perfectionism-score: perfectionism-score,
        authenticity-doubt: authenticity-doubt
      }
    )
    
    ;; Update user profile
    (update-user-profile user guilt-level)
    
    ;; Update guilt patterns based on scores
    (if (> comparison-anxiety u20)
      (update-guilt-pattern user "comparison" comparison-anxiety)
      true
    )
    (if (> perfectionism-score u20)
      (update-guilt-pattern user "perfectionism" perfectionism-score)
      true
    )
    (if (> authenticity-doubt u20)
      (update-guilt-pattern user "authenticity" authenticity-doubt)
      true
    )
    
    (ok guilt-level)
  )
)

(define-public (record-missed-day (reason (string-ascii 100)))
  (let
    (
      (user tx-sender)
      (day (var-get current-day))
      (guilt-level u75) ;; High guilt for missing gratitude practice
    )
    (asserts! (is-none (map-get? gratitude-entries { user: user, day: day })) ERR_ALREADY_EXISTS)
    
    ;; Record the missed day with high guilt
    (map-set gratitude-entries
      { user: user, day: day }
      {
        gratitude-items: (list "Missed gratitude practice"),
        guilt-level: guilt-level,
        completion-time: u0,
        forced-positivity: false,
        comparison-anxiety: u50,
        perfectionism-score: u60,
        authenticity-doubt: u40
      }
    )
    
    (update-user-profile user guilt-level)
    (update-guilt-pattern user "missed-day" guilt-level)
    
    (ok guilt-level)
  )
)

(define-public (set-current-day (new-day uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set current-day new-day)
    (ok new-day)
  )
)

(define-public (analyze-guilt-patterns (user principal))
  (let
    (
      (user-profile (unwrap! (map-get? user-profiles { user: user }) ERR_ENTRY_NOT_FOUND))
      (comparison-pattern (map-get? guilt-patterns { user: user, pattern-type: "comparison" }))
      (perfectionism-pattern (map-get? guilt-patterns { user: user, pattern-type: "perfectionism" }))
      (authenticity-pattern (map-get? guilt-patterns { user: user, pattern-type: "authenticity" }))
      (missed-day-pattern (map-get? guilt-patterns { user: user, pattern-type: "missed-day" }))
    )
    (ok {
      total-entries: (get total-entries user-profile),
      average-guilt: (get average-guilt user-profile),
      guilt-free-days: (get guilt-free-days user-profile),
      comparison-frequency: (match comparison-pattern
                              pattern (get frequency pattern)
                              u0),
      perfectionism-frequency: (match perfectionism-pattern
                                 pattern (get frequency pattern)
                                 u0),
      authenticity-frequency: (match authenticity-pattern
                                pattern (get frequency pattern)
                                u0),
      missed-days: (match missed-day-pattern
                     pattern (get frequency pattern)
                     u0)
    })
  )
)

;; Read-only functions
(define-read-only (get-user-profile (user principal))
  (map-get? user-profiles { user: user })
)

(define-read-only (get-gratitude-entry (user principal) (day uint))
  (map-get? gratitude-entries { user: user, day: day })
)

(define-read-only (get-guilt-pattern (user principal) (pattern-type (string-ascii 20)))
  (map-get? guilt-patterns { user: user, pattern-type: pattern-type })
)

(define-read-only (calculate-wellness-paradox (user principal))
  (match (map-get? user-profiles { user: user })
    user-profile
    (let
      (
        (total-entries (get total-entries user-profile))
        (average-guilt (get average-guilt user-profile))
        (guilt-free-days (get guilt-free-days user-profile))
        (guilt-ratio (if (> total-entries u0) (/ (* guilt-free-days u100) total-entries) u0))
        (paradox-score (if (> average-guilt u30) (- u100 guilt-ratio) u0))
      )
      (ok {
        wellness-paradox-score: paradox-score,
        guilt-free-percentage: guilt-ratio,
        recommendation: (if (> paradox-score u50) "Consider simplifying gratitude practice" "Current practice seems sustainable")
      })
    )
    ERR_ENTRY_NOT_FOUND
  )
)

(define-read-only (get-global-guilt-stats)
  (ok {
    total-users: (var-get total-users),
    current-day: (var-get current-day),
    global-average: (var-get global-guilt-average),
    most-guilty-day: (var-get most-guilty-day)
  })
)

;; title: gratitude-journal-guilt-compiler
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

