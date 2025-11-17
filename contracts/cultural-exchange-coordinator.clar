;; Cultural Exchange Coordinator Contract
;; Manages multicultural events, language exchange, intercultural dialogue, and integration support

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-input (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-capacity-full (err u105))

;; Data Variables
(define-data-var total-events uint u0)
(define-data-var total-exchange-programs uint u0)
(define-data-var total-dialogues uint u0)
(define-data-var next-match-id uint u1)
(define-data-var next-resource-id uint u1)

;; Data Maps

;; Cultural Events
(define-map cultural-events
  { event-id: uint }
  {
    organizer: principal,
    title: (string-ascii 100),
    cultural-focus: (string-ascii 50),
    event-block: uint,
    capacity: uint,
    registered: uint,
    status: (string-ascii 20)
  }
)

;; Event Registrations
(define-map event-registrations
  { event-id: uint, participant: principal }
  {
    registration-block: uint,
    attended: bool,
    feedback-given: bool
  }
)

;; Language Exchange Programs
(define-map language-programs
  { program-id: uint }
  {
    coordinator: principal,
    language-offered: (string-ascii 30),
    language-sought: (string-ascii 30),
    proficiency-level: uint,
    capacity: uint,
    enrolled: uint,
    start-block: uint
  }
)

;; Language Partners
(define-map language-matches
  { match-id: uint }
  {
    learner: principal,
    teacher: principal,
    language: (string-ascii 30),
    match-block: uint,
    sessions-completed: uint,
    status: (string-ascii 20)
  }
)

;; Exchange Sessions
(define-map exchange-sessions
  { match-id: uint, session-id: uint }
  {
    session-block: uint,
    duration: uint,
    progress-notes: (string-ascii 200)
  }
)

;; Intercultural Dialogues
(define-map intercultural-dialogues
  { dialogue-id: uint }
  {
    facilitator: principal,
    topic: (string-ascii 100),
    scheduled-block: uint,
    capacity: uint,
    participants: uint,
    dialogue-type: (string-ascii 30)
  }
)

;; Dialogue Participation
(define-map dialogue-participation
  { dialogue-id: uint, participant: principal }
  {
    joined-block: uint,
    contribution-count: uint,
    certificate-earned: bool
  }
)

;; Integration Programs
(define-map integration-programs
  { program-id: uint }
  {
    coordinator: principal,
    program-name: (string-ascii 100),
    target-group: (string-ascii 50),
    start-block: uint,
    duration: uint,
    capacity: uint,
    enrolled: uint
  }
)

;; Integration Milestones
(define-map integration-milestones
  { participant: principal, milestone-id: uint }
  {
    milestone-name: (string-ascii 100),
    achieved-block: uint,
    verifier: principal
  }
)

;; Cultural Resources
(define-map cultural-resources
  { resource-id: uint }
  {
    title: (string-ascii 100),
    resource-type: (string-ascii 30),
    culture: (string-ascii 50),
    contributor: principal,
    shared-block: uint,
    access-count: uint
  }
)

;; Read-only functions

(define-read-only (get-cultural-event (event-id uint))
  (map-get? cultural-events { event-id: event-id })
)

(define-read-only (get-language-program (program-id uint))
  (map-get? language-programs { program-id: program-id })
)

(define-read-only (get-language-match (match-id uint))
  (map-get? language-matches { match-id: match-id })
)

(define-read-only (get-dialogue (dialogue-id uint))
  (map-get? intercultural-dialogues { dialogue-id: dialogue-id })
)

(define-read-only (get-integration-program (program-id uint))
  (map-get? integration-programs { program-id: program-id })
)

(define-read-only (get-total-events)
  (ok (var-get total-events))
)

(define-read-only (get-total-exchange-programs)
  (ok (var-get total-exchange-programs))
)

(define-read-only (get-total-dialogues)
  (ok (var-get total-dialogues))
)

;; Public functions

;; Create Cultural Event
(define-public (create-cultural-event
  (title (string-ascii 100))
  (cultural-focus (string-ascii 50))
  (event-block uint)
  (capacity uint))
  (let
    (
      (event-id (+ (var-get total-events) u1))
    )
    (asserts! (> capacity u0) err-invalid-input)
    (asserts! (> event-block stacks-block-height) err-invalid-input)
    
    (map-set cultural-events
      { event-id: event-id }
      {
        organizer: tx-sender,
        title: title,
        cultural-focus: cultural-focus,
        event-block: event-block,
        capacity: capacity,
        registered: u0,
        status: "upcoming"
      }
    )
    (var-set total-events event-id)
    (ok event-id)
  )
)

;; Register for Event
(define-public (register-for-event (event-id uint))
  (let
    (
      (event (unwrap! (get-cultural-event event-id) err-not-found))
    )
    (asserts! (< (get registered event) (get capacity event)) err-capacity-full)
    (asserts! (is-none (map-get? event-registrations { event-id: event-id, participant: tx-sender })) err-already-exists)
    
    (map-set event-registrations
      { event-id: event-id, participant: tx-sender }
      {
        registration-block: stacks-block-height,
        attended: false,
        feedback-given: false
      }
    )
    
    (map-set cultural-events
      { event-id: event-id }
      (merge event { registered: (+ (get registered event) u1) })
    )
    (ok true)
  )
)

;; Create Language Exchange Program
(define-public (create-language-program
  (program-id uint)
  (language-offered (string-ascii 30))
  (language-sought (string-ascii 30))
  (proficiency-level uint)
  (capacity uint))
  (begin
    (asserts! (> capacity u0) err-invalid-input)
    (asserts! (<= proficiency-level u5) err-invalid-input)
    
    (map-set language-programs
      { program-id: program-id }
      {
        coordinator: tx-sender,
        language-offered: language-offered,
        language-sought: language-sought,
        proficiency-level: proficiency-level,
        capacity: capacity,
        enrolled: u0,
        start-block: stacks-block-height
      }
    )
    (var-set total-exchange-programs (+ (var-get total-exchange-programs) u1))
    (ok true)
  )
)

;; Create Language Match
(define-public (create-language-match
  (learner principal)
  (teacher principal)
  (language (string-ascii 30)))
  (let
    (
      (match-id (var-get next-match-id))
    )
    (map-set language-matches
      { match-id: match-id }
      {
        learner: learner,
        teacher: teacher,
        language: language,
        match-block: stacks-block-height,
        sessions-completed: u0,
        status: "active"
      }
    )
    (var-set next-match-id (+ match-id u1))
    (ok match-id)
  )
)

;; Log Exchange Session
(define-public (log-exchange-session
  (match-id uint)
  (session-id uint)
  (duration uint)
  (progress-notes (string-ascii 200)))
  (let
    (
      (match (unwrap! (get-language-match match-id) err-not-found))
    )
    (asserts! (> duration u0) err-invalid-input)
    
    (map-set exchange-sessions
      { match-id: match-id, session-id: session-id }
      {
        session-block: stacks-block-height,
        duration: duration,
        progress-notes: progress-notes
      }
    )
    
    (map-set language-matches
      { match-id: match-id }
      (merge match { sessions-completed: (+ (get sessions-completed match) u1) })
    )
    (ok true)
  )
)

;; Create Intercultural Dialogue
(define-public (create-intercultural-dialogue
  (dialogue-id uint)
  (topic (string-ascii 100))
  (scheduled-block uint)
  (capacity uint)
  (dialogue-type (string-ascii 30)))
  (begin
    (asserts! (> capacity u0) err-invalid-input)
    (asserts! (> scheduled-block stacks-block-height) err-invalid-input)
    
    (map-set intercultural-dialogues
      { dialogue-id: dialogue-id }
      {
        facilitator: tx-sender,
        topic: topic,
        scheduled-block: scheduled-block,
        capacity: capacity,
        participants: u0,
        dialogue-type: dialogue-type
      }
    )
    (var-set total-dialogues (+ (var-get total-dialogues) u1))
    (ok true)
  )
)

;; Join Dialogue
(define-public (join-dialogue (dialogue-id uint))
  (let
    (
      (dialogue (unwrap! (get-dialogue dialogue-id) err-not-found))
    )
    (asserts! (< (get participants dialogue) (get capacity dialogue)) err-capacity-full)
    (asserts! (is-none (map-get? dialogue-participation { dialogue-id: dialogue-id, participant: tx-sender })) err-already-exists)
    
    (map-set dialogue-participation
      { dialogue-id: dialogue-id, participant: tx-sender }
      {
        joined-block: stacks-block-height,
        contribution-count: u0,
        certificate-earned: false
      }
    )
    
    (map-set intercultural-dialogues
      { dialogue-id: dialogue-id }
      (merge dialogue { participants: (+ (get participants dialogue) u1) })
    )
    (ok true)
  )
)

;; Create Integration Program
(define-public (create-integration-program
  (program-id uint)
  (program-name (string-ascii 100))
  (target-group (string-ascii 50))
  (duration uint)
  (capacity uint))
  (begin
    (asserts! (> capacity u0) err-invalid-input)
    (asserts! (> duration u0) err-invalid-input)
    
    (map-set integration-programs
      { program-id: program-id }
      {
        coordinator: tx-sender,
        program-name: program-name,
        target-group: target-group,
        start-block: stacks-block-height,
        duration: duration,
        capacity: capacity,
        enrolled: u0
      }
    )
    (ok true)
  )
)

;; Record Integration Milestone
(define-public (record-integration-milestone
  (participant principal)
  (milestone-id uint)
  (milestone-name (string-ascii 100)))
  (begin
    (map-set integration-milestones
      { participant: participant, milestone-id: milestone-id }
      {
        milestone-name: milestone-name,
        achieved-block: stacks-block-height,
        verifier: tx-sender
      }
    )
    (ok true)
  )
)

;; Share Cultural Resource
(define-public (share-cultural-resource
  (title (string-ascii 100))
  (resource-type (string-ascii 30))
  (culture (string-ascii 50)))
  (let
    (
      (resource-id (var-get next-resource-id))
    )
    (map-set cultural-resources
      { resource-id: resource-id }
      {
        title: title,
        resource-type: resource-type,
        culture: culture,
        contributor: tx-sender,
        shared-block: stacks-block-height,
        access-count: u0
      }
    )
    (var-set next-resource-id (+ resource-id u1))
    (ok resource-id)
  )
)

;; Mark Event Attendance
(define-public (mark-attendance (event-id uint) (participant principal))
  (let
    (
      (event (unwrap! (get-cultural-event event-id) err-not-found))
      (registration (unwrap! (map-get? event-registrations { event-id: event-id, participant: participant }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get organizer event)) err-unauthorized)
    
    (map-set event-registrations
      { event-id: event-id, participant: participant }
      (merge registration { attended: true })
    )
    (ok true)
  )
)

;; Update Event Status
(define-public (update-event-status (event-id uint) (new-status (string-ascii 20)))
  (let
    (
      (event (unwrap! (get-cultural-event event-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get organizer event)) err-unauthorized)
    
    (map-set cultural-events
      { event-id: event-id }
      (merge event { status: new-status })
    )
    (ok true)
  )
)

;; Award Dialogue Certificate
(define-public (award-dialogue-certificate (dialogue-id uint) (participant principal))
  (let
    (
      (dialogue (unwrap! (get-dialogue dialogue-id) err-not-found))
      (participation (unwrap! (map-get? dialogue-participation { dialogue-id: dialogue-id, participant: participant }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get facilitator dialogue)) err-unauthorized)
    
    (map-set dialogue-participation
      { dialogue-id: dialogue-id, participant: participant }
      (merge participation { certificate-earned: true })
    )
    (ok true)
  )
)

