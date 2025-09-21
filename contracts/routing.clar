;; Zenith Support Protocol - Decentralized Customer Service Automation System

;; Constants
(define-constant CONTRACT-ADMINISTRATOR tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-INVALID-TICKET (err u101))
(define-constant ERR-AGENT-NOT-FOUND (err u102))
(define-constant ERR-TICKET-NOT-FOUND (err u103))
(define-constant ERR-INVALID-STATUS (err u104))
(define-constant ERR-AGENT-UNAVAILABLE (err u105))
(define-constant ERR-INVALID-PRIORITY (err u106))
(define-constant ERR-RESOLUTION-FAILED (err u107))
(define-constant ERR-INSUFFICIENT-REPUTATION (err u108))
(define-constant MINIMUM-AGENT-REPUTATION u70)
(define-constant MAXIMUM-AGENT-WORKLOAD u10)
(define-constant TICKET-EXPIRY-BLOCKS u14400) ;; ~100 days

;; Data variables
(define-data-var total-service-requests uint u0)
(define-data-var total-resolved-tickets uint u0)
(define-data-var system-satisfaction-score uint u80)
(define-data-var active-support-agents uint u0)
(define-data-var automated-resolution-count uint u0)

;; Priority levels: 1=Low, 2=Medium, 3=High, 4=Critical
;; Status levels: 1=Open, 2=Assigned, 3=InProgress, 4=Resolved, 5=Closed
;; Agent specializations: 1=General, 2=Technical, 3=Billing, 4=Product, 5=Escalation

;; Data maps
(define-map customer-service-requests uint {
  customer-principal: principal,
  subject-hash: (buff 32),
  priority-level: uint,
  current-status: uint,
  assigned-agent: (optional principal),
  creation-block: uint,
  last-update-block: uint,
  resolution-deadline: uint,
  category-tags: (list 5 uint)
})

(define-map support-agent-profiles principal {
  agent-name: (string-ascii 50),
  specialization-areas: (list 5 uint),
  current-workload: uint,
  maximum-capacity: uint,
  availability-status: bool,
  performance-score: uint,
  total-resolved-cases: uint
})

(define-map customer-satisfaction-records principal {
  total-interactions: uint,
  average-satisfaction: uint,
  last-interaction-block: uint,
  service-tier: uint,
  language-preference: uint
})

(define-map ticket-resolution-history uint {
  resolver-agent: principal,
  resolution-method: uint, ;; 1=Automated, 2=Agent, 3=Escalated
  resolution-time: uint,
  customer-rating: uint,
  resolution-notes: (string-ascii 200)
})

(define-map automated-response-templates uint (string-ascii 300))

;; Read-only functions
(define-read-only (get-service-request-details (request-id uint))
  (map-get? customer-service-requests request-id)
)

(define-read-only (get-agent-profile (agent-principal principal))
  (map-get? support-agent-profiles agent-principal)
)

(define-read-only (get-customer-satisfaction (customer principal))
  (map-get? customer-satisfaction-records customer)
)

(define-read-only (calculate-agent-workload-score (agent-principal principal))
  (match (map-get? support-agent-profiles agent-principal)
    agent-data
    (let ((current-load (get current-workload agent-data))
          (max-capacity (get maximum-capacity agent-data)))
      (if (> max-capacity u0)
          (/ (* current-load u100) max-capacity)
          u100))
    u100)
)

(define-read-only (get-system-performance-metrics)
  {
    total-requests: (var-get total-service-requests),
    resolved-tickets: (var-get total-resolved-tickets),
    satisfaction-score: (var-get system-satisfaction-score),
    active-agents: (var-get active-support-agents),
    automation-rate: (if (> (var-get total-service-requests) u0)
                        (/ (* (var-get automated-resolution-count) u100) (var-get total-service-requests))
                        u0)
  }
)

(define-read-only (estimate-response-time (priority-level uint))
  (if (is-eq priority-level u4) u144     ;; Critical: 1 hour
      (if (is-eq priority-level u3) u576  ;; High: 4 hours  
          (if (is-eq priority-level u2) u1728 ;; Medium: 12 hours
              u4320)))  ;; Low: 24 hours (in blocks)
)

;; Private functions
(define-private (determine-priority-level (subject-hash (buff 32)))
  ;; Simplified priority determination using hash length and simple modular arithmetic
  (let ((hash-sum (+ (len subject-hash) block-height)))
    (if (< (mod hash-sum u100) u10) u4        ;; 10% critical
        (if (< (mod hash-sum u100) u30) u3    ;; 20% high
            (if (< (mod hash-sum u100) u70) u2 ;; 40% medium
                u1))))  ;; 30% low
)

(define-private (extract-category-tags (subject-hash (buff 32)))
  ;; Extract category tags using simple hash properties
  (let ((base-val (+ (len subject-hash) block-height)))
    (list 
      (+ (mod base-val u5) u1)
      (+ (mod (+ base-val u1) u5) u1)
      (+ (mod (+ base-val u2) u5) u1)
      (+ (mod (+ base-val u3) u5) u1)
      (+ (mod (+ base-val u4) u5) u1)))
)

(define-private (find-optimal-agent (required-specialization uint) (priority-level uint))
  ;; Find the best available agent for assignment
  ;; In a real implementation, this would iterate through registered agents
  ;; For this example, we'll return none to indicate no agent available
  none
)

(define-private (is-agent-available (agent-principal principal))
  (match (map-get? support-agent-profiles agent-principal)
    agent-data
    (and (get availability-status agent-data)
         (< (get current-workload agent-data) (get maximum-capacity agent-data))
         (>= (get performance-score agent-data) MINIMUM-AGENT-REPUTATION))
    false)
)

(define-private (attempt-automated-resolution (request-id uint))
  ;; Try to resolve request automatically based on category
  (match (map-get? customer-service-requests request-id)
    request-data
    (let ((categories (get category-tags request-data))
          (first-category (unwrap-panic (element-at categories u0))))
      (if (is-eq first-category u1) ;; Category 1: Password reset
          (begin
            (map-set ticket-resolution-history request-id {
              resolver-agent: CONTRACT-ADMINISTRATOR,
              resolution-method: u1,
              resolution-time: block-height,
              customer-rating: u4,
              resolution-notes: "Automated password reset processed"
            })
            (var-set automated-resolution-count (+ (var-get automated-resolution-count) u1))
            true)
          (if (is-eq first-category u2) ;; Category 2: Account info
              (begin
                (map-set ticket-resolution-history request-id {
                  resolver-agent: CONTRACT-ADMINISTRATOR,
                  resolution-method: u1,
                  resolution-time: block-height,
                  customer-rating: u4,
                  resolution-notes: "Automated account information provided"
                })
                (var-set automated-resolution-count (+ (var-get automated-resolution-count) u1))
                true)
              false)))
    false)
)

;; Public functions
(define-public (allow-agent-registration (agent-principal principal)
                                     (agent-name (string-ascii 50)) 
                                     (specializations (list 5 uint))
                                     (max-capacity uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-ADMINISTRATOR) ERR-UNAUTHORIZED)
    (asserts! (> max-capacity u0) ERR-INVALID-TICKET)
    (asserts! (<= max-capacity MAXIMUM-AGENT-WORKLOAD) ERR-INVALID-TICKET)
    
    (map-set support-agent-profiles agent-principal {
      agent-name: agent-name,
      specialization-areas: specializations,
      current-workload: u0,
      maximum-capacity: max-capacity,
      availability-status: true,
      performance-score: u80,
      total-resolved-cases: u0
    })
    
    (var-set active-support-agents (+ (var-get active-support-agents) u1))
    (ok true)
  )
)


(define-public (update-agent-availability (availability bool))
  (let ((agent-data (unwrap! (map-get? support-agent-profiles tx-sender) ERR-AGENT-NOT-FOUND)))
    (map-set support-agent-profiles tx-sender
      (merge agent-data {availability-status: availability}))
    (ok true)
  )
)

(define-public (resolve-service-request (request-id uint) (customer-rating uint) (resolution-notes (string-ascii 200)))
  (let ((request-data (unwrap! (map-get? customer-service-requests request-id) ERR-TICKET-NOT-FOUND))
        (agent-data (unwrap! (map-get? support-agent-profiles tx-sender) ERR-AGENT-NOT-FOUND)))
    
    (asserts! (is-eq (some tx-sender) (get assigned-agent request-data)) ERR-UNAUTHORIZED)
    (asserts! (and (>= customer-rating u1) (<= customer-rating u5)) ERR-INVALID-PRIORITY)
    
    ;; Update request status to resolved
    (map-set customer-service-requests request-id
      (merge request-data {current-status: u4, last-update-block: block-height}))
    
    ;; Record resolution details
    (map-set ticket-resolution-history request-id {
      resolver-agent: tx-sender,
      resolution-method: u2, ;; Agent resolved
      resolution-time: block-height,
      customer-rating: customer-rating,
      resolution-notes: resolution-notes
    })
    
    ;; Update agent metrics
    (map-set support-agent-profiles tx-sender
      (merge agent-data {
        current-workload: (- (get current-workload agent-data) u1),
        total-resolved-cases: (+ (get total-resolved-cases agent-data) u1),
        performance-score: (/ (+ (* (get performance-score agent-data) u9) (* customer-rating u20)) u10)
      }))
    
    ;; Update customer satisfaction
    (match (map-get? customer-satisfaction-records (get customer-principal request-data))
      customer-record
      (map-set customer-satisfaction-records (get customer-principal request-data)
        (merge customer-record {
          total-interactions: (+ (get total-interactions customer-record) u1),
          average-satisfaction: (/ (+ (* (get average-satisfaction customer-record) 
                                       (get total-interactions customer-record))
                                     customer-rating)
                                  (+ (get total-interactions customer-record) u1)),
          last-interaction-block: block-height
        }))
      (map-set customer-satisfaction-records (get customer-principal request-data) {
        total-interactions: u1,
        average-satisfaction: customer-rating,
        last-interaction-block: block-height,
        service-tier: u1,
        language-preference: u1
      }))
    
    (var-set total-resolved-tickets (+ (var-get total-resolved-tickets) u1))
    (ok true)
  )
)

(define-public (escalate-service-request (request-id uint) (escalation-reason (string-ascii 200)))
  (let ((request-data (unwrap! (map-get? customer-service-requests request-id) ERR-TICKET-NOT-FOUND)))
    (asserts! (or (is-eq tx-sender CONTRACT-ADMINISTRATOR)
                  (is-eq (some tx-sender) (get assigned-agent request-data))) ERR-UNAUTHORIZED)
    
    ;; Update to escalated status and increase priority
    (map-set customer-service-requests request-id
      (merge request-data {
        current-status: u3, ;; In Progress (escalated)
        priority-level: (if (< (get priority-level request-data) u4) 
                           (+ (get priority-level request-data) u1)
                           u4),
        last-update-block: block-height,
        assigned-agent: none ;; Unassign for specialist reassignment
      }))
    
    ;; If previously assigned agent, reduce their workload
    (match (get assigned-agent request-data)
      agent-principal
      (map-set support-agent-profiles agent-principal
        (merge (unwrap-panic (map-get? support-agent-profiles agent-principal))
               {current-workload: (- (get current-workload 
                                       (unwrap-panic (map-get? support-agent-profiles agent-principal))) u1)}))
      true)
    
    (ok true)
  )
)

(define-public (close-expired-requests)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-ADMINISTRATOR) ERR-UNAUTHORIZED)
    ;; In a real implementation, this would iterate through expired requests
    ;; For this example, we'll just update system metrics
    (var-set system-satisfaction-score 
      (if (> (var-get system-satisfaction-score) u5) 
          (- (var-get system-satisfaction-score) u1)
          u75))
    (ok true)
  )
)

(define-public (update-response-template (template-id uint) (template-content (string-ascii 300)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-ADMINISTRATOR) ERR-UNAUTHORIZED)
    (map-set automated-response-templates template-id template-content)
    (ok true)
  )
)

;; Initialize system
(begin
  (var-set total-service-requests u0)
  (var-set total-resolved-tickets u0)
  (var-set system-satisfaction-score u80)
  (var-set active-support-agents u0)
  (var-set automated-resolution-count u0)
  
  ;; Set up default response templates
  (map-set automated-response-templates u1 "Password reset link sent to your registered email address.")
  (map-set automated-response-templates u2 "Account information has been updated in your profile.")
  (map-set automated-response-templates u3 "Your inquiry has been forwarded to our billing department.")
  (map-set automated-response-templates u4 "Technical documentation has been sent to your email.")
)