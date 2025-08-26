;; ScholarshipFund Protocol
;; Merit-based scholarship distribution with transparent selection and milestone payments

;; Define the fungible token for scholarship payments
(define-fungible-token scholarship-token)

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-insufficient-funds (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-student-not-found (err u104))
(define-constant err-milestone-not-found (err u105))
(define-constant err-milestone-already-completed (err u106))

;; Data variables
(define-data-var total-fund uint u0)
(define-data-var next-student-id uint u1)

;; Student data structure
(define-map students 
  uint 
  {
    student-address: principal,
    total-scholarship: uint,
    milestones-completed: uint,
    total-milestones: uint,
    is-active: bool,
    merit-score: uint
  })

;; Milestone tracking
(define-map student-milestones 
  {student-id: uint, milestone-id: uint}
  {
    amount: uint,
    completed: bool,
    completion-date: uint
  })

;; Fund deposit tracking
(define-map fund-deposits principal uint)

;; Function 1: Award Scholarship - Creates scholarship allocation for qualified students
(define-public (award-scholarship 
    (student-address principal)
    (total-amount uint)
    (milestone-count uint)
    (merit-score uint))
  (let (
    (student-id (var-get next-student-id))
    (amount-per-milestone (/ total-amount milestone-count))
  )
    ;; Only contract owner can award scholarships
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> total-amount u0) err-invalid-amount)
    (asserts! (> milestone-count u0) err-invalid-amount)
    (asserts! (>= merit-score u50) err-not-authorized) ;; Minimum merit score of 50
    
    ;; Check if sufficient funds are available
    (asserts! (>= (var-get total-fund) total-amount) err-insufficient-funds)
    
    ;; Create student record
    (map-set students student-id {
      student-address: student-address,
      total-scholarship: total-amount,
      milestones-completed: u0,
      total-milestones: milestone-count,
      is-active: true,
      merit-score: merit-score
    })
    
    ;; Initialize milestones for the student
    (map-set student-milestones 
      {student-id: student-id, milestone-id: u1}
      {
        amount: amount-per-milestone,
        completed: false,
        completion-date: u0
      })
    
    ;; Increment student ID for next allocation
    (var-set next-student-id (+ student-id u1))
    
    ;; Mint initial milestone payment to student
    (try! (ft-mint? scholarship-token amount-per-milestone student-address))
    
    ;; Reduce available fund
    (var-set total-fund (- (var-get total-fund) total-amount))
    
    (print {
      event: "scholarship-awarded",
      student-id: student-id,
      student-address: student-address,
      total-amount: total-amount,
      merit-score: merit-score
    })
    
    (ok student-id)))

;; Function 2: Process Milestone Payment - Releases payment upon milestone completion
(define-public (process-milestone-payment 
    (student-id uint)
    (milestone-id uint)
    (completion-proof (buff 256)))
  (let (
    (student-data (unwrap! (map-get? students student-id) err-student-not-found))
    (milestone-data (unwrap! (map-get? student-milestones {student-id: student-id, milestone-id: milestone-id}) err-milestone-not-found))
  )
    ;; Only contract owner can process milestone payments (after verification)
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    ;; Check if student is active
    (asserts! (get is-active student-data) err-not-authorized)
    
    ;; Check if milestone is not already completed
    (asserts! (not (get completed milestone-data)) err-milestone-already-completed)
    
    ;; Check if this is not the first milestone (already paid during award)
    (asserts! (> milestone-id u1) err-not-authorized)
    
    ;; Mark milestone as completed
    (map-set student-milestones 
      {student-id: student-id, milestone-id: milestone-id}
      {
        amount: (get amount milestone-data),
        completed: true,
        completion-date: stacks-block-height
      })
    
    ;; Update student's completed milestones count
    (map-set students student-id 
      (merge student-data {
        milestones-completed: (+ (get milestones-completed student-data) u1)
      }))
    
    ;; Transfer milestone payment to student
    (try! (ft-mint? scholarship-token (get amount milestone-data) (get student-address student-data)))
    
    (print {
      event: "milestone-completed",
      student-id: student-id,
      milestone-id: milestone-id,
      amount: (get amount milestone-data),
      student-address: (get student-address student-data),
      completion-proof: completion-proof
    })
    
    (ok true)))

;; Read-only functions

;; Get student information
(define-read-only (get-student-info (student-id uint))
  (ok (map-get? students student-id)))

;; Get milestone information
(define-read-only (get-milestone-info (student-id uint) (milestone-id uint))
  (ok (map-get? student-milestones {student-id: student-id, milestone-id: milestone-id})))

;; Get total fund available
(define-read-only (get-total-fund)
  (ok (var-get total-fund)))

;; Get student token balance
(define-read-only (get-student-balance (student-address principal))
  (ok (ft-get-balance scholarship-token student-address)))

;; Initialize contract with initial funding
(define-public (initialize-fund (initial-amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> initial-amount u0) err-invalid-amount)
    (var-set total-fund initial-amount)
    (ok true)))

;; Deposit additional funds to the scholarship pool
(define-public (deposit-funds (amount uint))
  (begin
    (asserts! (> amount u0) err-invalid-amount)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set fund-deposits tx-sender
             (+ (default-to u0 (map-get? fund-deposits tx-sender)) amount))
    (var-set total-fund (+ (var-get total-fund) amount))
    (print {event: "funds-deposited", depositor: tx-sender, amount: amount})
    (ok true)))