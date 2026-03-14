;; PayAid - Blockchain NGO Payroll (Transparent disbursement system)
;; Single-contract, no traits, no cross-contract calls.
;; Roles: owner, admin, HR, auditor (auditor is read-only by convention).

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants & Error Codes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-constant ERR-UNAUTHORIZED u100)
(define-constant ERR-EMPLOYEE-EXISTS u101)
(define-constant ERR-EMPLOYEE-NOT-FOUND u102)
(define-constant ERR-INACTIVE u103)
(define-constant ERR-ALREADY-PAID u104)
(define-constant ERR-INSUFFICIENT-FUNDS u105)
(define-constant ERR-INVALID-SALARY u106)
(define-constant ERR-NO-CHANGE u107)

(define-constant MAX-NAME-LEN u64)
(define-constant MAX-DEPT-LEN u32)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data Vars
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-data-var contract-owner principal tx-sender)
(define-data-var current-period uint u1)
(define-data-var total-employees uint u0)

;; Optional organizational label
(define-data-var org-name (string-ascii 64) "PayAid")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Maps: roles & employees
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Access roles
(define-map admins {who: principal} {enabled: bool})
(define-map hr {who: principal} {enabled: bool})
(define-map auditors {who: principal} {enabled: bool})

;; Employees
(define-map employees
  {who: principal}
  {
    name: (string-ascii 64),
    department: (string-ascii 32),
    salary: uint,               ;; uSTX per period
    active: bool,
    last-paid-period: uint,     ;; last period index paid
    start-height: uint          ;; block-height when added
  }
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Utilities
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (get-owner)
  (ok (var-get contract-owner))
)

(define-read-only (get-period)
  (ok (var-get current-period))
)

(define-read-only (get-total-employees)
  (ok (var-get total-employees))
)

(define-read-only (get-org-name)
  (ok (var-get org-name))
)

(define-read-only (has-admin (who principal))
  (begin
    (if (is-eq who (var-get contract-owner))
        (ok true)
        (match (map-get? admins { who: who })
          admin-rec (ok (get enabled admin-rec))
          (ok false)
        )
    )
  )
)

(define-read-only (has-hr (who principal))
  (match (map-get? hr { who: who })
    rec (ok (get enabled rec))
    (ok false)
  )
)

(define-read-only (has-auditor (who principal))
  (match (map-get? auditors { who: who })
    rec (ok (get enabled rec))
    (ok false)
  )
)

(define-private (is-owner (who principal))
  (is-eq who (var-get contract-owner))
)

(define-private (assert-admin-or-owner (who principal))
  (let ((is-admin (match (map-get? admins { who: who })
                          rec (get enabled rec)
                          false)))
    (if (or (is-owner who) is-admin)
        (ok true)
        (err ERR-UNAUTHORIZED)
    )
  )
)

(define-private (assert-hr-or-admin (who principal))
  (let ((admin? (match (map-get? admins { who: who }) rec (get enabled rec) false))
        (hr?    (match (map-get? hr { who: who })     rec (get enabled rec) false)))
    (if (or admin? hr? (is-owner who))
        (ok true)
        (err ERR-UNAUTHORIZED)
    )
  )
)

(define-read-only (get-employee (p principal))
  (match (map-get? employees { who: p })
    e (ok (some e))
    (ok none)
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Role Management
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (set-org-name (name (string-ascii 64)))
  (if (is-owner tx-sender)
      (begin (var-set org-name name) (ok true))
      (err ERR-UNAUTHORIZED)
  )
)

(define-public (add-admin (who principal))
  (if (is-owner tx-sender)
      (begin (map-set admins { who: who } { enabled: true }) (ok true))
      (err ERR-UNAUTHORIZED)
  )
)

(define-public (remove-admin (who principal))
  (if (is-owner tx-sender)
      (begin (map-set admins { who: who } { enabled: false }) (ok true))
      (err ERR-UNAUTHORIZED)
  )
)

(define-public (add-hr (who principal))
  (begin
(unwrap! (assert-admin-or-owner tx-sender) (err ERR-UNAUTHORIZED))
    (map-set hr { who: who } { enabled: true })
    (ok true)
  )
)

(define-public (remove-hr (who principal))
  (begin
(unwrap! (assert-admin-or-owner tx-sender) (err ERR-UNAUTHORIZED))
    (map-set hr { who: who } { enabled: false })
    (ok true)
  )
)

(define-public (add-auditor (who principal))
  (begin
(unwrap! (assert-admin-or-owner tx-sender) (err ERR-UNAUTHORIZED))
    (map-set auditors { who: who } { enabled: true })
    (ok true)
  )
)

(define-public (remove-auditor (who principal))
  (begin
(unwrap! (assert-admin-or-owner tx-sender) (err ERR-UNAUTHORIZED))
    (map-set auditors { who: who } { enabled: false })
    (ok true)
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Employee Management
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-private (initial-last-paid (period uint))
  ;; Initialize as u0 so that if current-period >= u1, the first claim is allowed immediately.
  u0
)

(define-public (add-employee (p principal)
                             (name (string-ascii 64))
                             (department (string-ascii 32))
                             (salary uint))
  (begin
(unwrap! (assert-hr-or-admin tx-sender) (err ERR-UNAUTHORIZED))
    (if (> salary u0)
        (match (map-get? employees { who: p })
          existing (err ERR-EMPLOYEE-EXISTS)
          (let (
                (period (var-get current-period))
(start u0)
               )
            (map-set employees { who: p }
              {
                name: name,
                department: department,
                salary: salary,
                active: true,
                last-paid-period: (initial-last-paid period),
                start-height: start
              }
            )
            (var-set total-employees (to-uint (+ (to-int (var-get total-employees)) 1)))
            (print {event: "employee-added", who: p, salary: salary, period: period})
            (ok true)
          )
        )
        (err ERR-INVALID-SALARY)
    )
  )
)

(define-public (set-employee-salary (p principal) (salary uint))
  (begin
(unwrap! (assert-hr-or-admin tx-sender) (err ERR-UNAUTHORIZED))
    (if (> salary u0)
        (match (map-get? employees { who: p })
          emp (let ((old (get salary emp)))
                (if (not (is-eq old salary))
                    (begin
                      (map-set employees { who: p } (merge emp { salary: salary }))
                      (print {event: "salary-updated", who: p, old: old, new: salary})
                      (ok true)
                    )
                    (err ERR-NO-CHANGE)
                )
              )
          (err ERR-EMPLOYEE-NOT-FOUND)
        )
        (err ERR-INVALID-SALARY)
    )
  )
)

(define-public (set-employee-active (p principal) (active bool))
  (begin
(unwrap! (assert-hr-or-admin tx-sender) (err ERR-UNAUTHORIZED))
    (match (map-get? employees { who: p })
      emp (let ((old (get active emp)))
            (if (not (is-eq old active))
                (begin
                  (map-set employees { who: p } (merge emp { active: active }))
                  (print {event: "employee-active-updated", who: p, active: active})
                  (ok true)
                )
                (err ERR-NO-CHANGE)
            )
          )
      (err ERR-EMPLOYEE-NOT-FOUND)
    )
  )
)

(define-public (set-employee-metadata (p principal)
                                      (name (string-ascii 64))
                                      (department (string-ascii 32)))
  (begin
(unwrap! (assert-hr-or-admin tx-sender) (err ERR-UNAUTHORIZED))
    (match (map-get? employees { who: p })
      emp (begin
            (map-set employees { who: p } (merge emp { name: name, department: department }))
            (print {event: "employee-metadata-updated", who: p})
            (ok true)
          )
      (err ERR-EMPLOYEE-NOT-FOUND)
    )
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Period Management
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (roll-period)
  (begin
(unwrap! (assert-admin-or-owner tx-sender) (err ERR-UNAUTHORIZED))
(var-set current-period (to-uint (+ (to-int (var-get current-period)) 1)))
    (print {event: "period-rolled", new-period: (var-get current-period)})
    (ok (var-get current-period))
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Treasury / Funding
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Deposit STX from caller to the contract treasury.
;; Note: This uses STX transfer from tx-sender to this contract. In practice,
;; users can also transfer STX directly to the contract principal off-chain.
(define-public (fund-treasury (amount uint))
  (begin
(unwrap! (assert-hr-or-admin tx-sender) (err ERR-UNAUTHORIZED))
    (if (> amount u0)
        (let ((res (as-contract (stx-transfer? amount tx-sender tx-sender))))
          (match res
            okv (begin (print {event: "funded", from: tx-sender, amount: amount}) (ok true))
            errv (err ERR-INSUFFICIENT-FUNDS)
          )
        )
        (err ERR-INVALID-SALARY)
    )
  )
)

;; Owner can withdraw surplus to a chosen principal.
(define-public (withdraw-surplus (amount uint) (to principal))
  (if (is-owner tx-sender)
      (if (> amount u0)
          (let ((res (as-contract (stx-transfer? amount tx-sender to))))
            (match res
              okv (begin (print {event: "withdraw", to: to, amount: amount}) (ok true))
              errv (err ERR-INSUFFICIENT-FUNDS)
            )
          )
          (err ERR-INVALID-SALARY)
      )
      (err ERR-UNAUTHORIZED)
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Claims (Employee Salary)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (claim-salary)
  (let (
        (caller tx-sender)
        (period (var-get current-period))
       )
    (match (map-get? employees { who: caller })
      emp (let ((active (get active emp))
                (last (get last-paid-period emp))
                (salary (get salary emp)))
            (if active
                (if (> salary u0)
                    (if (< last period)
                        (let ((res (as-contract (stx-transfer? salary tx-sender caller))))
                          (match res
                            okv (begin
                                  (map-set employees { who: caller }
                                    (merge emp { last-paid-period: period }))
                                  (print {event: "claimed", who: caller, period: period, amount: salary})
                                  (ok true)
                                )
                            errv (err ERR-INSUFFICIENT-FUNDS)
                          )
                        )
                        (err ERR-ALREADY-PAID)
                    )
                    (err ERR-INVALID-SALARY)
                )
                (err ERR-INACTIVE)
            )
          )
      (err ERR-EMPLOYEE-NOT-FOUND)
    )
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Read-Only Views
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (is-employee (p principal))
  (ok (is-some (map-get? employees { who: p })))
)

(define-read-only (employee-can-claim (p principal))
  (match (map-get? employees { who: p })
    emp (let ((active (get active emp))
              (last (get last-paid-period emp))
              (period (var-get current-period)))
          (ok (and active (< last period)))
        )
    (ok false)
  )
)

(define-read-only (employee-info (p principal))
  (match (map-get? employees { who: p })
    emp (ok (some emp))
    (ok none)
  )
)

(define-read-only (whoami)
  (ok tx-sender)
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; End of Contract
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
