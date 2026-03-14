;; title: green_energy_audit_registry
;; version: 1.0.0
;; summary: Smart contract for Green Energy Audit Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-NOT-AUDITOR u403)

(define-map auditors
  { auditor-id: principal }
  { name: (string-ascii 100), certified: bool, created-at: uint })

(define-map audits
  { audit-id: uint }
  { property-address: (string-ascii 200), auditor: principal, 
    energy-score: uint, timestamp: uint, status: (string-ascii 20) })

(define-map audit-reports
  { audit-id: uint }
  { findings: (string-ascii 500), recommendations: (string-ascii 500), 
    co2-reduction-potential: uint })

(define-data-var next-audit-id uint u1)
(define-data-var total-audits uint u0)

(define-public (register-auditor (auditor-id principal) (name (string-ascii 100)))
  (let ((existing (map-get? auditors { auditor-id: auditor-id })))
    (if (is-some existing)
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set auditors { auditor-id: auditor-id } 
          { name: name, certified: false, created-at: burn-block-height })
        (ok true)))))

(define-public (certify-auditor (auditor-id principal))
  (if (is-eq tx-sender contract-owner)
    (let ((auditor (map-get? auditors { auditor-id: auditor-id })))
      (if (is-some auditor)
        (begin
          (map-set auditors { auditor-id: auditor-id } 
            (merge (unwrap-panic auditor) { certified: true }))
          (ok true))
        (err ERR-NOT-FOUND)))
    (err ERR-UNAUTHORIZED)))

(define-public (submit-audit (property-address (string-ascii 200)) (energy-score uint))
  (let ((audit-id (var-get next-audit-id)))
    (if (or (> energy-score u100) (is-eq energy-score u0))
      (err ERR-INVALID-INPUT)
      (let ((auditor (map-get? auditors { auditor-id: tx-sender })))
        (if (is-none auditor)
          (err ERR-NOT-AUDITOR)
          (begin
            (map-set audits { audit-id: audit-id }
              { property-address: property-address, auditor: tx-sender, 
                energy-score: energy-score, timestamp: burn-block-height, 
                status: "pending" })
            (var-set next-audit-id (+ audit-id u1))
            (var-set total-audits (+ (var-get total-audits) u1))
            (ok audit-id)))))))

(define-public (submit-audit-report (audit-id uint) (findings (string-ascii 500)) 
                                    (recommendations (string-ascii 500)) 
                                    (co2-potential uint))
  (let ((audit (map-get? audits { audit-id: audit-id })))
    (if (is-none audit)
      (err ERR-NOT-FOUND)
      (if (is-eq tx-sender (get auditor (unwrap-panic audit)))
        (begin
          (map-set audit-reports { audit-id: audit-id }
            { findings: findings, recommendations: recommendations, 
              co2-reduction-potential: co2-potential })
          (map-set audits { audit-id: audit-id }
            (merge (unwrap-panic audit) { status: "completed" }))
          (ok true))
        (err ERR-UNAUTHORIZED)))))

(define-read-only (get-audit (audit-id uint))
  (map-get? audits { audit-id: audit-id }))

(define-read-only (get-audit-report (audit-id uint))
  (map-get? audit-reports { audit-id: audit-id }))

(define-read-only (get-auditor-info (auditor-id principal))
  (map-get? auditors { auditor-id: auditor-id }))

(define-constant contract-owner tx-sender)
