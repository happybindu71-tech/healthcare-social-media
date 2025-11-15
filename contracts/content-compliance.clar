(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-INVALID-DATA (err u400))

(define-data-var content-counter uint u0)
(define-data-var audit-counter uint u0)

(define-map content-posts
  { post-id: uint }
  { publisher: principal, post-text: (string-ascii 256), compliance-status: (string-ascii 20), engagement-count: uint }
)

(define-map compliance-audits
  { audit-id: uint }
  { post-id: uint, auditor: principal, hipaa-compliant: bool, branded-correctly: bool, audit-date: uint }
)

(define-map reputation-scores
  { publisher: principal }
  { engagement-rate: uint, compliance-rate: uint, total-posts: uint, flagged-count: uint }
)

(define-map content-guidelines
  { guideline-id: uint }
  { rule-text: (string-ascii 128), enforcement-level: uint, active: bool }
)

(define-public (publish-content (post-text (string-ascii 256)))
  (begin
    (asserts! (> (len post-text) u0) ERR-INVALID-DATA)
    (let ((post-id (var-get content-counter)))
      (begin
        (map-set content-posts
          { post-id: post-id }
          { publisher: tx-sender, post-text: post-text, compliance-status: "pending", engagement-count: u0 }
        )
        (let ((rep (map-get? reputation-scores { publisher: tx-sender })))
          (match rep
            r (map-set reputation-scores
              { publisher: tx-sender }
              { engagement-rate: (get engagement-rate r), compliance-rate: (get compliance-rate r), total-posts: (+ (get total-posts r) u1), flagged-count: (get flagged-count r) }
            )
            (map-set reputation-scores
              { publisher: tx-sender }
              { engagement-rate: u0, compliance-rate: u100, total-posts: u1, flagged-count: u0 }
            )
          )
        )
        (var-set content-counter (+ post-id u1))
        (ok post-id)
      )
    )
  )
)

(define-public (audit-content (post-id uint) (hipaa-compliant bool) (branded-correctly bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (is-some (map-get? content-posts { post-id: post-id })) ERR-NOT-FOUND)
    (let ((audit-id (var-get audit-counter)))
      (begin
        (map-set compliance-audits
          { audit-id: audit-id }
          { post-id: post-id, auditor: tx-sender, hipaa-compliant: hipaa-compliant, branded-correctly: branded-correctly, audit-date: u0 }
        )
        (let ((post (unwrap! (map-get? content-posts { post-id: post-id }) ERR-NOT-FOUND)))
          (let ((new-status (if (and hipaa-compliant branded-correctly) "approved" "flagged")))
            (map-set content-posts
              { post-id: post-id }
              { publisher: (get publisher post), post-text: (get post-text post), compliance-status: new-status, engagement-count: (get engagement-count post) }
            )
          )
        )
        (var-set audit-counter (+ audit-id u1))
        (ok audit-id)
      )
    )
  )
)

(define-public (record-engagement (post-id uint) (engagement-delta uint))
  (begin
    (let ((post (unwrap! (map-get? content-posts { post-id: post-id }) ERR-NOT-FOUND)))
      (begin
        (map-set content-posts
          { post-id: post-id }
          { publisher: (get publisher post), post-text: (get post-text post), compliance-status: (get compliance-status post), engagement-count: (+ (get engagement-count post) engagement-delta) }
        )
        (ok true)
      )
    )
  )
)

(define-read-only (get-content (post-id uint))
  (map-get? content-posts { post-id: post-id })
)

(define-read-only (get-audit (audit-id uint))
  (map-get? compliance-audits { audit-id: audit-id })
)

(define-read-only (get-reputation (publisher principal))
  (map-get? reputation-scores { publisher: publisher })
)

