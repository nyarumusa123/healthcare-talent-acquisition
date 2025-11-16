
(define-map candidates
  { candidate-id: uint }
  { email: (string-ascii 128), healthcare-specialty: (string-ascii 64), experience-years: uint, registered: bool }
)

(define-map credentials
  { credential-id: uint }
  { candidate-id: uint, credential-type: (string-ascii 64), issuer: (string-ascii 64), verified: bool }
)

(define-map interviews
  { interview-id: uint }
  { candidate-id: uint, interview-date: uint, interviewer: principal, score: uint, status: (string-ascii 16) }
)

(define-map onboarding-records
  { record-id: uint }
  { candidate-id: uint, hired-date: uint, facility-id: uint, position: (string-ascii 64), onboarding-status: (string-ascii 16) }
)

(define-data-var next-candidate-id uint u0)
(define-data-var next-credential-id uint u0)
(define-data-var next-interview-id uint u0)
(define-data-var next-record-id uint u0)
(define-data-var agency-admin principal tx-sender)

(define-public (register-candidate (email (string-ascii 128)) (specialty (string-ascii 64)) (experience-years uint))
  (begin
    (asserts! (> (len email) u0) (err u1))
    (asserts! (> (len specialty) u0) (err u2))
    (let ((candidate-id (var-get next-candidate-id)))
      (begin
        (map-set candidates { candidate-id: candidate-id }
          { email: email, healthcare-specialty: specialty, experience-years: experience-years, registered: true }
        )
        (var-set next-candidate-id (+ candidate-id u1))
        (ok candidate-id)
      )
    )
  )
)

(define-public (add-credential (candidate-id uint) (credential-type (string-ascii 64)) (issuer (string-ascii 64)))
  (begin
    (asserts! (is-some (map-get? candidates { candidate-id: candidate-id })) (err u3))
    (asserts! (is-eq tx-sender (var-get agency-admin)) (err u4))
    (let ((credential-id (var-get next-credential-id)))
      (begin
        (map-set credentials { credential-id: credential-id }
          { candidate-id: candidate-id, credential-type: credential-type, issuer: issuer, verified: false }
        )
        (var-set next-credential-id (+ credential-id u1))
        (ok credential-id)
      )
    )
  )
)

(define-public (verify-credential (credential-id uint))
  (begin
    (asserts! (is-some (map-get? credentials { credential-id: credential-id })) (err u5))
    (asserts! (is-eq tx-sender (var-get agency-admin)) (err u4))
    (let ((cred (unwrap! (map-get? credentials { credential-id: credential-id }) (err u5))))
      (ok (map-set credentials { credential-id: credential-id }
        { candidate-id: (get candidate-id cred), credential-type: (get credential-type cred), issuer: (get issuer cred), verified: true }
      ))
    )
  )
)

(define-public (schedule-interview (candidate-id uint) (interview-date uint) (interviewer principal))
  (begin
    (asserts! (is-some (map-get? candidates { candidate-id: candidate-id })) (err u3))
    (asserts! (is-eq tx-sender (var-get agency-admin)) (err u4))
    (let ((interview-id (var-get next-interview-id)))
      (begin
        (map-set interviews { interview-id: interview-id }
          { candidate-id: candidate-id, interview-date: interview-date, interviewer: interviewer, score: u0, status: "scheduled" }
        )
        (var-set next-interview-id (+ interview-id u1))
        (ok interview-id)
      )
    )
  )
)

(define-public (complete-interview (interview-id uint) (score uint))
  (begin
    (asserts! (is-some (map-get? interviews { interview-id: interview-id })) (err u6))
    (asserts! (and (>= score u0) (<= score u100)) (err u7))
    (let ((interview (unwrap! (map-get? interviews { interview-id: interview-id }) (err u6))))
      (ok (map-set interviews { interview-id: interview-id }
        { candidate-id: (get candidate-id interview), interview-date: (get interview-date interview), interviewer: (get interviewer interview), score: score, status: "completed" }
      ))
    )
  )
)

(define-public (create-onboarding-record (candidate-id uint) (hired-date uint) (facility-id uint) (position (string-ascii 64)))
  (begin
    (asserts! (is-some (map-get? candidates { candidate-id: candidate-id })) (err u3))
    (asserts! (is-eq tx-sender (var-get agency-admin)) (err u4))
    (let ((record-id (var-get next-record-id)))
      (begin
        (map-set onboarding-records { record-id: record-id }
          { candidate-id: candidate-id, hired-date: hired-date, facility-id: facility-id, position: position, onboarding-status: "initiated" }
        )
        (var-set next-record-id (+ record-id u1))
        (ok record-id)
      )
    )
  )
)

(define-read-only (get-candidate (candidate-id uint))
  (map-get? candidates { candidate-id: candidate-id })
)

(define-read-only (get-credential (credential-id uint))
  (map-get? credentials { credential-id: credential-id })
)

(define-read-only (get-interview (interview-id uint))
  (map-get? interviews { interview-id: interview-id })
)

(define-read-only (get-onboarding-record (record-id uint))
  (map-get? onboarding-records { record-id: record-id })
)

(define-read-only (get-agency-admin)
  (var-get agency-admin)
)

