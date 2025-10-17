;; Infringement Detection Monitor Smart Contract
;; Monitors trademark infringement, counterfeit products, and unauthorized usage
;; across multiple channels with comprehensive evidence collection

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-INVALID-BRAND (err u101))
(define-constant ERR-BRAND-EXISTS (err u102))
(define-constant ERR-BRAND-NOT-FOUND (err u103))
(define-constant ERR-INVALID-VIOLATION (err u104))
(define-constant ERR-VIOLATION-EXISTS (err u105))
(define-constant ERR-VIOLATION-NOT-FOUND (err u106))
(define-constant ERR-INVALID-EVIDENCE (err u107))
(define-constant ERR-INSUFFICIENT-DATA (err u108))

;; Violation severity levels
(define-constant SEVERITY-LOW u1)
(define-constant SEVERITY-MEDIUM u2)
(define-constant SEVERITY-HIGH u3)
(define-constant SEVERITY-CRITICAL u4)

;; Channel types
(define-constant CHANNEL-ECOMMERCE u1)
(define-constant CHANNEL-SOCIAL-MEDIA u2)
(define-constant CHANNEL-PHYSICAL u3)
(define-constant CHANNEL-DOMAIN u4)
(define-constant CHANNEL-ADVERTISING u5)

;; Data structures
(define-map registered-brands
    { brand-id: uint }
    {
        owner: principal,
        brand-name: (string-ascii 128),
        trademark-number: (string-ascii 64),
        registration-date: uint,
        protection-level: uint,
        monitored-channels: (list 10 uint),
        active: bool,
        total-violations: uint,
        last-violation-date: uint
    }
)

(define-map trademark-violations
    { violation-id: uint }
    {
        brand-id: uint,
        infringer: (string-ascii 256),
        violation-type: (string-ascii 32), ;; "trademark", "counterfeit", "unauthorized"
        channel-type: uint,
        channel-url: (string-ascii 512),
        severity: uint,
        detection-date: uint,
        description: (string-ascii 512),
        evidence-hash: (string-ascii 64),
        status: (string-ascii 16), ;; "detected", "verified", "disputed", "resolved"
        reporter: principal
    }
)

(define-map infringer-profiles
    { infringer-id: (string-ascii 256) }
    {
        total-violations: uint,
        first-violation-date: uint,
        last-violation-date: uint,
        violation-channels: (list 10 uint),
        risk-score: uint,
        repeat-offender: bool,
        blocked-status: bool
    }
)

(define-map evidence-collection
    { evidence-id: uint }
    {
        violation-id: uint,
        evidence-type: (string-ascii 32), ;; "screenshot", "document", "transaction", "communication"
        evidence-hash: (string-ascii 64),
        collection-date: uint,
        collector: principal,
        verification-status: bool,
        legal-admissible: bool
    }
)

(define-map monitoring-agents
    { agent: principal }
    {
        authorized: bool,
        monitoring-channels: (list 10 uint),
        detection-count: uint,
        accuracy-rate: uint,
        last-active: uint
    }
)

(define-map channel-statistics
    { channel-type: uint }
    {
        total-violations: uint,
        active-cases: uint,
        resolution-rate: uint,
        average-severity: uint,
        last-updated: uint
    }
)

;; Data variables
(define-data-var next-brand-id uint u1)
(define-data-var next-violation-id uint u1)
(define-data-var next-evidence-id uint u1)
(define-data-var total-registered-brands uint u0)
(define-data-var total-detected-violations uint u0)
(define-data-var system-accuracy-rate uint u9500) ;; 95%

;; Authorization functions
(define-private (is-contract-owner)
    (is-eq tx-sender CONTRACT-OWNER)
)

(define-private (is-authorized-agent)
    (match (map-get? monitoring-agents { agent: tx-sender })
        agent-data (get authorized agent-data)
        false
    )
)

(define-private (is-brand-owner (brand-id uint))
    (match (map-get? registered-brands { brand-id: brand-id })
        brand-data (is-eq tx-sender (get owner brand-data))
        false
    )
)

;; Core brand registration functions
(define-public (register-brand 
    (brand-name (string-ascii 128))
    (trademark-number (string-ascii 64))
    (protection-level uint)
    (monitored-channels (list 10 uint))
)
    (let (
        (brand-id (var-get next-brand-id))
    )
        ;; Validate inputs
        (asserts! (> (len brand-name) u0) ERR-INVALID-BRAND)
        (asserts! (and (>= protection-level u1) (<= protection-level u5)) ERR-INVALID-BRAND)
        
        ;; Register the brand
        (map-set registered-brands
            { brand-id: brand-id }
            {
                owner: tx-sender,
                brand-name: brand-name,
                trademark-number: trademark-number,
                registration-date: block-height,
                protection-level: protection-level,
                monitored-channels: monitored-channels,
                active: true,
                total-violations: u0,
                last-violation-date: u0
            }
        )
        
        ;; Update counters
        (var-set next-brand-id (+ brand-id u1))
        (var-set total-registered-brands (+ (var-get total-registered-brands) u1))
        
        (ok brand-id)
    )
)

(define-public (monitor-trademark-usage 
    (brand-id uint)
    (channel-type uint)
    (monitoring-data (string-ascii 512))
)
    (begin
        (asserts! (or (is-contract-owner) (is-authorized-agent) (is-brand-owner brand-id)) ERR-UNAUTHORIZED)
        (asserts! (is-some (map-get? registered-brands { brand-id: brand-id })) ERR-BRAND-NOT-FOUND)
        
        ;; Update monitoring statistics
        (update-channel-statistics channel-type)
        
        ;; Record monitoring activity
        (update-agent-activity tx-sender)
        
        (ok "monitoring-active")
    )
)

(define-public (detect-counterfeit-products
    (brand-id uint)
    (product-data (string-ascii 512))
    (authenticity-score uint)
    (detection-confidence uint)
)
    (begin
        (asserts! (or (is-contract-owner) (is-authorized-agent)) ERR-UNAUTHORIZED)
        (asserts! (is-some (map-get? registered-brands { brand-id: brand-id })) ERR-BRAND-NOT-FOUND)
        (asserts! (<= authenticity-score u100) ERR-INVALID-VIOLATION)
        (asserts! (<= detection-confidence u100) ERR-INVALID-VIOLATION)
        
        ;; Determine if product is counterfeit based on scores
        (let (
            (is-counterfeit (and (< authenticity-score u30) (> detection-confidence u70)))
            (severity (calculate-counterfeit-severity authenticity-score detection-confidence))
        )
            (if is-counterfeit
                (begin
                    ;; Create violation record if counterfeit detected
                    (create-violation-record brand-id "counterfeit" CHANNEL-ECOMMERCE product-data severity)
                    (ok "counterfeit-detected")
                )
                (ok "authentic-product")
            )
        )
    )
)

(define-public (track-unauthorized-usage
    (brand-id uint)
    (infringer (string-ascii 256))
    (channel-type uint)
    (channel-url (string-ascii 512))
    (usage-description (string-ascii 512))
)
    (let (
        (violation-id (var-get next-violation-id))
        (severity (calculate-usage-severity brand-id channel-type))
    )
        (asserts! (or (is-contract-owner) (is-authorized-agent) (is-brand-owner brand-id)) ERR-UNAUTHORIZED)
        (asserts! (is-some (map-get? registered-brands { brand-id: brand-id })) ERR-BRAND-NOT-FOUND)
        
        ;; Create violation record
        (map-set trademark-violations
            { violation-id: violation-id }
            {
                brand-id: brand-id,
                infringer: infringer,
                violation-type: "unauthorized",
                channel-type: channel-type,
                channel-url: channel-url,
                severity: severity,
                detection-date: block-height,
                description: usage-description,
                evidence-hash: "",
                status: "detected",
                reporter: tx-sender
            }
        )
        
        ;; Update infringer profile
        (update-infringer-profile infringer channel-type)
        
        ;; Update brand violation count
        (update-brand-violation-count brand-id)
        
        ;; Update counters
        (var-set next-violation-id (+ violation-id u1))
        (var-set total-detected-violations (+ (var-get total-detected-violations) u1))
        
        (ok violation-id)
    )
)

(define-public (collect-evidence
    (violation-id uint)
    (evidence-type (string-ascii 32))
    (evidence-hash (string-ascii 64))
)
    (let (
        (evidence-id (var-get next-evidence-id))
    )
        (asserts! (or (is-contract-owner) (is-authorized-agent)) ERR-UNAUTHORIZED)
        (asserts! (is-some (map-get? trademark-violations { violation-id: violation-id })) ERR-VIOLATION-NOT-FOUND)
        (asserts! (> (len evidence-hash) u0) ERR-INVALID-EVIDENCE)
        
        ;; Store evidence record
        (map-set evidence-collection
            { evidence-id: evidence-id }
            {
                violation-id: violation-id,
                evidence-type: evidence-type,
                evidence-hash: evidence-hash,
                collection-date: block-height,
                collector: tx-sender,
                verification-status: false,
                legal-admissible: false
            }
        )
        
        ;; Update violation with evidence hash
        (update-violation-evidence violation-id evidence-hash)
        
        ;; Update counter
        (var-set next-evidence-id (+ evidence-id u1))
        
        (ok evidence-id)
    )
)

(define-public (identify-infringers (infringer-id (string-ascii 256)))
    (match (map-get? infringer-profiles { infringer-id: infringer-id })
        profile-data
        (let (
            (risk-score (calculate-infringer-risk-score profile-data))
            (is-repeat (> (get total-violations profile-data) u3))
        )
            (ok {
                infringer: infringer-id,
                total-violations: (get total-violations profile-data),
                risk-score: risk-score,
                repeat-offender: is-repeat,
                recommendation: (if is-repeat "immediate-enforcement" "standard-monitoring")
            })
        )
        (ok {
            infringer: infringer-id,
            total-violations: u0,
            risk-score: u0,
            repeat-offender: false,
            recommendation: "new-infringer"
        })
    )
)

(define-public (verify-violation (violation-id uint) (verification-status bool))
    (begin
        (asserts! (or (is-contract-owner) (is-authorized-agent)) ERR-UNAUTHORIZED)
        
        (match (map-get? trademark-violations { violation-id: violation-id })
            violation-data
            (begin
                (map-set trademark-violations
                    { violation-id: violation-id }
                    (merge violation-data {
                        status: (if verification-status "verified" "disputed")
                    })
                )
                (ok verification-status)
            )
            ERR-VIOLATION-NOT-FOUND
        )
    )
)

;; Helper functions
(define-private (calculate-counterfeit-severity (authenticity-score uint) (confidence uint))
    (if (and (< authenticity-score u15) (> confidence u90))
        SEVERITY-CRITICAL
        (if (and (< authenticity-score u30) (> confidence u70))
            SEVERITY-HIGH
            (if (< authenticity-score u50)
                SEVERITY-MEDIUM
                SEVERITY-LOW
            )
        )
    )
)

(define-private (calculate-usage-severity (brand-id uint) (channel-type uint))
    (match (map-get? registered-brands { brand-id: brand-id })
        brand-data
        (let (
            (protection-level (get protection-level brand-data))
            (base-severity (if (is-eq channel-type CHANNEL-ECOMMERCE) u3 u2))
        )
            (if (>= protection-level u4) ;; High protection brands
                (+ base-severity u1)
                base-severity
            )
        )
        SEVERITY-LOW
    )
)

(define-private (calculate-infringer-risk-score (profile {total-violations: uint, first-violation-date: uint, last-violation-date: uint, violation-channels: (list 10 uint), risk-score: uint, repeat-offender: bool, blocked-status: bool}))
    (let (
        (violation-count (get total-violations profile))
        (time-span (if (> (get last-violation-date profile) (get first-violation-date profile))
                     (- (get last-violation-date profile) (get first-violation-date profile))
                     u1))
        (frequency-score (* violation-count u10))
        (recency-bonus (if (< (- block-height (get last-violation-date profile)) u1440) u20 u0)) ;; Recent activity
    )
        (+ frequency-score recency-bonus (if (> time-span u0) (/ violation-count time-span) u0))
    )
)

(define-private (update-infringer-profile (infringer (string-ascii 256)) (channel-type uint))
    (let (
        (current-profile (default-to
            {
                total-violations: u0,
                first-violation-date: block-height,
                last-violation-date: block-height,
                violation-channels: (list),
                risk-score: u0,
                repeat-offender: false,
                blocked-status: false
            }
            (map-get? infringer-profiles { infringer-id: infringer })
        ))
        (new-violation-count (+ (get total-violations current-profile) u1))
        (updated-channels (unwrap-panic (as-max-len? (append (get violation-channels current-profile) channel-type) u10)))
    )
        (map-set infringer-profiles
            { infringer-id: infringer }
            (merge current-profile {
                total-violations: new-violation-count,
                last-violation-date: block-height,
                violation-channels: updated-channels,
                repeat-offender: (> new-violation-count u3)
            })
        )
    )
)

(define-private (update-brand-violation-count (brand-id uint))
    (match (map-get? registered-brands { brand-id: brand-id })
        brand-data
        (map-set registered-brands
            { brand-id: brand-id }
            (merge brand-data {
                total-violations: (+ (get total-violations brand-data) u1),
                last-violation-date: block-height
            })
        )
        false
    )
)

(define-private (update-channel-statistics (channel-type uint))
    (let (
        (current-stats (default-to
            {
                total-violations: u0,
                active-cases: u0,
                resolution-rate: u0,
                average-severity: u0,
                last-updated: u0
            }
            (map-get? channel-statistics { channel-type: channel-type })
        ))
    )
        (map-set channel-statistics
            { channel-type: channel-type }
            (merge current-stats {
                total-violations: (+ (get total-violations current-stats) u1),
                active-cases: (+ (get active-cases current-stats) u1),
                last-updated: block-height
            })
        )
    )
)

(define-private (update-agent-activity (agent principal))
    (match (map-get? monitoring-agents { agent: agent })
        agent-data
        (map-set monitoring-agents
            { agent: agent }
            (merge agent-data {
                detection-count: (+ (get detection-count agent-data) u1),
                last-active: block-height
            })
        )
        false
    )
)

(define-private (update-violation-evidence (violation-id uint) (evidence-hash (string-ascii 64)))
    (match (map-get? trademark-violations { violation-id: violation-id })
        violation-data
        (map-set trademark-violations
            { violation-id: violation-id }
            (merge violation-data { evidence-hash: evidence-hash })
        )
        false
    )
)

(define-private (create-violation-record (brand-id uint) (violation-type (string-ascii 32)) (channel-type uint) (description (string-ascii 512)) (severity uint))
    (let (
        (violation-id (var-get next-violation-id))
    )
        (map-set trademark-violations
            { violation-id: violation-id }
            {
                brand-id: brand-id,
                infringer: "system-detected",
                violation-type: violation-type,
                channel-type: channel-type,
                channel-url: "",
                severity: severity,
                detection-date: block-height,
                description: description,
                evidence-hash: "",
                status: "detected",
                reporter: tx-sender
            }
        )
        (var-set next-violation-id (+ violation-id u1))
        (var-set total-detected-violations (+ (var-get total-detected-violations) u1))
        violation-id
    )
)

;; Administrative functions
(define-public (authorize-monitoring-agent (agent principal) (channels (list 10 uint)))
    (begin
        (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
        
        (map-set monitoring-agents
            { agent: agent }
            {
                authorized: true,
                monitoring-channels: channels,
                detection-count: u0,
                accuracy-rate: u0,
                last-active: u0
            }
        )
        
        (ok true)
    )
)

(define-public (deactivate-brand (brand-id uint))
    (begin
        (asserts! (or (is-contract-owner) (is-brand-owner brand-id)) ERR-UNAUTHORIZED)
        
        (match (map-get? registered-brands { brand-id: brand-id })
            brand-data
            (begin
                (map-set registered-brands
                    { brand-id: brand-id }
                    (merge brand-data { active: false })
                )
                (ok true)
            )
            ERR-BRAND-NOT-FOUND
        )
    )
)

;; Read-only functions
(define-read-only (get-brand (brand-id uint))
    (map-get? registered-brands { brand-id: brand-id })
)

(define-read-only (get-violation (violation-id uint))
    (map-get? trademark-violations { violation-id: violation-id })
)

(define-read-only (get-infringer-profile (infringer-id (string-ascii 256)))
    (map-get? infringer-profiles { infringer-id: infringer-id })
)

(define-read-only (get-evidence (evidence-id uint))
    (map-get? evidence-collection { evidence-id: evidence-id })
)

(define-read-only (get-channel-statistics (channel-type uint))
    (map-get? channel-statistics { channel-type: channel-type })
)

(define-read-only (get-system-statistics)
    {
        total-brands: (var-get total-registered-brands),
        total-violations: (var-get total-detected-violations),
        accuracy-rate: (var-get system-accuracy-rate),
        next-brand-id: (var-get next-brand-id),
        next-violation-id: (var-get next-violation-id)
    }
)


;; title: infringement-detection-monitor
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

