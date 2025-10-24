;; HIPAA Data Distributor Contract
;; Privacy-preserving clinical data exchange with consent management and compliance tracking

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-DATASET-NOT-FOUND (err u101))
(define-constant ERR-CONSENT-NOT-FOUND (err u102))
(define-constant ERR-ACCESS-DENIED (err u103))
(define-constant ERR-INVALID-AMOUNT (err u104))
(define-constant ERR-ALREADY-EXISTS (err u105))
(define-constant ERR-COMPLIANCE-VIOLATION (err u106))
(define-constant ERR-CONSENT-REVOKED (err u107))

;; Data Types
(define-constant DATA-TYPE-GENOMIC u1)
(define-constant DATA-TYPE-IMAGING u2)
(define-constant DATA-TYPE-LAB-RESULTS u3)
(define-constant DATA-TYPE-CLINICAL-NOTES u4)
(define-constant DATA-TYPE-PRESCRIPTIONS u5)

;; Access Levels
(define-constant ACCESS-READ u1)
(define-constant ACCESS-ANALYZE u2)
(define-constant ACCESS-DOWNLOAD u3)

;; Data Variables
(define-data-var dataset-nonce uint u0)
(define-data-var consent-nonce uint u0)
(define-data-var access-nonce uint u0)
(define-data-var total-datasets uint u0)
(define-data-var total-compensation uint u0)

;; Data Maps
(define-map clinical-datasets
    uint
    {
        provider: principal,
        data-type: uint,
        patient-count: uint,
        anonymization-level: uint,
        description: (string-utf8 300),
        compensation-per-access: uint,
        is-available: bool,
        created-block: uint,
        access-count: uint,
        total-earned: uint,
        data-hash: (buff 32)
    }
)

(define-map patient-consents
    uint
    {
        patient-id: (buff 32),
        provider: principal,
        allowed-data-types: (list 10 uint),
        allowed-researchers: (list 20 principal),
        consent-granted: bool,
        expiry-block: uint,
        created-block: uint,
        last-updated: uint
    }
)

(define-map research-access
    uint
    {
        dataset-id: uint,
        researcher: principal,
        research-purpose: (string-utf8 200),
        access-level: uint,
        approved: bool,
        access-granted-block: uint,
        expiry-block: uint,
        usage-count: uint,
        compensation-paid: uint
    }
)

(define-map provider-datasets
    principal
    (list 100 uint)
)

(define-map researcher-accesses
    principal
    (list 50 uint)
)

(define-map compliance-records
    uint
    {
        access-id: uint,
        compliance-check-block: uint,
        violations: uint,
        is-compliant: bool,
        auditor: principal
    }
)

(define-map verified-researchers
    principal
    {
        institution: (string-ascii 100),
        credentials: (string-ascii 100),
        is-verified: bool,
        verification-block: uint
    }
)

;; Private Functions
(define-private (is-dataset-owner (dataset-id uint) (user principal))
    (match (map-get? clinical-datasets dataset-id)
        dataset (is-eq (get provider dataset) user)
        false
    )
)

(define-private (has-valid-consent (patient-hash (buff 32)) (data-type uint))
    ;; Simplified consent check
    true
)

;; Read-only Functions
(define-read-only (get-dataset (dataset-id uint))
    (ok (map-get? clinical-datasets dataset-id))
)

(define-read-only (get-consent (consent-id uint))
    (ok (map-get? patient-consents consent-id))
)

(define-read-only (get-access (access-id uint))
    (ok (map-get? research-access access-id))
)

(define-read-only (get-provider-datasets (provider principal))
    (ok (default-to (list) (map-get? provider-datasets provider)))
)

(define-read-only (get-researcher-accesses (researcher principal))
    (ok (default-to (list) (map-get? researcher-accesses researcher)))
)

(define-read-only (is-researcher-verified (researcher principal))
    (ok (match (map-get? verified-researchers researcher)
        record (get is-verified record)
        false
    ))
)

(define-read-only (get-contract-stats)
    (ok {
        total-datasets: (var-get total-datasets),
        total-compensation: (var-get total-compensation),
        next-dataset-id: (var-get dataset-nonce)
    })
)

;; Public Functions
(define-public (register-dataset
    (data-type uint)
    (patient-count uint)
    (anonymization-level uint)
    (description (string-utf8 300))
    (compensation-per-access uint)
    (data-hash (buff 32))
)
    (let
        ((dataset-id (var-get dataset-nonce)))
        (asserts! (> patient-count u0) ERR-INVALID-AMOUNT)
        (asserts! (<= anonymization-level u100) ERR-INVALID-AMOUNT)
        
        (map-set clinical-datasets dataset-id {
            provider: tx-sender,
            data-type: data-type,
            patient-count: patient-count,
            anonymization-level: anonymization-level,
            description: description,
            compensation-per-access: compensation-per-access,
            is-available: true,
            created-block: stacks-block-height,
            access-count: u0,
            total-earned: u0,
            data-hash: data-hash
        })
        
        (map-set provider-datasets tx-sender
            (unwrap-panic (as-max-len?
                (append (default-to (list) (map-get? provider-datasets tx-sender)) dataset-id)
                u100
            ))
        )
        
        (var-set dataset-nonce (+ dataset-id u1))
        (var-set total-datasets (+ (var-get total-datasets) u1))
        
        (ok dataset-id)
    )
)

(define-public (grant-patient-consent
    (patient-id (buff 32))
    (allowed-data-types (list 10 uint))
    (allowed-researchers (list 20 principal))
    (duration-blocks uint)
)
    (let
        ((consent-id (var-get consent-nonce)))
        
        (map-set patient-consents consent-id {
            patient-id: patient-id,
            provider: tx-sender,
            allowed-data-types: allowed-data-types,
            allowed-researchers: allowed-researchers,
            consent-granted: true,
            expiry-block: (+ stacks-block-height duration-blocks),
            created-block: stacks-block-height,
            last-updated: stacks-block-height
        })
        
        (var-set consent-nonce (+ consent-id u1))
        (ok consent-id)
    )
)

(define-public (request-data-access
    (dataset-id uint)
    (research-purpose (string-utf8 200))
    (access-level uint)
    (duration-blocks uint)
)
    (let
        (
            (dataset (unwrap! (map-get? clinical-datasets dataset-id) ERR-DATASET-NOT-FOUND))
            (access-id (var-get access-nonce))
            (verified (default-to 
                {institution: "", credentials: "", is-verified: false, verification-block: u0}
                (map-get? verified-researchers tx-sender)
            ))
        )
        (asserts! (get is-available dataset) ERR-ACCESS-DENIED)
        (asserts! (get is-verified verified) ERR-NOT-AUTHORIZED)
        
        (map-set research-access access-id {
            dataset-id: dataset-id,
            researcher: tx-sender,
            research-purpose: research-purpose,
            access-level: access-level,
            approved: false,
            access-granted-block: u0,
            expiry-block: (+ stacks-block-height duration-blocks),
            usage-count: u0,
            compensation-paid: u0
        })
        
        (map-set researcher-accesses tx-sender
            (unwrap-panic (as-max-len?
                (append (default-to (list) (map-get? researcher-accesses tx-sender)) access-id)
                u50
            ))
        )
        
        (var-set access-nonce (+ access-id u1))
        (ok access-id)
    )
)

(define-public (approve-access (access-id uint))
    (let
        (
            (access (unwrap! (map-get? research-access access-id) ERR-ACCESS-DENIED))
            (dataset (unwrap! (map-get? clinical-datasets (get dataset-id access)) ERR-DATASET-NOT-FOUND))
        )
        (asserts! (is-dataset-owner (get dataset-id access) tx-sender) ERR-NOT-AUTHORIZED)
        
        (map-set research-access access-id (merge access {
            approved: true,
            access-granted-block: stacks-block-height
        }))
        
        (map-set clinical-datasets (get dataset-id access) (merge dataset {
            access-count: (+ (get access-count dataset) u1)
        }))
        
        (ok true)
    )
)

(define-public (record-data-usage (access-id uint))
    (let
        (
            (access (unwrap! (map-get? research-access access-id) ERR-ACCESS-DENIED))
            (dataset (unwrap! (map-get? clinical-datasets (get dataset-id access)) ERR-DATASET-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (get researcher access)) ERR-NOT-AUTHORIZED)
        (asserts! (get approved access) ERR-ACCESS-DENIED)
        (asserts! (< stacks-block-height (get expiry-block access)) ERR-ACCESS-DENIED)
        
        (map-set research-access access-id (merge access {
            usage-count: (+ (get usage-count access) u1),
            compensation-paid: (+ (get compensation-paid access) (get compensation-per-access dataset))
        }))
        
        (map-set clinical-datasets (get dataset-id access) (merge dataset {
            total-earned: (+ (get total-earned dataset) (get compensation-per-access dataset))
        }))
        
        (var-set total-compensation (+ (var-get total-compensation) (get compensation-per-access dataset)))
        
        (ok true)
    )
)

(define-public (revoke-consent (consent-id uint))
    (let
        ((consent (unwrap! (map-get? patient-consents consent-id) ERR-CONSENT-NOT-FOUND)))
        (asserts! (is-eq tx-sender (get provider consent)) ERR-NOT-AUTHORIZED)
        
        (map-set patient-consents consent-id (merge consent {
            consent-granted: false,
            last-updated: stacks-block-height
        }))
        
        (ok true)
    )
)

(define-public (verify-researcher
    (researcher principal)
    (institution (string-ascii 100))
    (credentials (string-ascii 100))
)
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        
        (map-set verified-researchers researcher {
            institution: institution,
            credentials: credentials,
            is-verified: true,
            verification-block: stacks-block-height
        })
        
        (ok true)
    )
)

(define-public (record-compliance-check
    (access-id uint)
    (violations uint)
    (is-compliant bool)
)
    (let
        ((access (unwrap! (map-get? research-access access-id) ERR-ACCESS-DENIED)))
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        
        (map-insert compliance-records (var-get access-nonce) {
            access-id: access-id,
            compliance-check-block: stacks-block-height,
            violations: violations,
            is-compliant: is-compliant,
            auditor: tx-sender
        })
        
        (ok true)
    )
)

(define-public (deactivate-dataset (dataset-id uint))
    (let
        ((dataset (unwrap! (map-get? clinical-datasets dataset-id) ERR-DATASET-NOT-FOUND)))
        (asserts! (is-dataset-owner dataset-id tx-sender) ERR-NOT-AUTHORIZED)
        
        (map-set clinical-datasets dataset-id (merge dataset {
            is-available: false
        }))
        
        (ok true)
    )
)
