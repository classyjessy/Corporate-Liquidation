;; Corporate Insolvency Management System
;; A comprehensive smart contract system for managing corporate insolvency proceedings,
;; stakeholder coordination, asset liquidation, and legal process tracking.
;; This contract provides transparent, immutable record-keeping for bankruptcy cases,
;; creditor claims management, and automated workflow coordination.

;; ERROR CONSTANTS - All error codes with descriptive names
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-INSOLVENCY-CASE-NOT-FOUND (err u101))
(define-constant ERR-INVALID-CASE-STATUS (err u102))
(define-constant ERR-STAKEHOLDER-ALREADY-REGISTERED (err u103))
(define-constant ERR-INVALID-MONETARY-AMOUNT (err u104))
(define-constant ERR-DUPLICATE-CASE-REGISTRATION (err u105))
(define-constant ERR-INVALID-STAKEHOLDER-CATEGORY (err u106))
(define-constant ERR-INSUFFICIENT-BALANCE (err u107))
(define-constant ERR-INACTIVE-INSOLVENCY-CASE (err u108))
(define-constant ERR-ASSET-NOT-FOUND (err u109))
(define-constant ERR-PROCEEDING-NOT-FOUND (err u110))
(define-constant ERR-CLAIM-ALREADY-EXISTS (err u111))
(define-constant ERR-CONTRACT-SUSPENDED (err u112))
(define-constant ERR-INVALID-PRINCIPAL (err u113))
(define-constant ERR-INVALID-STRING-INPUT (err u114))
(define-constant ERR-INVALID-PRIORITY-LEVEL (err u115))

;; SYSTEM CONSTANTS - Contract owner and operational parameters
(define-constant contract-administrator tx-sender)
(define-constant minimum-debt-threshold u1000) ;; Minimum debt to file insolvency

;; CASE STATUS ENUMERATION - Bankruptcy case progression states
(define-constant case-status-newly-filed u0)
(define-constant case-status-under-review u1)
(define-constant case-status-proceedings-active u2)
(define-constant case-status-successfully-resolved u3)
(define-constant case-status-case-dismissed u4)
(define-constant case-status-administrative-closure u5)

;; STAKEHOLDER CATEGORY ENUMERATION - Types of parties involved
(define-constant stakeholder-category-corporate-debtor u0)
(define-constant stakeholder-category-secured-creditor u1)
(define-constant stakeholder-category-appointed-trustee u2)
(define-constant stakeholder-category-legal-representative u3)
(define-constant stakeholder-category-judicial-authority u4)
(define-constant stakeholder-category-unsecured-creditor u5)

;; PRIORITY LEVELS - Claim priority classification
(define-constant priority-level-administrative-expenses u1)
(define-constant priority-level-secured-claims u2)
(define-constant priority-level-unsecured-priority u3)
(define-constant priority-level-general-unsecured u4)
(define-constant priority-level-subordinated u5)

;; DATA STRUCTURES - Core business entity mappings
;; Primary insolvency case registry
(define-map corporate-insolvency-cases
  { insolvency-case-identifier: uint }
  {
    debtor-entity: principal,
    total-outstanding-debt: uint,
    total-asset-valuation: uint,
    current-case-status: uint,
    initial-filing-block: uint,
    last-update-block: uint,
    insolvency-case-category: (string-ascii 50),
    detailed-case-description: (string-ascii 500),
    case-administrator: principal
  }
)

;; Stakeholder participation registry
(define-map registered-case-stakeholders
  { insolvency-case-identifier: uint, stakeholder-principal: principal }
  {
    assigned-stakeholder-category: uint,
    registration-block-height: uint,
    stakeholder-status-active: bool,
    contact-information: (string-ascii 200)
  }
)

;; Creditor financial claims registry
(define-map submitted-creditor-claims
  { insolvency-case-identifier: uint, claiming-creditor: principal }
  {
    claimed-debt-amount: uint,
    claim-verification-status: bool,
    assigned-priority-level: uint,
    claim-submission-block: uint,
    supporting-documentation: (string-ascii 300)
  }
)

;; Corporate asset inventory system
(define-map catalogued-asset-inventory
  { insolvency-case-identifier: uint, unique-asset-identifier: uint }
  {
    asset-classification: (string-ascii 100),
    comprehensive-asset-description: (string-ascii 300),
    professional-estimated-value: uint,
    liquidation-completed-status: bool,
    final-liquidation-proceeds: uint,
    asset-custodian: principal
  }
)

;; Legal proceedings scheduler
(define-map scheduled-legal-proceedings
  { insolvency-case-identifier: uint, unique-proceeding-identifier: uint }
  {
    proceeding-type-classification: (string-ascii 100),
    detailed-proceeding-description: (string-ascii 500),
    scheduled-hearing-block: uint,
    proceeding-completion-status: bool,
    responsible-scheduling-party: principal,
    expected-duration-blocks: uint
  }
)

;; SYSTEM STATE VARIABLES - Global contract state management
(define-data-var incremental-case-counter uint u1)
(define-data-var incremental-asset-counter uint u1)
(define-data-var incremental-proceeding-counter uint u1)
(define-data-var system-operational-status bool true)
(define-data-var total-registered-cases uint u0)
(define-data-var total-liquidated-assets uint u0)

;; PRIVATE UTILITY FUNCTIONS - Internal validation and helper functions
(define-private (validate-case-status-transition (proposed-status uint))
  (or (is-eq proposed-status case-status-newly-filed)
      (is-eq proposed-status case-status-under-review)
      (is-eq proposed-status case-status-proceedings-active)
      (is-eq proposed-status case-status-successfully-resolved)
      (is-eq proposed-status case-status-case-dismissed)
      (is-eq proposed-status case-status-administrative-closure))
)

(define-private (validate-stakeholder-category-assignment (category-type uint))
  (or (is-eq category-type stakeholder-category-corporate-debtor)
      (is-eq category-type stakeholder-category-secured-creditor)
      (is-eq category-type stakeholder-category-appointed-trustee)
      (is-eq category-type stakeholder-category-legal-representative)
      (is-eq category-type stakeholder-category-judicial-authority)
      (is-eq category-type stakeholder-category-unsecured-creditor))
)

(define-private (validate-priority-level (priority uint))
  (or (is-eq priority priority-level-administrative-expenses)
      (is-eq priority priority-level-secured-claims)
      (is-eq priority priority-level-unsecured-priority)
      (is-eq priority priority-level-general-unsecured)
      (is-eq priority priority-level-subordinated))
)

(define-private (verify-case-existence (case-identifier uint))
  (is-some (map-get? corporate-insolvency-cases { insolvency-case-identifier: case-identifier }))
)

(define-private (verify-stakeholder-authorization (case-identifier uint) (requesting-principal principal))
  (match (map-get? registered-case-stakeholders 
                   { insolvency-case-identifier: case-identifier, stakeholder-principal: requesting-principal })
    stakeholder-record (get stakeholder-status-active stakeholder-record)
    false
  )
)

(define-private (validate-monetary-amount (amount-to-check uint))
  (> amount-to-check u0)
)

(define-private (check-administrative-privileges (requesting-principal principal))
  (or (is-eq requesting-principal contract-administrator)
      (verify-stakeholder-authorization u0 requesting-principal))
)

(define-private (validate-principal-input (principal-to-check principal))
  (not (is-eq principal-to-check 'SP000000000000000000002Q6VF78))
)

(define-private (validate-string-not-empty (input-string (string-ascii 500)))
  (> (len input-string) u0)
)

(define-private (validate-string-not-empty-50 (input-string (string-ascii 50)))
  (> (len input-string) u0)
)

(define-private (validate-string-not-empty-100 (input-string (string-ascii 100)))
  (> (len input-string) u0)
)

(define-private (validate-string-not-empty-200 (input-string (string-ascii 200)))
  (> (len input-string) u0)
)

(define-private (validate-string-not-empty-300 (input-string (string-ascii 300)))
  (> (len input-string) u0)
)

(define-private (validate-case-identifier (case-id uint))
  (and (> case-id u0) (< case-id (var-get incremental-case-counter)))
)

(define-private (validate-asset-identifier (asset-id uint))
  (and (> asset-id u0) (< asset-id (var-get incremental-asset-counter)))
)

(define-private (validate-proceeding-identifier (proceeding-id uint))
  (and (> proceeding-id u0) (< proceeding-id (var-get incremental-proceeding-counter)))
)

;; READ-ONLY QUERY FUNCTIONS - Public data retrieval interface
(define-read-only (retrieve-insolvency-case-details (case-identifier uint))
  (map-get? corporate-insolvency-cases { insolvency-case-identifier: case-identifier })
)

(define-read-only (retrieve-stakeholder-registration-details (case-identifier uint) (stakeholder-address principal))
  (map-get? registered-case-stakeholders { insolvency-case-identifier: case-identifier, stakeholder-principal: stakeholder-address })
)

(define-read-only (retrieve-creditor-claim-information (case-identifier uint) (creditor-address principal))
  (map-get? submitted-creditor-claims { insolvency-case-identifier: case-identifier, claiming-creditor: creditor-address })
)

(define-read-only (retrieve-asset-inventory-details (case-identifier uint) (asset-identifier uint))
  (map-get? catalogued-asset-inventory { insolvency-case-identifier: case-identifier, unique-asset-identifier: asset-identifier })
)

(define-read-only (retrieve-legal-proceeding-information (case-identifier uint) (proceeding-identifier uint))
  (map-get? scheduled-legal-proceedings { insolvency-case-identifier: case-identifier, unique-proceeding-identifier: proceeding-identifier })
)

(define-read-only (get-next-available-case-identifier)
  (var-get incremental-case-counter)
)

(define-read-only (get-system-operational-status)
  (var-get system-operational-status)
)

(define-read-only (get-total-system-statistics)
  {
    total-cases-registered: (var-get total-registered-cases),
    total-assets-liquidated: (var-get total-liquidated-assets),
    next-case-id: (var-get incremental-case-counter),
    system-active: (var-get system-operational-status)
  }
)

(define-read-only (verify-stakeholder-participation (case-identifier uint) (stakeholder-address principal))
  (verify-stakeholder-authorization case-identifier stakeholder-address)
)

;; CORE BUSINESS LOGIC FUNCTIONS - Primary contract functionality
(define-public (initiate-corporate-insolvency-case 
  (debtor-corporation principal)
  (total-debt-amount uint)
  (total-asset-amount uint)
  (case-type-description (string-ascii 50))
  (comprehensive-description (string-ascii 500)))
  (let ((new-case-identifier (var-get incremental-case-counter)))
    (asserts! (var-get system-operational-status) ERR-CONTRACT-SUSPENDED)
    (asserts! (validate-principal-input debtor-corporation) ERR-INVALID-PRINCIPAL)
    (asserts! (>= total-debt-amount minimum-debt-threshold) ERR-INVALID-MONETARY-AMOUNT)
    (asserts! (validate-monetary-amount total-asset-amount) ERR-INVALID-MONETARY-AMOUNT)
    (asserts! (validate-string-not-empty-50 case-type-description) ERR-INVALID-STRING-INPUT)
    (asserts! (validate-string-not-empty comprehensive-description) ERR-INVALID-STRING-INPUT)
    (asserts! (not (verify-case-existence new-case-identifier)) ERR-DUPLICATE-CASE-REGISTRATION)
    
    ;; Register the new insolvency case
    (map-set corporate-insolvency-cases
      { insolvency-case-identifier: new-case-identifier }
      {
        debtor-entity: debtor-corporation,
        total-outstanding-debt: total-debt-amount,
        total-asset-valuation: total-asset-amount,
        current-case-status: case-status-newly-filed,
        initial-filing-block: stacks-block-height,
        last-update-block: stacks-block-height,
        insolvency-case-category: case-type-description,
        detailed-case-description: comprehensive-description,
        case-administrator: tx-sender
      }
    )
    
    ;; Automatically register the debtor as primary stakeholder
    (map-set registered-case-stakeholders
      { insolvency-case-identifier: new-case-identifier, stakeholder-principal: debtor-corporation }
      {
        assigned-stakeholder-category: stakeholder-category-corporate-debtor,
        registration-block-height: stacks-block-height,
        stakeholder-status-active: true,
        contact-information: ""
      }
    )
    
    ;; Update system counters
    (var-set incremental-case-counter (+ new-case-identifier u1))
    (var-set total-registered-cases (+ (var-get total-registered-cases) u1))
    (ok new-case-identifier)
  )
)

(define-public (register-case-stakeholder-participation
  (case-identifier uint)
  (stakeholder-address principal)
  (stakeholder-category uint)
  (contact-details (string-ascii 200)))
  (begin
    (asserts! (var-get system-operational-status) ERR-CONTRACT-SUSPENDED)
    (asserts! (validate-case-identifier case-identifier) ERR-INSOLVENCY-CASE-NOT-FOUND)
    (asserts! (verify-case-existence case-identifier) ERR-INSOLVENCY-CASE-NOT-FOUND)
    (asserts! (validate-principal-input stakeholder-address) ERR-INVALID-PRINCIPAL)
    (asserts! (validate-stakeholder-category-assignment stakeholder-category) ERR-INVALID-STAKEHOLDER-CATEGORY)
    ;; Add validation for contact-details to fix the warning
    (asserts! (validate-string-not-empty-200 contact-details) ERR-INVALID-STRING-INPUT)
    (asserts! (is-none (map-get? registered-case-stakeholders 
                                 { insolvency-case-identifier: case-identifier, stakeholder-principal: stakeholder-address })) 
              ERR-STAKEHOLDER-ALREADY-REGISTERED)
    
    (map-set registered-case-stakeholders
      { insolvency-case-identifier: case-identifier, stakeholder-principal: stakeholder-address }
      {
        assigned-stakeholder-category: stakeholder-category,
        registration-block-height: stacks-block-height,
        stakeholder-status-active: true,
        contact-information: contact-details
      }
    )
    (ok true)
  )
)

(define-public (update-insolvency-case-status (case-identifier uint) (updated-status uint))
  (let ((existing-case-data (unwrap! (map-get? corporate-insolvency-cases { insolvency-case-identifier: case-identifier }) 
                                     ERR-INSOLVENCY-CASE-NOT-FOUND)))
    (asserts! (var-get system-operational-status) ERR-CONTRACT-SUSPENDED)
    (asserts! (validate-case-identifier case-identifier) ERR-INSOLVENCY-CASE-NOT-FOUND)
    (asserts! (or (is-eq tx-sender contract-administrator)
                  (is-eq tx-sender (get case-administrator existing-case-data))
                  (verify-stakeholder-authorization case-identifier tx-sender)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-case-status-transition updated-status) ERR-INVALID-CASE-STATUS)
    
    (map-set corporate-insolvency-cases
      { insolvency-case-identifier: case-identifier }
      (merge existing-case-data { 
        current-case-status: updated-status, 
        last-update-block: stacks-block-height 
      })
    )
    (ok true)
  )
)

(define-public (submit-creditor-financial-claim
  (case-identifier uint)
  (claimed-amount uint)
  (priority-classification uint)
  (documentation-reference (string-ascii 300)))
  (begin
    (asserts! (var-get system-operational-status) ERR-CONTRACT-SUSPENDED)
    (asserts! (validate-case-identifier case-identifier) ERR-INSOLVENCY-CASE-NOT-FOUND)
    (asserts! (verify-case-existence case-identifier) ERR-INSOLVENCY-CASE-NOT-FOUND)
    (asserts! (validate-monetary-amount claimed-amount) ERR-INVALID-MONETARY-AMOUNT)
    (asserts! (validate-priority-level priority-classification) ERR-INVALID-PRIORITY-LEVEL)
    (asserts! (validate-string-not-empty-300 documentation-reference) ERR-INVALID-STRING-INPUT)
    (asserts! (is-none (map-get? submitted-creditor-claims 
                                 { insolvency-case-identifier: case-identifier, claiming-creditor: tx-sender }))
              ERR-CLAIM-ALREADY-EXISTS)
    
    ;; Auto-register as creditor stakeholder if not already registered
    (if (is-none (map-get? registered-case-stakeholders 
                           { insolvency-case-identifier: case-identifier, stakeholder-principal: tx-sender }))
        (map-set registered-case-stakeholders
          { insolvency-case-identifier: case-identifier, stakeholder-principal: tx-sender }
          {
            assigned-stakeholder-category: stakeholder-category-unsecured-creditor,
            registration-block-height: stacks-block-height,
            stakeholder-status-active: true,
            contact-information: ""
          }
        )
        true
    )
    
    ;; Register the creditor claim
    (map-set submitted-creditor-claims
      { insolvency-case-identifier: case-identifier, claiming-creditor: tx-sender }
      {
        claimed-debt-amount: claimed-amount,
        claim-verification-status: false,
        assigned-priority-level: priority-classification,
        claim-submission-block: stacks-block-height,
        supporting-documentation: documentation-reference
      }
    )
    (ok true)
  )
)

(define-public (verify-submitted-creditor-claim (case-identifier uint) (creditor-address principal))
  (let ((existing-claim-data (unwrap! (map-get? submitted-creditor-claims 
                                                { insolvency-case-identifier: case-identifier, claiming-creditor: creditor-address }) 
                                      ERR-INSOLVENCY-CASE-NOT-FOUND)))
    (asserts! (var-get system-operational-status) ERR-CONTRACT-SUSPENDED)
    (asserts! (validate-case-identifier case-identifier) ERR-INSOLVENCY-CASE-NOT-FOUND)
    (asserts! (validate-principal-input creditor-address) ERR-INVALID-PRINCIPAL)
    (asserts! (or (is-eq tx-sender contract-administrator)
                  (verify-stakeholder-authorization case-identifier tx-sender)) ERR-UNAUTHORIZED-ACCESS)
    
    (map-set submitted-creditor-claims
      { insolvency-case-identifier: case-identifier, claiming-creditor: creditor-address }
      (merge existing-claim-data { claim-verification-status: true })
    )
    (ok true)
  )
)

(define-public (catalog-corporate-asset
  (case-identifier uint)
  (asset-type-classification (string-ascii 100))
  (detailed-asset-description (string-ascii 300))
  (professional-valuation uint))
  (let ((new-asset-identifier (var-get incremental-asset-counter)))
    (asserts! (var-get system-operational-status) ERR-CONTRACT-SUSPENDED)
    (asserts! (validate-case-identifier case-identifier) ERR-INSOLVENCY-CASE-NOT-FOUND)
    (asserts! (verify-case-existence case-identifier) ERR-INSOLVENCY-CASE-NOT-FOUND)
    (asserts! (verify-stakeholder-authorization case-identifier tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-string-not-empty-100 asset-type-classification) ERR-INVALID-STRING-INPUT)
    (asserts! (validate-string-not-empty-300 detailed-asset-description) ERR-INVALID-STRING-INPUT)
    (asserts! (validate-monetary-amount professional-valuation) ERR-INVALID-MONETARY-AMOUNT)
    
    (map-set catalogued-asset-inventory
      { insolvency-case-identifier: case-identifier, unique-asset-identifier: new-asset-identifier }
      {
        asset-classification: asset-type-classification,
        comprehensive-asset-description: detailed-asset-description,
        professional-estimated-value: professional-valuation,
        liquidation-completed-status: false,
        final-liquidation-proceeds: u0,
        asset-custodian: tx-sender
      }
    )
    
    (var-set incremental-asset-counter (+ new-asset-identifier u1))
    (ok new-asset-identifier)
  )
)

(define-public (execute-asset-liquidation
  (case-identifier uint)
  (asset-identifier uint)
  (final-sale-proceeds uint))
  (let ((existing-asset-data (unwrap! (map-get? catalogued-asset-inventory 
                                                { insolvency-case-identifier: case-identifier, unique-asset-identifier: asset-identifier })
                                      ERR-ASSET-NOT-FOUND)))
    (asserts! (var-get system-operational-status) ERR-CONTRACT-SUSPENDED)
    (asserts! (validate-case-identifier case-identifier) ERR-INSOLVENCY-CASE-NOT-FOUND)
    (asserts! (validate-asset-identifier asset-identifier) ERR-ASSET-NOT-FOUND)
    (asserts! (verify-stakeholder-authorization case-identifier tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (not (get liquidation-completed-status existing-asset-data)) ERR-INVALID-CASE-STATUS)
    (asserts! (validate-monetary-amount final-sale-proceeds) ERR-INVALID-MONETARY-AMOUNT)
    
    (map-set catalogued-asset-inventory
      { insolvency-case-identifier: case-identifier, unique-asset-identifier: asset-identifier }
      (merge existing-asset-data { 
        liquidation-completed-status: true, 
        final-liquidation-proceeds: final-sale-proceeds 
      })
    )
    
    (var-set total-liquidated-assets (+ (var-get total-liquidated-assets) u1))
    (ok true)
  )
)

(define-public (schedule-legal-proceeding
  (case-identifier uint)
  (proceeding-classification (string-ascii 100))
  (comprehensive-description (string-ascii 500))
  (scheduled-block-height uint)
  (estimated-duration uint))
  (let ((new-proceeding-identifier (var-get incremental-proceeding-counter)))
    (asserts! (var-get system-operational-status) ERR-CONTRACT-SUSPENDED)
    (asserts! (validate-case-identifier case-identifier) ERR-INSOLVENCY-CASE-NOT-FOUND)
    (asserts! (verify-case-existence case-identifier) ERR-INSOLVENCY-CASE-NOT-FOUND)
    (asserts! (verify-stakeholder-authorization case-identifier tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-string-not-empty-100 proceeding-classification) ERR-INVALID-STRING-INPUT)
    (asserts! (validate-string-not-empty comprehensive-description) ERR-INVALID-STRING-INPUT)
    (asserts! (> scheduled-block-height stacks-block-height) ERR-INVALID-MONETARY-AMOUNT)
    (asserts! (> estimated-duration u0) ERR-INVALID-MONETARY-AMOUNT)
    
    (map-set scheduled-legal-proceedings
      { insolvency-case-identifier: case-identifier, unique-proceeding-identifier: new-proceeding-identifier }
      {
        proceeding-type-classification: proceeding-classification,
        detailed-proceeding-description: comprehensive-description,
        scheduled-hearing-block: scheduled-block-height,
        proceeding-completion-status: false,
        responsible-scheduling-party: tx-sender,
        expected-duration-blocks: estimated-duration
      }
    )
    
    (var-set incremental-proceeding-counter (+ new-proceeding-identifier u1))
    (ok new-proceeding-identifier)
  )
)

(define-public (finalize-legal-proceeding (case-identifier uint) (proceeding-identifier uint))
  (let ((existing-proceeding-data (unwrap! (map-get? scheduled-legal-proceedings 
                                                     { insolvency-case-identifier: case-identifier, unique-proceeding-identifier: proceeding-identifier })
                                           ERR-PROCEEDING-NOT-FOUND)))
    (asserts! (var-get system-operational-status) ERR-CONTRACT-SUSPENDED)
    (asserts! (validate-case-identifier case-identifier) ERR-INSOLVENCY-CASE-NOT-FOUND)
    (asserts! (validate-proceeding-identifier proceeding-identifier) ERR-PROCEEDING-NOT-FOUND)
    (asserts! (or (is-eq tx-sender (get responsible-scheduling-party existing-proceeding-data))
                  (is-eq tx-sender contract-administrator)
                  (verify-stakeholder-authorization case-identifier tx-sender)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (not (get proceeding-completion-status existing-proceeding-data)) ERR-INVALID-CASE-STATUS)
    
    (map-set scheduled-legal-proceedings
      { insolvency-case-identifier: case-identifier, unique-proceeding-identifier: proceeding-identifier }
      (merge existing-proceeding-data { proceeding-completion-status: true })
    )
    (ok true)
  )
)

;; ADMINISTRATIVE CONTROL FUNCTIONS - System management and emergency controls
(define-public (toggle-system-operational-status)
  (begin
    (asserts! (is-eq tx-sender contract-administrator) ERR-UNAUTHORIZED-ACCESS)
    (var-set system-operational-status (not (var-get system-operational-status)))
    (ok (var-get system-operational-status))
  )
)

(define-public (deactivate-stakeholder-participation (case-identifier uint) (stakeholder-address principal))
  (let ((existing-stakeholder-data (unwrap! (map-get? registered-case-stakeholders 
                                                     { insolvency-case-identifier: case-identifier, stakeholder-principal: stakeholder-address })
                                            ERR-INSOLVENCY-CASE-NOT-FOUND)))
    (asserts! (is-eq tx-sender contract-administrator) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-case-identifier case-identifier) ERR-INSOLVENCY-CASE-NOT-FOUND)
    (asserts! (validate-principal-input stakeholder-address) ERR-INVALID-PRINCIPAL)
    
    (map-set registered-case-stakeholders
      { insolvency-case-identifier: case-identifier, stakeholder-principal: stakeholder-address }
      (merge existing-stakeholder-data { stakeholder-status-active: false })
    )
    (ok true)
  )
)

(define-public (transfer-case-administration (case-identifier uint) (new-administrator principal))
  (let ((existing-case-data (unwrap! (map-get? corporate-insolvency-cases { insolvency-case-identifier: case-identifier })
                                     ERR-INSOLVENCY-CASE-NOT-FOUND)))
    (asserts! (validate-case-identifier case-identifier) ERR-INSOLVENCY-CASE-NOT-FOUND)
    (asserts! (validate-principal-input new-administrator) ERR-INVALID-PRINCIPAL)
    (asserts! (or (is-eq tx-sender contract-administrator)
                  (is-eq tx-sender (get case-administrator existing-case-data))) ERR-UNAUTHORIZED-ACCESS)
    
    (map-set corporate-insolvency-cases
      { insolvency-case-identifier: case-identifier }
      (merge existing-case-data { 
        case-administrator: new-administrator,
        last-update-block: stacks-block-height
      })
    )
    (ok true)
  )
)