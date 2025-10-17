;; Due Diligence Coordinator Smart Contract
;; Coordinate M&A due diligence processes and document review, manage data room access, 
;; track review progress, ensure confidentiality, and streamline transaction workflows

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-input (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-insufficient-funds (err u104))
(define-constant err-deal-inactive (err u105))
(define-constant err-document-locked (err u106))
(define-constant max-deals u1000)
(define-constant max-documents-per-deal u10000)
(define-constant max-stakeholders-per-deal u50)
(define-constant deal-setup-fee u10000000) ;; 10 STX in microSTX
(define-constant document-upload-fee u100000) ;; 0.1 STX per document

;; Data Variables
(define-data-var deal-counter uint u0)
(define-data-var document-counter uint u0)
(define-data-var review-counter uint u0)
(define-data-var total-deals-active uint u0)
(define-data-var total-documents-managed uint u0)

;; Data Maps
(define-map deals uint {
    deal-name: (string-ascii 100),
    acquirer: principal,
    target: principal,
    deal-coordinator: principal,
    transaction-value: uint,
    deal-stage: (string-ascii 20),
    confidentiality-level: uint,
    stakeholders: (list 50 principal),
    documents-count: uint,
    reviews-completed: uint,
    reviews-pending: uint,
    deal-timeline: uint,
    created-at: uint,
    updated-at: uint,
    active: bool
})

(define-map documents uint {
    deal-id: uint,
    document-name: (string-ascii 200),
    document-hash: (string-ascii 64),
    document-category: (string-ascii 50),
    uploaded-by: principal,
    confidentiality-level: uint,
    version: uint,
    file-size: uint,
    review-status: (string-ascii 20),
    reviewers-assigned: (list 20 principal),
    reviews-completed: uint,
    upload-timestamp: uint,
    last-modified: uint,
    locked: bool
})

(define-map document-reviews uint {
    document-id: uint,
    reviewer: principal,
    review-status: (string-ascii 20),
    review-notes: (string-ascii 500),
    risk-rating: uint,
    completion-time: uint,
    review-timestamp: uint,
    approved: bool
})

(define-map data-room-access uint {
    deal-id: uint,
    user: principal,
    access-level: (string-ascii 20),
    permissions: (list 10 (string-ascii 30)),
    granted-by: principal,
    granted-at: uint,
    expires-at: uint,
    active: bool
})

(define-map stakeholder-profiles principal {
    organization-name: (string-ascii 100),
    role: (string-ascii 50),
    contact-info: (string-ascii 200),
    security-clearance: uint,
    deals-participated: (list 20 uint),
    documents-reviewed: uint,
    average-review-time: uint,
    reputation-score: uint,
    registered-at: uint
})

(define-map deal-coordinators principal bool)
(define-map authorized-reviewers principal bool)

;; Private Functions
(define-private (calculate-deal-progress (completed uint) (total uint))
    (if (> total u0)
        (/ (* completed u100) total)
        u0
    )
)

(define-private (calculate-review-priority (confidentiality uint) (deal-value uint) (timeline uint))
    (let ((base-priority (* confidentiality u10))
          (value-factor (/ deal-value u1000000))
          (time-factor (if (< timeline u30) u20 u10)))
        (+ (+ base-priority value-factor) time-factor)
    )
)

(define-private (validate-confidentiality-level (level uint))
    (and (>= level u1) (<= level u5))
)

(define-private (is-deal-coordinator (user principal))
    (or (is-eq user contract-owner)
        (default-to false (map-get? deal-coordinators user))
    )
)

(define-private (is-authorized-reviewer (user principal))
    (or (is-eq user contract-owner)
        (default-to false (map-get? authorized-reviewers user))
    )
)

(define-private (has-deal-access (user principal) (deal-id uint))
    (let ((deal-opt (map-get? deals deal-id)))
        (match deal-opt
            deal
            (or (is-eq user (get acquirer deal))
                (is-eq user (get target deal))
                (is-eq user (get deal-coordinator deal))
                (is-some (index-of (get stakeholders deal) user))
            )
            false
        )
    )
)

;; Public Functions
(define-public (register-stakeholder 
    (organization-name (string-ascii 100))
    (role (string-ascii 50))
    (contact-info (string-ascii 200))
    (security-clearance uint)
)
    (begin
        (asserts! (> (len organization-name) u0) err-invalid-input)
        (asserts! (> (len role) u0) err-invalid-input)
        (asserts! (validate-confidentiality-level security-clearance) err-invalid-input)
        
        (map-set stakeholder-profiles tx-sender {
            organization-name: organization-name,
            role: role,
            contact-info: contact-info,
            security-clearance: security-clearance,
            deals-participated: (list),
            documents-reviewed: u0,
            average-review-time: u0,
            reputation-score: u100,
            registered-at: block-height
        })
        (ok true)
    )
)

(define-public (create-deal 
    (deal-name (string-ascii 100))
    (acquirer principal)
    (target principal)
    (transaction-value uint)
    (deal-timeline uint)
    (confidentiality-level uint)
)
    (let ((deal-id (+ (var-get deal-counter) u1)))
        (asserts! (is-deal-coordinator tx-sender) err-unauthorized)
        (asserts! (> (len deal-name) u0) err-invalid-input)
        (asserts! (not (is-eq acquirer target)) err-invalid-input)
        (asserts! (> transaction-value u0) err-invalid-input)
        (asserts! (validate-confidentiality-level confidentiality-level) err-invalid-input)
        (asserts! (< deal-id max-deals) err-invalid-input)
        (asserts! (>= (stx-get-balance tx-sender) deal-setup-fee) err-insufficient-funds)
        
        ;; Transfer deal setup fee
        (try! (stx-transfer? deal-setup-fee tx-sender contract-owner))
        
        (map-set deals deal-id {
            deal-name: deal-name,
            acquirer: acquirer,
            target: target,
            deal-coordinator: tx-sender,
            transaction-value: transaction-value,
            deal-stage: "initiated",
            confidentiality-level: confidentiality-level,
            stakeholders: (list),
            documents-count: u0,
            reviews-completed: u0,
            reviews-pending: u0,
            deal-timeline: deal-timeline,
            created-at: block-height,
            updated-at: block-height,
            active: true
        })
        
        (var-set deal-counter deal-id)
        (var-set total-deals-active (+ (var-get total-deals-active) u1))
        (ok deal-id)
    )
)

(define-public (add-stakeholder-to-deal (deal-id uint) (stakeholder principal))
    (let ((deal-opt (map-get? deals deal-id)))
        (match deal-opt
            deal
            (let ((current-stakeholders (get stakeholders deal)))
                (asserts! (has-deal-access tx-sender deal-id) err-unauthorized)
                (asserts! (get active deal) err-deal-inactive)
                (asserts! (< (len current-stakeholders) u50) err-invalid-input)
                (asserts! (is-none (index-of current-stakeholders stakeholder)) err-invalid-input)
                
                (map-set deals deal-id
                    (merge deal {
                        stakeholders: (unwrap! (as-max-len? (append current-stakeholders stakeholder) u50) err-invalid-input),
                        updated-at: block-height
                    })
                )
                (ok true)
            )
            err-not-found
        )
    )
)

(define-public (upload-document 
    (deal-id uint)
    (document-name (string-ascii 200))
    (document-hash (string-ascii 64))
    (document-category (string-ascii 50))
    (confidentiality-level uint)
    (file-size uint)
)
    (let ((document-id (+ (var-get document-counter) u1))
          (deal-opt (map-get? deals deal-id))
    )
        (match deal-opt
            deal
            (begin
                (asserts! (has-deal-access tx-sender deal-id) err-unauthorized)
                (asserts! (get active deal) err-deal-inactive)
                (asserts! (> (len document-name) u0) err-invalid-input)
                (asserts! (> (len document-hash) u0) err-invalid-input)
                (asserts! (validate-confidentiality-level confidentiality-level) err-invalid-input)
                (asserts! (< document-id max-documents-per-deal) err-invalid-input)
                (asserts! (>= (stx-get-balance tx-sender) document-upload-fee) err-insufficient-funds)
                
                ;; Transfer document upload fee
                (try! (stx-transfer? document-upload-fee tx-sender contract-owner))
                
                (map-set documents document-id {
                    deal-id: deal-id,
                    document-name: document-name,
                    document-hash: document-hash,
                    document-category: document-category,
                    uploaded-by: tx-sender,
                    confidentiality-level: confidentiality-level,
                    version: u1,
                    file-size: file-size,
                    review-status: "pending",
                    reviewers-assigned: (list),
                    reviews-completed: u0,
                    upload-timestamp: block-height,
                    last-modified: block-height,
                    locked: false
                })
                
                ;; Update deal documents count
                (map-set deals deal-id
                    (merge deal {
                        documents-count: (+ (get documents-count deal) u1),
                        reviews-pending: (+ (get reviews-pending deal) u1),
                        updated-at: block-height
                    })
                )
                
                (var-set document-counter document-id)
                (var-set total-documents-managed (+ (var-get total-documents-managed) u1))
                (ok document-id)
            )
            err-not-found
        )
    )
)

(define-public (assign-document-reviewer (document-id uint) (reviewer principal))
    (let ((document-opt (map-get? documents document-id)))
        (match document-opt
            document
            (let ((current-reviewers (get reviewers-assigned document))
                  (deal-opt (map-get? deals (get deal-id document)))
            )
                (match deal-opt
                    deal
                    (begin
                        (asserts! (has-deal-access tx-sender (get deal-id document)) err-unauthorized)
                        (asserts! (is-authorized-reviewer reviewer) err-unauthorized)
                        (asserts! (not (get locked document)) err-document-locked)
                        (asserts! (< (len current-reviewers) u20) err-invalid-input)
                        (asserts! (is-none (index-of current-reviewers reviewer)) err-invalid-input)
                        
                        (map-set documents document-id
                            (merge document {
                                reviewers-assigned: (unwrap! (as-max-len? (append current-reviewers reviewer) u20) err-invalid-input),
                                last-modified: block-height
                            })
                        )
                        (ok true)
                    )
                    err-not-found
                )
            )
            err-not-found
        )
    )
)

(define-public (submit-document-review 
    (document-id uint)
    (review-notes (string-ascii 500))
    (risk-rating uint)
    (approved bool)
)
    (let ((document-opt (map-get? documents document-id))
          (review-id (+ (var-get review-counter) u1))
    )
        (match document-opt
            document
            (let ((assigned-reviewers (get reviewers-assigned document)))
                (asserts! (is-some (index-of assigned-reviewers tx-sender)) err-unauthorized)
                (asserts! (<= risk-rating u10) err-invalid-input)
                
                (map-set document-reviews review-id {
                    document-id: document-id,
                    reviewer: tx-sender,
                    review-status: (if approved "approved" "rejected"),
                    review-notes: review-notes,
                    risk-rating: risk-rating,
                    completion-time: (- block-height (get upload-timestamp document)),
                    review-timestamp: block-height,
                    approved: approved
                })
                
                ;; Update document review status
                (map-set documents document-id
                    (merge document {
                        reviews-completed: (+ (get reviews-completed document) u1),
                        review-status: (if approved "approved" "under-review"),
                        last-modified: block-height
                    })
                )
                
                ;; Update deal statistics
                (let ((deal-opt (map-get? deals (get deal-id document))))
                    (match deal-opt
                        deal
                        (map-set deals (get deal-id document)
                            (merge deal {
                                reviews-completed: (+ (get reviews-completed deal) u1),
                                reviews-pending: (- (get reviews-pending deal) u1),
                                updated-at: block-height
                            })
                        )
                        true
                    )
                )
                
                (var-set review-counter review-id)
                (ok review-id)
            )
            err-not-found
        )
    )
)

(define-public (update-deal-stage (deal-id uint) (new-stage (string-ascii 20)))
    (let ((deal-opt (map-get? deals deal-id)))
        (match deal-opt
            deal
            (begin
                (asserts! (is-eq tx-sender (get deal-coordinator deal)) err-unauthorized)
                (asserts! (get active deal) err-deal-inactive)
                
                (map-set deals deal-id
                    (merge deal {
                        deal-stage: new-stage,
                        updated-at: block-height
                    })
                )
                (ok true)
            )
            err-not-found
        )
    )
)

(define-public (authorize-deal-coordinator (coordinator principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set deal-coordinators coordinator true)
        (ok true)
    )
)

(define-public (authorize-reviewer (reviewer principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set authorized-reviewers reviewer true)
        (ok true)
    )
)

;; Read-only Functions
(define-read-only (get-deal (deal-id uint))
    (map-get? deals deal-id)
)

(define-read-only (get-document (document-id uint))
    (map-get? documents document-id)
)

(define-read-only (get-document-review (review-id uint))
    (map-get? document-reviews review-id)
)

(define-read-only (get-stakeholder-profile (stakeholder principal))
    (map-get? stakeholder-profiles stakeholder)
)

(define-read-only (get-data-room-access (access-id uint))
    (map-get? data-room-access access-id)
)

(define-read-only (get-platform-stats)
    {
        total-deals: (var-get deal-counter),
        active-deals: (var-get total-deals-active),
        total-documents: (var-get document-counter),
        total-reviews: (var-get review-counter),
        documents-managed: (var-get total-documents-managed)
    }
)

(define-read-only (get-deal-progress (deal-id uint))
    (let ((deal-opt (map-get? deals deal-id)))
        (match deal-opt
            deal
            (some (calculate-deal-progress 
                (get reviews-completed deal)
                (+ (get reviews-completed deal) (get reviews-pending deal))
            ))
            none
        )
    )
)

(define-read-only (is-coordinator-authorized (coordinator principal))
    (is-deal-coordinator coordinator)
)

(define-read-only (is-reviewer-authorized (reviewer principal))
    (is-authorized-reviewer reviewer)
)

;; Initialize contract
(begin
    (map-set deal-coordinators contract-owner true)
    (map-set authorized-reviewers contract-owner true)
)


;; title: due-diligence-coordinator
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

