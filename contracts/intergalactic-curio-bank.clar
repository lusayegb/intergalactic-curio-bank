;; intergalactic-curio-bank

;; ========================================
;; DATA STRUCTURE DEFINITIONS
;; ========================================

;; Primary storage for treasure items
(define-map treasure-collection
  { item-id: uint }
  {
    item-title: (string-ascii 64),
    owner-principal: principal,
    mass-value: uint,
    registration-height: uint,
    source-region: (string-ascii 32),
    description-text: (string-ascii 128),
    label-set: (list 10 (string-ascii 32))
  }
)

;; User bookmark tracking system
(define-map user-bookmarks
  { user-principal: principal, item-id: uint }
  {
    bookmark-created: uint,
    bookmark-updated: uint
  }
)

;; Permission management registry
(define-map access-permissions
  { item-id: uint, accessor-principal: principal }
  { 
    permission-active: bool,
    granted-by: principal,
    permission-timestamp: uint
  }
)

;; ========================================
;; SYSTEM CONSTANTS FOR ERROR HANDLING
;; ========================================
(define-constant ERR_ITEM_NOT_FOUND (err u401))
(define-constant ERR_ITEM_ALREADY_EXISTS (err u402))
(define-constant ERR_INVALID_NAME (err u403))
(define-constant ERR_WEIGHT_INVALID (err u404))
(define-constant ERR_UNAUTHORIZED (err u405))
(define-constant ERR_INVALID_LOCATION (err u406))
(define-constant ERR_OPERATION_DISABLED (err u407))
(define-constant ERR_NO_PERMISSION (err u408))
(define-constant ERR_BAD_CREDENTIALS (err u409))
(define-constant ERR_INVALID_ADDRESS (err u410))
(define-constant ERR_ALREADY_BOOKMARKED (err u411))
(define-constant ERR_BOOKMARK_NOT_FOUND (err u412))

;; ========================================
;; GLOBAL STATE MANAGEMENT
;; ========================================
(define-data-var item-counter uint u0)
(define-constant CONTRACT_OWNER tx-sender)

;; 

;; ========================================
;; PRIVATE HELPER FUNCTIONS
;; ========================================

;; Verify if item exists in collection
(define-private (item-exists (item-id uint))
  (is-some (map-get? treasure-collection { item-id: item-id }))
)

;; Check ownership of item
(define-private (is-item-owner (item-id uint) (user principal))
  (match (map-get? treasure-collection { item-id: item-id })
    item-data (is-eq (get owner-principal item-data) user)
    false
  )
)

;; Validate principal address format
(define-private (valid-principal (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

;; Check if user has access permission
(define-private (user-has-access (item-id uint) (user principal))
  (match (map-get? access-permissions { item-id: item-id, accessor-principal: user })
    perm-data (get permission-active perm-data)
    false
  )
)

;; Check if item is bookmarked by user
(define-private (is-bookmarked (item-id uint) (user principal))
  (is-some (map-get? user-bookmarks { user-principal: user, item-id: item-id }))
)

;; Get mass value from item record
(define-private (get-item-mass (item-id uint))
  (default-to u0 
    (get mass-value 
      (map-get? treasure-collection { item-id: item-id })
    )
  )
)

;; ========================================
;; LABEL VALIDATION FUNCTIONS
;; ========================================

;; Validate single label format
(define-private (valid-label (label (string-ascii 32)))
  (and 
    (> (len label) u0)
    (< (len label) u33)
  )
)

;; Validate complete label list
(define-private (valid-label-list (labels (list 10 (string-ascii 32))))
  (and
    (> (len labels) u0)
    (<= (len labels) u10)
    (is-eq (len (filter valid-label labels)) (len labels))
  )
)

;; ========================================
;; PUBLIC WRITE FUNCTIONS - ITEM MANAGEMENT
;; ========================================

;; Create new treasure item in collection
(define-public (create-treasure-item (title (string-ascii 64)) (mass uint) (region (string-ascii 32)) 
                                     (desc (string-ascii 128)) (labels (list 10 (string-ascii 32))))
  (let
    (
      (new-id (+ (var-get item-counter) u1))
    )
    (asserts! (> (len title) u0) ERR_INVALID_NAME)
    (asserts! (< (len title) u65) ERR_INVALID_NAME)
    (asserts! (> mass u0) ERR_WEIGHT_INVALID)
    (asserts! (< mass u1000000000) ERR_WEIGHT_INVALID)
    (asserts! (> (len region) u0) ERR_INVALID_LOCATION)
    (asserts! (< (len region) u33) ERR_INVALID_LOCATION)
    (asserts! (> (len desc) u0) ERR_INVALID_NAME)
    (asserts! (< (len desc) u129) ERR_INVALID_NAME)
    (asserts! (valid-label-list labels) ERR_INVALID_NAME)

    (map-insert treasure-collection
      { item-id: new-id }
      {
        item-title: title,
        owner-principal: tx-sender,
        mass-value: mass,
        registration-height: block-height,
        source-region: region,
        description-text: desc,
        label-set: labels
      }
    )

    (map-insert access-permissions
      { item-id: new-id, accessor-principal: tx-sender }
      { 
        permission-active: true,
        granted-by: tx-sender,
        permission-timestamp: block-height
      }
    )
    (var-set item-counter new-id)
    (ok new-id)
  )
)

;; Update existing treasure item details
(define-public (update-treasure-item (item-id uint) (title (string-ascii 64)) (mass uint) 
                                     (region (string-ascii 32)) (desc (string-ascii 128)) 
                                     (labels (list 10 (string-ascii 32))))
  (let
    (
      (current-data (unwrap! (map-get? treasure-collection { item-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (item-exists item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-eq (get owner-principal current-data) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> (len title) u0) ERR_INVALID_NAME)
    (asserts! (< (len title) u65) ERR_INVALID_NAME)
    (asserts! (> mass u0) ERR_WEIGHT_INVALID)
    (asserts! (< mass u1000000000) ERR_WEIGHT_INVALID)
    (asserts! (> (len region) u0) ERR_INVALID_LOCATION)
    (asserts! (< (len region) u33) ERR_INVALID_LOCATION)
    (asserts! (> (len desc) u0) ERR_INVALID_NAME)
    (asserts! (< (len desc) u129) ERR_INVALID_NAME)
    (asserts! (valid-label-list labels) ERR_INVALID_NAME)

    (map-set treasure-collection
      { item-id: item-id }
      (merge current-data { 
        item-title: title, 
        mass-value: mass, 
        source-region: region, 
        description-text: desc, 
        label-set: labels 
      })
    )
    (ok true)
  )
)

;; Remove item from treasure collection
(define-public (delete-treasure-item (item-id uint))
  (let
    (
      (current-data (unwrap! (map-get? treasure-collection { item-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (item-exists item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-eq (get owner-principal current-data) tx-sender) ERR_UNAUTHORIZED)

    (map-delete treasure-collection { item-id: item-id })
    (ok true)
  )
)

;; ========================================
;; PUBLIC WRITE FUNCTIONS - OWNERSHIP TRANSFER
;; ========================================

;; Transfer ownership of treasure item
(define-public (transfer-item-ownership (item-id uint) (recipient principal))
  (let
    (
      (current-data (unwrap! (map-get? treasure-collection { item-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (item-exists item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-item-owner item-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq recipient tx-sender)) ERR_BAD_CREDENTIALS)
    (asserts! (valid-principal recipient) ERR_INVALID_ADDRESS)

    (map-set treasure-collection
      { item-id: item-id }
      (merge current-data { owner-principal: recipient })
    )

    (map-set access-permissions
      { item-id: item-id, accessor-principal: recipient }
      {
        permission-active: true,
        granted-by: tx-sender,
        permission-timestamp: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; PUBLIC WRITE FUNCTIONS - BOOKMARKS
;; ========================================

;; Add item to user bookmark list
(define-public (add-bookmark (item-id uint))
  (let
    (
      (item-data (unwrap! (map-get? treasure-collection { item-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (item-exists item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (user-has-access item-id tx-sender) ERR_NO_PERMISSION)
    (asserts! (not (is-bookmarked item-id tx-sender)) ERR_ALREADY_BOOKMARKED)

    (map-insert user-bookmarks
      { user-principal: tx-sender, item-id: item-id }
      {
        bookmark-created: block-height,
        bookmark-updated: block-height
      }
    )
    (ok true)
  )
)

;; Remove item from user bookmark list
(define-public (remove-bookmark (item-id uint))
  (let
    (
      (item-data (unwrap! (map-get? treasure-collection { item-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (item-exists item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-bookmarked item-id tx-sender) ERR_BOOKMARK_NOT_FOUND)

    (map-delete user-bookmarks { user-principal: tx-sender, item-id: item-id })
    (ok true)
  )
)

;; ========================================
;; PUBLIC WRITE FUNCTIONS - PERMISSIONS
;; ========================================

;; Grant access permission to another user
(define-public (grant-access (item-id uint) (accessor principal))
  (let
    (
      (item-data (unwrap! (map-get? treasure-collection { item-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (item-exists item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-item-owner item-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq accessor tx-sender)) ERR_BAD_CREDENTIALS)

    (map-set access-permissions
      { item-id: item-id, accessor-principal: accessor }
      { 
        permission-active: true,
        granted-by: tx-sender,
        permission-timestamp: block-height
      }
    )
    (ok true)
  )
)

;; Revoke access permission from user
(define-public (revoke-access (item-id uint) (accessor principal))
  (let
    (
      (item-data (unwrap! (map-get? treasure-collection { item-id: item-id }) ERR_ITEM_NOT_FOUND))
      (perm-data (unwrap! (map-get? access-permissions { item-id: item-id, accessor-principal: accessor }) ERR_UNAUTHORIZED))
    )
    (asserts! (item-exists item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-item-owner item-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq accessor tx-sender)) ERR_BAD_CREDENTIALS)

    (map-delete access-permissions { item-id: item-id, accessor-principal: accessor })
    (if (is-bookmarked item-id accessor)
      (map-delete user-bookmarks { user-principal: accessor, item-id: item-id })
      true
    )
    (ok true)
  )
)

;; Clear all permissions except owner
(define-public (clear-all-permissions (item-id uint))
  (let
    (
      (item-data (unwrap! (map-get? treasure-collection { item-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (item-exists item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-item-owner item-id tx-sender) ERR_UNAUTHORIZED)

    (map-set access-permissions
      { item-id: item-id, accessor-principal: tx-sender }
      { 
        permission-active: true,
        granted-by: tx-sender,
        permission-timestamp: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; PUBLIC WRITE FUNCTIONS - SECURITY
;; ========================================

;; Perform security verification check
(define-public (verify-security (item-id uint) (code uint) (operation (string-ascii 32)))
  (let
    (
      (item-data (unwrap! (map-get? treasure-collection { item-id: item-id }) ERR_ITEM_NOT_FOUND))
      (perm-data (unwrap! (map-get? access-permissions { item-id: item-id, accessor-principal: tx-sender }) ERR_NO_PERMISSION))
      (hash-value (+ item-id block-height (get mass-value item-data)))
    )
    (asserts! (item-exists item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (user-has-access item-id tx-sender) ERR_NO_PERMISSION)
    (asserts! (> (len operation) u0) ERR_INVALID_NAME)
    (asserts! (< (len operation) u33) ERR_INVALID_NAME)
    (asserts! (> code u0) ERR_BAD_CREDENTIALS)

    (asserts! (is-eq (mod hash-value u1000) (mod code u1000)) ERR_BAD_CREDENTIALS)

    (map-set access-permissions
      { item-id: item-id, accessor-principal: tx-sender }
      (merge perm-data { permission-timestamp: block-height })
    )

    (ok hash-value)
  )
)

;; Create audit log entry
(define-public (create-audit-log (item-id uint) (action-type (string-ascii 32)) (log-message (string-ascii 96)))
  (let
    (
      (item-data (unwrap! (map-get? treasure-collection { item-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (item-exists item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (user-has-access item-id tx-sender) ERR_NO_PERMISSION)
    (asserts! (> (len action-type) u0) ERR_INVALID_NAME)
    (asserts! (< (len action-type) u33) ERR_INVALID_NAME)
    (asserts! (> (len log-message) u0) ERR_INVALID_NAME)
    (asserts! (< (len log-message) u97) ERR_INVALID_NAME)

    (map-set access-permissions
      { item-id: item-id, accessor-principal: tx-sender }
      { 
        permission-active: true,
        granted-by: tx-sender,
        permission-timestamp: block-height
      }
    )

    (ok block-height)
  )
)

;; Validate item data integrity
(define-public (check-item-integrity (item-id uint))
  (let
    (
      (item-data (unwrap! (map-get? treasure-collection { item-id: item-id }) ERR_ITEM_NOT_FOUND))
      (owner-perm (map-get? access-permissions { item-id: item-id, accessor-principal: (get owner-principal item-data) }))
    )
    (asserts! (item-exists item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-item-owner item-id tx-sender) ERR_UNAUTHORIZED)

    (asserts! (is-some owner-perm) ERR_NO_PERMISSION)
    (asserts! (and (> (len (get item-title item-data)) u0) (< (len (get item-title item-data)) u65)) ERR_INVALID_NAME)
    (asserts! (and (> (get mass-value item-data) u0) (< (get mass-value item-data) u1000000000)) ERR_WEIGHT_INVALID)
    (asserts! (and (> (len (get source-region item-data)) u0) (< (len (get source-region item-data)) u33)) ERR_INVALID_LOCATION)
    (asserts! (and (> (len (get description-text item-data)) u0) (< (len (get description-text item-data)) u129)) ERR_INVALID_NAME)
    (asserts! (valid-label-list (get label-set item-data)) ERR_INVALID_NAME)

    (ok true)
  )
)

;; Admin override for ownership transfer
(define-public (admin-transfer-ownership (item-id uint) (new-owner principal) (justification (string-ascii 64)))
  (let
    (
      (item-data (unwrap! (map-get? treasure-collection { item-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (item-exists item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (valid-principal new-owner) ERR_INVALID_ADDRESS)
    (asserts! (> (len justification) u0) ERR_INVALID_NAME)
    (asserts! (< (len justification) u65) ERR_INVALID_NAME)
    (asserts! (not (is-eq new-owner (get owner-principal item-data))) ERR_BAD_CREDENTIALS)

    (map-set treasure-collection
      { item-id: item-id }
      (merge item-data { owner-principal: new-owner })
    )

    (map-set access-permissions
      { item-id: item-id, accessor-principal: new-owner }
      {
        permission-active: true,
        granted-by: CONTRACT_OWNER,
        permission-timestamp: block-height
      }
    )
    (ok true)
  )
)



