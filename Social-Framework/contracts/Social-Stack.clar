;; SocialNet - Decentralized Social Network Protocol
;; A comprehensive Web3 social networking platform enabling users to create profiles,
;; build social connections through following relationships, share content with multimedia support,
;; engage through likes and reposts, and participate in threaded conversations.
;; Built on Stacks blockchain for censorship resistance and user ownership of data.

;; ERROR CONSTANTS
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-RESOURCE-NOT-FOUND (err u101))  
(define-constant ERR-RESOURCE-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-INPUT-DATA (err u103))
(define-constant ERR-INSUFFICIENT-BALANCE (err u104))
(define-constant ERR-SELF-INTERACTION-FORBIDDEN (err u105))
(define-constant ERR-CONTENT-TOO-LONG (err u106))
(define-constant ERR-USERNAME-INVALID (err u107))

;; VALIDATION CONSTANTS  
(define-constant maximum-username-characters u32)
(define-constant maximum-biography-characters u280)
(define-constant maximum-post-content-characters u560)
(define-constant maximum-url-characters u256)
(define-constant minimum-content-length u1)

;; PLATFORM CONSTANTS
(define-constant contract-deployer tx-sender)
(define-constant initial-user-identifier u1)
(define-constant initial-post-identifier u1)
(define-constant default-platform-fee-microStx u1000)

;; STATE VARIABLES
(define-data-var current-user-counter uint initial-user-identifier)
(define-data-var current-post-counter uint initial-post-identifier)
(define-data-var platform-transaction-fee uint default-platform-fee-microStx)

;; USER DATA STRUCTURES
;; Primary user profile storage
(define-map registered-user-profiles 
    { user-identifier: uint }
    {
        wallet-address: principal,
        display-name: (string-ascii 32),
        user-biography: (string-utf8 280),
        profile-image-url: (optional (string-ascii 256)),
        total-followers: uint,
        total-following: uint,
        total-posts-created: uint,
        account-creation-block: uint,
        verification-status: bool
    }
)

;; Username uniqueness mapping
(define-map username-registry (string-ascii 32) uint)

;; Principal to user ID lookup
(define-map wallet-to-user-mapping principal uint)

;; SOCIAL RELATIONSHIP STRUCTURES
;; Social connections between users
(define-map social-following-relationships
    { follower-user-id: uint, followed-user-id: uint }
    { relationship-established-at: uint }
)

;; CONTENT DATA STRUCTURES
;; Post content and metadata
(define-map published-content-posts
    { content-post-id: uint }
    {
        content-author-id: uint,
        post-text-content: (string-utf8 560),
        attached-media-url: (optional (string-ascii 256)),
        engagement-likes-count: uint,
        engagement-reposts-count: uint,
        engagement-replies-count: uint,
        content-creation-block: uint,
        parent-post-reference: (optional uint)
    }
)

;; User engagement with posts - likes
(define-map user-post-likes
    { liked-post-id: uint, liking-user-id: uint }
    { like-timestamp: uint }
)

;; User engagement with posts - reposts
(define-map user-post-reposts
    { reposted-post-id: uint, reposting-user-id: uint }
    { repost-timestamp: uint }
)

;; INPUT VALIDATION HELPERS
(define-private (validate-username-format (username-input (string-ascii 32)))
    (and 
        (> (len username-input) u0)
        (<= (len username-input) maximum-username-characters)
    )
)

(define-private (validate-post-content (content-input (string-utf8 560)))
    (and 
        (>= (len content-input) minimum-content-length)
        (<= (len content-input) maximum-post-content-characters)
    )
)

(define-private (validate-biography-length (bio-input (string-utf8 280)))
    (<= (len bio-input) maximum-biography-characters)
)

(define-private (validate-url-format (url-input (optional (string-ascii 256))))
    (match url-input
        some-url (and (> (len some-url) u0) (<= (len some-url) maximum-url-characters))
        true
    )
)

(define-private (validate-user-id-exists (user-id uint))
    (is-some (map-get? registered-user-profiles { user-identifier: user-id }))
)

(define-private (validate-post-id-exists (post-id uint))
    (is-some (map-get? published-content-posts { content-post-id: post-id }))
)

(define-private (validate-positive-uint (value uint))
    (>= value u0)
)

;; USER STATISTICS MANAGEMENT
(define-private (increment-user-statistics (target-user-id uint) (statistic-type (string-ascii 20)))
    (let ((current-user-data (unwrap! (map-get? registered-user-profiles { user-identifier: target-user-id }) ERR-RESOURCE-NOT-FOUND)))
        (if (is-eq statistic-type "followers")
            (map-set registered-user-profiles 
                { user-identifier: target-user-id }
                (merge current-user-data { total-followers: (+ (get total-followers current-user-data) u1) })
            )
            (if (is-eq statistic-type "following")
                (map-set registered-user-profiles 
                    { user-identifier: target-user-id }
                    (merge current-user-data { total-following: (+ (get total-following current-user-data) u1) })
                )
                (if (is-eq statistic-type "posts")
                    (map-set registered-user-profiles 
                        { user-identifier: target-user-id }
                        (merge current-user-data { total-posts-created: (+ (get total-posts-created current-user-data) u1) })
                    )
                    false
                )
            )
        )
        (ok true)
    )
)

(define-private (decrement-user-statistics (target-user-id uint) (statistic-type (string-ascii 20)))
    (let ((current-user-data (unwrap! (map-get? registered-user-profiles { user-identifier: target-user-id }) ERR-RESOURCE-NOT-FOUND)))
        (if (is-eq statistic-type "followers")
            (map-set registered-user-profiles 
                { user-identifier: target-user-id }
                (merge current-user-data { 
                    total-followers: (if (> (get total-followers current-user-data) u0) 
                                       (- (get total-followers current-user-data) u1) 
                                       u0) 
                })
            )
            (if (is-eq statistic-type "following")
                (map-set registered-user-profiles 
                    { user-identifier: target-user-id }
                    (merge current-user-data { 
                        total-following: (if (> (get total-following current-user-data) u0) 
                                           (- (get total-following current-user-data) u1) 
                                           u0) 
                    })
                )
                false
            )
        )
        (ok true)
    )
)

;; POST ENGAGEMENT HELPERS
(define-private (update-post-engagement-count (target-post-id uint) (engagement-type (string-ascii 20)) (increment bool))
    (let ((current-post-data (unwrap! (map-get? published-content-posts { content-post-id: target-post-id }) ERR-RESOURCE-NOT-FOUND)))
        (if (is-eq engagement-type "likes")
            (map-set published-content-posts 
                { content-post-id: target-post-id }
                (merge current-post-data { 
                    engagement-likes-count: (if increment 
                                              (+ (get engagement-likes-count current-post-data) u1)
                                              (if (> (get engagement-likes-count current-post-data) u0) 
                                                (- (get engagement-likes-count current-post-data) u1) 
                                                u0))
                })
            )
            (if (is-eq engagement-type "reposts")
                (map-set published-content-posts 
                    { content-post-id: target-post-id }
                    (merge current-post-data { 
                        engagement-reposts-count: (if increment 
                                                    (+ (get engagement-reposts-count current-post-data) u1)
                                                    (if (> (get engagement-reposts-count current-post-data) u0) 
                                                      (- (get engagement-reposts-count current-post-data) u1) 
                                                      u0))
                    })
                )
                (if (is-eq engagement-type "replies")
                    (map-set published-content-posts 
                        { content-post-id: target-post-id }
                        (merge current-post-data { 
                            engagement-replies-count: (+ (get engagement-replies-count current-post-data) u1)
                        })
                    )
                    false
                )
            )
        )
        (ok true)
    )
)

;; CORE USER MANAGEMENT FUNCTIONS
;; Register new user account with profile information
(define-public (register-new-user-account 
    (desired-username (string-ascii 32)) 
    (user-bio (string-utf8 280)) 
    (profile-avatar-url (optional (string-ascii 256))))
    (let 
        (
            (new-user-id (var-get current-user-counter))
            (registering-principal tx-sender)
            (sanitized-avatar-url profile-avatar-url)
        )
        ;; Input validation checks
        (asserts! (validate-username-format desired-username) ERR-USERNAME-INVALID)
        (asserts! (validate-biography-length user-bio) ERR-CONTENT-TOO-LONG)
        (asserts! (validate-url-format profile-avatar-url) ERR-INVALID-INPUT-DATA)
        
        ;; Prevent duplicate registrations
        (asserts! (is-none (map-get? wallet-to-user-mapping registering-principal)) ERR-RESOURCE-ALREADY-EXISTS)
        (asserts! (is-none (map-get? username-registry desired-username)) ERR-RESOURCE-ALREADY-EXISTS)
        
        ;; Create new user profile record
        (map-set registered-user-profiles 
            { user-identifier: new-user-id }
            {
                wallet-address: registering-principal,
                display-name: desired-username,
                user-biography: user-bio,
                profile-image-url: sanitized-avatar-url,
                total-followers: u0,
                total-following: u0,
                total-posts-created: u0,
                account-creation-block: stacks-block-height,
                verification-status: false
            }
        )
        
        ;; Establish lookup mappings
        (map-set username-registry desired-username new-user-id)
        (map-set wallet-to-user-mapping registering-principal new-user-id)
        
        ;; Update counter for next registration
        (var-set current-user-counter (+ new-user-id u1))
        
        (ok new-user-id)
    )
)

;; Modify existing user profile information
(define-public (modify-user-profile-data 
    (updated-bio (string-utf8 280)) 
    (updated-avatar-url (optional (string-ascii 256))))
    (let 
        (
            (modifying-principal tx-sender)
            (user-id (unwrap! (map-get? wallet-to-user-mapping modifying-principal) ERR-RESOURCE-NOT-FOUND))
            (existing-user-data (unwrap! (map-get? registered-user-profiles { user-identifier: user-id }) ERR-RESOURCE-NOT-FOUND))
            (sanitized-avatar-url updated-avatar-url)
        )
        ;; Validate updated information
        (asserts! (validate-biography-length updated-bio) ERR-CONTENT-TOO-LONG)
        (asserts! (validate-url-format updated-avatar-url) ERR-INVALID-INPUT-DATA)
        
        ;; Apply profile updates
        (map-set registered-user-profiles 
            { user-identifier: user-id }
            (merge existing-user-data { 
                user-biography: updated-bio, 
                profile-image-url: sanitized-avatar-url 
            })
        )
        
        (ok true)
    )
)

;; SOCIAL CONNECTION FUNCTIONS
;; Establish following relationship with another user
(define-public (establish-following-relationship (target-user-to-follow uint))
    (let 
        (
            (following-principal tx-sender)
            (follower-user-id (unwrap! (map-get? wallet-to-user-mapping following-principal) ERR-RESOURCE-NOT-FOUND))
            (validated-target-id target-user-to-follow)
        )
        ;; Validate input parameters
        (asserts! (validate-positive-uint validated-target-id) ERR-INVALID-INPUT-DATA)
        (asserts! (validate-user-id-exists validated-target-id) ERR-RESOURCE-NOT-FOUND)
        
        ;; Prevent self-following
        (asserts! (not (is-eq follower-user-id validated-target-id)) ERR-SELF-INTERACTION-FORBIDDEN)
        
        ;; Check for existing relationship
        (asserts! (is-none (map-get? social-following-relationships { 
            follower-user-id: follower-user-id, 
            followed-user-id: validated-target-id 
        })) ERR-RESOURCE-ALREADY-EXISTS)
        
        ;; Create following relationship
        (map-set social-following-relationships 
            { follower-user-id: follower-user-id, followed-user-id: validated-target-id }
            { relationship-established-at: stacks-block-height }
        )
        
        ;; Update user statistics
        (try! (increment-user-statistics follower-user-id "following"))
        (try! (increment-user-statistics validated-target-id "followers"))
        
        (ok true)
    )
)

;; Remove following relationship with another user
(define-public (remove-following-relationship (target-user-to-unfollow uint))
    (let 
        (
            (unfollowing-principal tx-sender)
            (follower-user-id (unwrap! (map-get? wallet-to-user-mapping unfollowing-principal) ERR-RESOURCE-NOT-FOUND))
            (validated-target-id target-user-to-unfollow)
        )
        ;; Validate target user ID
        (asserts! (validate-positive-uint validated-target-id) ERR-INVALID-INPUT-DATA)
        (asserts! (validate-user-id-exists validated-target-id) ERR-RESOURCE-NOT-FOUND)
        
        ;; Verify relationship exists
        (asserts! (is-some (map-get? social-following-relationships { 
            follower-user-id: follower-user-id, 
            followed-user-id: validated-target-id 
        })) ERR-RESOURCE-NOT-FOUND)
        
        ;; Remove following relationship
        (map-delete social-following-relationships { 
            follower-user-id: follower-user-id, 
            followed-user-id: validated-target-id 
        })
        
        ;; Update user statistics
        (try! (decrement-user-statistics follower-user-id "following"))
        (try! (decrement-user-statistics validated-target-id "followers"))
        
        (ok true)
    )
)

;; CONTENT CREATION FUNCTIONS
;; Publish new content post to the network
(define-public (publish-content-post 
    (post-content (string-utf8 560)) 
    (media-attachment-url (optional (string-ascii 256))) 
    (reply-to-post-id (optional uint)))
    (let 
        (
            (publishing-principal tx-sender)
            (author-user-id (unwrap! (map-get? wallet-to-user-mapping publishing-principal) ERR-RESOURCE-NOT-FOUND))
            (new-post-id (var-get current-post-counter))
            (sanitized-media-url media-attachment-url)
        )
        ;; Validate post content
        (asserts! (validate-post-content post-content) ERR-INVALID-INPUT-DATA)
        (asserts! (validate-url-format media-attachment-url) ERR-INVALID-INPUT-DATA)
        
        ;; Validate reply-to-post-id if provided - do this before using it
        (match reply-to-post-id
            some-reply-id (begin
                (asserts! (validate-positive-uint some-reply-id) ERR-INVALID-INPUT-DATA)
                (asserts! (validate-post-id-exists some-reply-id) ERR-RESOURCE-NOT-FOUND)
            )
            true
        )
        
        ;; Create new post record - now we can safely use reply-to-post-id
        (map-set published-content-posts 
            { content-post-id: new-post-id }
            {
                content-author-id: author-user-id,
                post-text-content: post-content,
                attached-media-url: sanitized-media-url,
                engagement-likes-count: u0,
                engagement-reposts-count: u0,
                engagement-replies-count: u0,
                content-creation-block: stacks-block-height,
                parent-post-reference: reply-to-post-id
            }
        )
        
        ;; Update author's post count
        (try! (increment-user-statistics author-user-id "posts"))
        
        ;; Update parent post reply count if applicable
        (match reply-to-post-id
            parent-post-id (try! (update-post-engagement-count parent-post-id "replies" true))
            true
        )
        
        ;; Update counter for next post
        (var-set current-post-counter (+ new-post-id u1))
        
        (ok new-post-id)
    )
)

;; CONTENT ENGAGEMENT FUNCTIONS
;; Add like engagement to specific post
(define-public (add-post-like-engagement (target-post-id uint))
    (let 
        (
            (liking-principal tx-sender)
            (liking-user-id (unwrap! (map-get? wallet-to-user-mapping liking-principal) ERR-RESOURCE-NOT-FOUND))
            (validated-post-id target-post-id)
        )
        ;; Validate post ID
        (asserts! (validate-positive-uint validated-post-id) ERR-INVALID-INPUT-DATA)
        (asserts! (validate-post-id-exists validated-post-id) ERR-RESOURCE-NOT-FOUND)
        
        ;; Check for existing like
        (asserts! (is-none (map-get? user-post-likes { 
            liked-post-id: validated-post-id, 
            liking-user-id: liking-user-id 
        })) ERR-RESOURCE-ALREADY-EXISTS)
        
        ;; Record like engagement
        (map-set user-post-likes 
            { liked-post-id: validated-post-id, liking-user-id: liking-user-id }
            { like-timestamp: stacks-block-height }
        )
        
        ;; Update post engagement statistics
        (try! (update-post-engagement-count validated-post-id "likes" true))
        
        (ok true)
    )
)

;; Remove like engagement from specific post
(define-public (remove-post-like-engagement (target-post-id uint))
    (let 
        (
            (unliking-principal tx-sender)
            (unliking-user-id (unwrap! (map-get? wallet-to-user-mapping unliking-principal) ERR-RESOURCE-NOT-FOUND))
            (validated-post-id target-post-id)
        )
        ;; Validate post ID
        (asserts! (validate-positive-uint validated-post-id) ERR-INVALID-INPUT-DATA)
        (asserts! (validate-post-id-exists validated-post-id) ERR-RESOURCE-NOT-FOUND)
        
        ;; Verify like exists
        (asserts! (is-some (map-get? user-post-likes { 
            liked-post-id: validated-post-id, 
            liking-user-id: unliking-user-id 
        })) ERR-RESOURCE-NOT-FOUND)
        
        ;; Remove like record
        (map-delete user-post-likes { 
            liked-post-id: validated-post-id, 
            liking-user-id: unliking-user-id 
        })
        
        ;; Update post engagement statistics
        (try! (update-post-engagement-count validated-post-id "likes" false))
        
        (ok true)
    )
)

;; Create repost engagement for specific post
(define-public (create-post-repost-engagement (target-post-id uint))
    (let 
        (
            (reposting-principal tx-sender)
            (reposting-user-id (unwrap! (map-get? wallet-to-user-mapping reposting-principal) ERR-RESOURCE-NOT-FOUND))
            (validated-post-id target-post-id)
        )
        ;; Validate post ID
        (asserts! (validate-positive-uint validated-post-id) ERR-INVALID-INPUT-DATA)
        (asserts! (validate-post-id-exists validated-post-id) ERR-RESOURCE-NOT-FOUND)
        
        ;; Check for existing repost
        (asserts! (is-none (map-get? user-post-reposts { 
            reposted-post-id: validated-post-id, 
            reposting-user-id: reposting-user-id 
        })) ERR-RESOURCE-ALREADY-EXISTS)
        
        ;; Record repost engagement
        (map-set user-post-reposts 
            { reposted-post-id: validated-post-id, reposting-user-id: reposting-user-id }
            { repost-timestamp: stacks-block-height }
        )
        
        ;; Update post engagement statistics
        (try! (update-post-engagement-count validated-post-id "reposts" true))
        
        (ok true)
    )
)

;; DATA RETRIEVAL FUNCTIONS
;; Retrieve user profile information by ID
(define-read-only (get-user-profile-by-id (user-id uint))
    (if (validate-positive-uint user-id)
        (map-get? registered-user-profiles { user-identifier: user-id })
        none
    )
)

;; Retrieve user ID from wallet address
(define-read-only (get-user-id-from-wallet (wallet-address principal))
    (map-get? wallet-to-user-mapping wallet-address)
)

;; Retrieve user ID from username
(define-read-only (get-user-id-from-username (username (string-ascii 32)))
    (map-get? username-registry username)
)

;; Check if following relationship exists
(define-read-only (check-following-relationship-exists (follower-id uint) (followed-id uint))
    (if (and (validate-positive-uint follower-id) (validate-positive-uint followed-id))
        (is-some (map-get? social-following-relationships { 
            follower-user-id: follower-id, 
            followed-user-id: followed-id 
        }))
        false
    )
)

;; Retrieve post content and metadata by ID
(define-read-only (get-post-content-by-id (post-id uint))
    (if (validate-positive-uint post-id)
        (map-get? published-content-posts { content-post-id: post-id })
        none
    )
)

;; Check if user has liked specific post
(define-read-only (check-user-post-like-status (post-id uint) (user-id uint))
    (if (and (validate-positive-uint post-id) (validate-positive-uint user-id))
        (is-some (map-get? user-post-likes { 
            liked-post-id: post-id, 
            liking-user-id: user-id 
        }))
        false
    )
)

;; Check if user has reposted specific post
(define-read-only (check-user-post-repost-status (post-id uint) (user-id uint))
    (if (and (validate-positive-uint post-id) (validate-positive-uint user-id))
        (is-some (map-get? user-post-reposts { 
            reposted-post-id: post-id, 
            reposting-user-id: user-id 
        }))
        false
    )
)

;; Retrieve comprehensive platform statistics
(define-read-only (get-comprehensive-platform-statistics)
    {
        registered-users-total: (- (var-get current-user-counter) u1),
        published-posts-total: (- (var-get current-post-counter) u1),
        platform-fee-amount: (var-get platform-transaction-fee)
    }
)

;; ADMINISTRATIVE FUNCTIONS
;; Grant verification status to user (contract deployer only)
(define-public (grant-user-verification-status (target-user-id uint))
    (let (
        (validated-user-id target-user-id)
        (target-user-data (unwrap! (map-get? registered-user-profiles { user-identifier: validated-user-id }) ERR-RESOURCE-NOT-FOUND))
    )
        ;; Validate authorization and input
        (asserts! (is-eq tx-sender contract-deployer) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (validate-positive-uint validated-user-id) ERR-INVALID-INPUT-DATA)
        (asserts! (validate-user-id-exists validated-user-id) ERR-RESOURCE-NOT-FOUND)
        
        (map-set registered-user-profiles 
            { user-identifier: validated-user-id }
            (merge target-user-data { verification-status: true })
        )
        
        (ok true)
    )
)

;; Update platform transaction fee (contract deployer only)
(define-public (update-platform-transaction-fee (new-fee-amount uint))
    (let ((validated-fee-amount new-fee-amount))
        ;; Validate authorization and input
        (asserts! (is-eq tx-sender contract-deployer) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (validate-positive-uint validated-fee-amount) ERR-INVALID-INPUT-DATA)
        
        (var-set platform-transaction-fee validated-fee-amount)
        (ok true)
    )
)