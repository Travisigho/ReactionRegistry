;; title: reaction
;; version: 1.0.0
;; summary: A Like/Reaction Registry for content
;; description: Users can like content by ID (e.g., NFT posts). Each user can only like a content ID once.
;;              Also supports unliking and tracking total likes per content.

;; traits
;;

;; token definitions
;;

;; constants
;;
(define-constant ERR-ALREADY-LIKED (err u100))
(define-constant ERR-NOT-LIKED (err u101))
(define-constant ERR-INVALID-CONTENT-ID (err u102))

;; data vars
;;

;; data maps
;;
;; Map to track if a user has liked a specific content
(define-map likes
    { content-id: uint, user: principal }
    { liked: bool }
)

;; Map to track total like count per content
(define-map like-counts
    { content-id: uint }
    { count: uint }
)

;; public functions
;;

;; Like a content ID
;; @param content-id: The ID of the content to like
;; @returns (ok true) on success, error if already liked
(define-public (like (content-id uint))
    (let
        (
            (user-like { content-id: content-id, user: tx-sender })
            (current-count (default-to u0 (get count (map-get? like-counts { content-id: content-id }))))
        )
        ;; Ensure user hasn't already liked this content
        (asserts! (is-none (map-get? likes user-like)) ERR-ALREADY-LIKED)

        ;; Record the like
        (map-set likes user-like { liked: true })

        ;; Increment like count for this content
        (map-set like-counts { content-id: content-id } { count: (+ current-count u1) })

        (ok true)
    )
)

;; Unlike a content ID
;; @param content-id: The ID of the content to unlike
;; @returns (ok true) on success, error if not previously liked
(define-public (unlike (content-id uint))
    (let
        (
            (user-like { content-id: content-id, user: tx-sender })
            (current-count (default-to u0 (get count (map-get? like-counts { content-id: content-id }))))
        )
        ;; Ensure user has previously liked this content
        (asserts! (is-some (map-get? likes user-like)) ERR-NOT-LIKED)

        ;; Remove the like
        (map-delete likes user-like)

        ;; Decrement like count for this content (ensure it doesn't go below 0)
        (map-set like-counts { content-id: content-id }
            { count: (if (> current-count u0) (- current-count u1) u0) })

        (ok true)
    )
)

;; read only functions
;;

;; Check if a user has liked a specific content
;; @param content-id: The ID of the content
;; @param user: The principal to check
;; @returns true if liked, false otherwise
(define-read-only (has-liked (content-id uint) (user principal))
    (is-some (map-get? likes { content-id: content-id, user: user }))
)

;; Get the total number of likes for a content ID
;; @param content-id: The ID of the content
;; @returns the number of likes
(define-read-only (get-like-count (content-id uint))
    (default-to u0 (get count (map-get? like-counts { content-id: content-id })))
)

;; Check if the transaction sender has liked a specific content
;; @param content-id: The ID of the content
;; @returns true if the sender has liked it, false otherwise
(define-read-only (has-user-liked (content-id uint))
    (has-liked content-id tx-sender)
)

;; private functions
;;

