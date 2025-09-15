;; Public Transit Accessibility Smart Contract
;; Manages disability accommodations, route planning, real-time updates, and service disruptions

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Data maps
(define-map Routes
  { route-id: uint }
  {
    name: (string-ascii 100),
    accessibility-features: (list 10 (string-ascii 50)),
    wheelchair-accessible: bool,
    audio-announcements: bool,
    braille-signs: bool,
    low-floor-access: bool,
    priority-seating: uint,
    created-at: uint,
    updated-at: uint
  }
)

(define-map Stops
  { stop-id: uint }
  {
    name: (string-ascii 100),
    location: (string-ascii 200),
    wheelchair-accessible: bool,
    tactile-paving: bool,
    audio-signals: bool,
    shelter-available: bool,
    lighting-adequate: bool,
    routes: (list 20 uint),
    created-at: uint
  }
)

(define-map ServiceUpdates
  { update-id: uint }
  {
    route-id: uint,
    message: (string-ascii 500),
    severity: (string-ascii 20),
    affects-accessibility: bool,
    start-time: uint,
    end-time: (optional uint),
    created-by: principal,
    created-at: uint
  }
)

(define-map UserPreferences
  { user: principal }
  {
    requires-wheelchair: bool,
    requires-audio: bool,
    requires-braille: bool,
    mobility-aid: (optional (string-ascii 50)),
    preferred-routes: (list 10 uint),
    notification-enabled: bool,
    created-at: uint,
    updated-at: uint
  }
)

(define-map AccommodationRequests
  { request-id: uint }
  {
    user: principal,
    route-id: uint,
    stop-id: uint,
    accommodation-type: (string-ascii 100),
    description: (string-ascii 500),
    priority: (string-ascii 10),
    status: (string-ascii 20),
    requested-at: uint,
    fulfilled-at: (optional uint)
  }
)

;; Data variables
(define-data-var next-route-id uint u1)
(define-data-var next-stop-id uint u1)
(define-data-var next-update-id uint u1)
(define-data-var next-request-id uint u1)
(define-data-var system-active bool true)

;; Read-only functions
(define-read-only (get-route (route-id uint))
  (map-get? Routes { route-id: route-id })
)

(define-read-only (get-stop (stop-id uint))
  (map-get? Stops { stop-id: stop-id })
)

(define-read-only (get-service-update (update-id uint))
  (map-get? ServiceUpdates { update-id: update-id })
)

(define-read-only (get-user-preferences (user principal))
  (map-get? UserPreferences { user: user })
)

(define-read-only (get-accommodation-request (request-id uint))
  (map-get? AccommodationRequests { request-id: request-id })
)

(define-read-only (check-route-accessibility (route-id uint))
  (match (map-get? Routes { route-id: route-id })
    route-data
    (ok {
      wheelchair-accessible: (get wheelchair-accessible route-data),
      audio-announcements: (get audio-announcements route-data),
      braille-signs: (get braille-signs route-data),
      low-floor-access: (get low-floor-access route-data),
      priority-seating: (get priority-seating route-data)
    })
    ERR-NOT-FOUND
  )
)

(define-read-only (get-accessible-routes-for-user (user principal))
  (match (map-get? UserPreferences { user: user })
    preferences
    (ok (get preferred-routes preferences))
    ERR-NOT-FOUND
  )
)

(define-read-only (get-system-status)
  (ok {
    active: (var-get system-active),
    total-routes: (- (var-get next-route-id) u1),
    total-stops: (- (var-get next-stop-id) u1),
    total-updates: (- (var-get next-update-id) u1)
  })
)

;; Public functions
(define-public (add-route
  (name (string-ascii 100))
  (accessibility-features (list 10 (string-ascii 50)))
  (wheelchair-accessible bool)
  (audio-announcements bool)
  (braille-signs bool)
  (low-floor-access bool)
  (priority-seating uint)
)
  (let
    (
      (route-id (var-get next-route-id))
      (current-time (unwrap! (get-stacks-block-info? time (- stacks-block-height u1)) ERR-INVALID-INPUT))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)
    
    (map-set Routes
      { route-id: route-id }
      {
        name: name,
        accessibility-features: accessibility-features,
        wheelchair-accessible: wheelchair-accessible,
        audio-announcements: audio-announcements,
        braille-signs: braille-signs,
        low-floor-access: low-floor-access,
        priority-seating: priority-seating,
        created-at: current-time,
        updated-at: current-time
      }
    )
    
    (var-set next-route-id (+ route-id u1))
    (ok route-id)
  )
)

(define-public (add-stop
  (name (string-ascii 100))
  (location (string-ascii 200))
  (wheelchair-accessible bool)
  (tactile-paving bool)
  (audio-signals bool)
  (shelter-available bool)
  (lighting-adequate bool)
  (routes (list 20 uint))
)
  (let
    (
      (stop-id (var-get next-stop-id))
      (current-time (unwrap! (get-stacks-block-info? time (- stacks-block-height u1)) ERR-INVALID-INPUT))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)
    
    (map-set Stops
      { stop-id: stop-id }
      {
        name: name,
        location: location,
        wheelchair-accessible: wheelchair-accessible,
        tactile-paving: tactile-paving,
        audio-signals: audio-signals,
        shelter-available: shelter-available,
        lighting-adequate: lighting-adequate,
        routes: routes,
        created-at: current-time
      }
    )
    
    (var-set next-stop-id (+ stop-id u1))
    (ok stop-id)
  )
)

(define-public (create-service-update
  (route-id uint)
  (message (string-ascii 500))
  (severity (string-ascii 20))
  (affects-accessibility bool)
  (start-time uint)
  (end-time (optional uint))
)
  (let
    (
      (update-id (var-get next-update-id))
      (current-time (unwrap! (get-stacks-block-info? time (- stacks-block-height u1)) ERR-INVALID-INPUT))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? Routes { route-id: route-id })) ERR-NOT-FOUND)
    (asserts! (> (len message) u0) ERR-INVALID-INPUT)
    
    (map-set ServiceUpdates
      { update-id: update-id }
      {
        route-id: route-id,
        message: message,
        severity: severity,
        affects-accessibility: affects-accessibility,
        start-time: start-time,
        end-time: end-time,
        created-by: tx-sender,
        created-at: current-time
      }
    )
    
    (var-set next-update-id (+ update-id u1))
    (ok update-id)
  )
)

(define-public (set-user-preferences
  (requires-wheelchair bool)
  (requires-audio bool)
  (requires-braille bool)
  (mobility-aid (optional (string-ascii 50)))
  (preferred-routes (list 10 uint))
  (notification-enabled bool)
)
  (let
    (
      (current-time (unwrap! (get-stacks-block-info? time (- stacks-block-height u1)) ERR-INVALID-INPUT))
    )
    (map-set UserPreferences
      { user: tx-sender }
      {
        requires-wheelchair: requires-wheelchair,
        requires-audio: requires-audio,
        requires-braille: requires-braille,
        mobility-aid: mobility-aid,
        preferred-routes: preferred-routes,
        notification-enabled: notification-enabled,
        created-at: current-time,
        updated-at: current-time
      }
    )
    (ok true)
  )
)

(define-public (request-accommodation
  (route-id uint)
  (stop-id uint)
  (accommodation-type (string-ascii 100))
  (description (string-ascii 500))
  (priority (string-ascii 10))
)
  (let
    (
      (request-id (var-get next-request-id))
      (current-time (unwrap! (get-stacks-block-info? time (- stacks-block-height u1)) ERR-INVALID-INPUT))
    )
    (asserts! (is-some (map-get? Routes { route-id: route-id })) ERR-NOT-FOUND)
    (asserts! (is-some (map-get? Stops { stop-id: stop-id })) ERR-NOT-FOUND)
    (asserts! (> (len accommodation-type) u0) ERR-INVALID-INPUT)
    
    (map-set AccommodationRequests
      { request-id: request-id }
      {
        user: tx-sender,
        route-id: route-id,
        stop-id: stop-id,
        accommodation-type: accommodation-type,
        description: description,
        priority: priority,
        status: "pending",
        requested-at: current-time,
        fulfilled-at: none
      }
    )
    
    (var-set next-request-id (+ request-id u1))
    (ok request-id)
  )
)

(define-public (fulfill-accommodation-request (request-id uint))
  (let
    (
      (current-time (unwrap! (get-stacks-block-info? time (- stacks-block-height u1)) ERR-INVALID-INPUT))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (match (map-get? AccommodationRequests { request-id: request-id })
      request-data
      (begin
        (map-set AccommodationRequests
          { request-id: request-id }
          (merge request-data {
            status: "fulfilled",
            fulfilled-at: (some current-time)
          })
        )
        (ok true)
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (update-system-status (active bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set system-active active)
    (ok active)
  )
)


;; title: transit-accessibility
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

