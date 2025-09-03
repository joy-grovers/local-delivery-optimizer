;; Local Delivery Route Optimization Smart Contract
;; A comprehensive last-mile delivery platform with route planning, package tracking, and customer notifications

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u1001))
(define-constant ERR_DELIVERY_NOT_FOUND (err u1002))
(define-constant ERR_ROUTE_NOT_FOUND (err u1003))
(define-constant ERR_INVALID_STATUS (err u1004))
(define-constant ERR_DELIVERY_ALREADY_EXISTS (err u1005))
(define-constant ERR_DRIVER_NOT_FOUND (err u1006))

;; Data Variables
(define-data-var next-delivery-id uint u1)
(define-data-var next-route-id uint u1)
(define-data-var platform-fee-rate uint u250) ;; 2.5% in basis points

;; Data Maps

;; Delivery tracking with comprehensive status management
(define-map deliveries
  { delivery-id: uint }
  {
    business-id: principal,
    customer-address: (string-ascii 200),
    package-details: (string-ascii 300),
    delivery-fee: uint,
    status: (string-ascii 20),
    driver: (optional principal),
    route-id: (optional uint),
    estimated-delivery: uint,
    actual-delivery: (optional uint),
    priority-level: uint,
    customer-phone: (string-ascii 15),
    special-instructions: (optional (string-ascii 200))
  }
)

;; Route optimization with driver assignment
(define-map routes
  { route-id: uint }
  {
    driver: principal,
    delivery-ids: (list 20 uint),
    route-start-time: uint,
    route-end-time: (optional uint),
    total-distance: uint,
    total-deliveries: uint,
    route-status: (string-ascii 20)
  }
)

;; Driver management and performance tracking
(define-map drivers
  { driver: principal }
  {
    is-active: bool,
    total-deliveries: uint,
    successful-deliveries: uint,
    average-delivery-time: uint,
    current-route: (optional uint),
    vehicle-type: (string-ascii 50)
  }
)

;; Business registration and fee management
(define-map businesses
  { business-id: principal }
  {
    business-name: (string-ascii 100),
    contact-info: (string-ascii 150),
    total-orders: uint,
    fee-balance: uint,
    is-verified: bool
  }
)

;; Customer notification preferences
(define-map customer-preferences
  { customer-phone: (string-ascii 15) }
  {
    sms-notifications: bool,
    estimated-time-updates: bool,
    delivery-confirmation: bool
  }
)

;; Read-only functions

(define-read-only (get-delivery-info (delivery-id uint))
  (map-get? deliveries { delivery-id: delivery-id })
)

(define-read-only (get-route-info (route-id uint))
  (map-get? routes { route-id: route-id })
)

(define-read-only (get-driver-stats (driver principal))
  (map-get? drivers { driver: driver })
)

(define-read-only (get-business-info (business-id principal))
  (map-get? businesses { business-id: business-id })
)

(define-read-only (get-deliveries-by-status (status (string-ascii 20)))
  (filter check-delivery-status (list 
    u1 u2 u3 u4 u5 u6 u7 u8 u9 u10
    u11 u12 u13 u14 u15 u16 u17 u18 u19 u20
  ))
)

(define-read-only (check-delivery-status (delivery-id uint))
  (match (map-get? deliveries { delivery-id: delivery-id })
    delivery-data (is-eq (get status delivery-data) "pending")
    false
  )
)

(define-read-only (get-platform-fee-rate)
  (var-get platform-fee-rate)
)

;; Public functions

;; Business registration
(define-public (register-business (business-name (string-ascii 100)) (contact-info (string-ascii 150)))
  (begin
    (map-set businesses
      { business-id: tx-sender }
      {
        business-name: business-name,
        contact-info: contact-info,
        total-orders: u0,
        fee-balance: u0,
        is-verified: false
      }
    )
    (ok tx-sender)
  )
)

;; Driver registration
(define-public (register-driver (vehicle-type (string-ascii 50)))
  (begin
    (map-set drivers
      { driver: tx-sender }
      {
        is-active: true,
        total-deliveries: u0,
        successful-deliveries: u0,
        average-delivery-time: u0,
        current-route: none,
        vehicle-type: vehicle-type
      }
    )
    (ok tx-sender)
  )
)

;; Create delivery order
(define-public (create-delivery 
    (customer-address (string-ascii 200))
    (package-details (string-ascii 300))
    (delivery-fee uint)
    (customer-phone (string-ascii 15))
    (priority-level uint)
    (estimated-delivery uint)
    (special-instructions (optional (string-ascii 200)))
  )
  (let
    (
      (delivery-id (var-get next-delivery-id))
      (platform-fee (/ (* delivery-fee (var-get platform-fee-rate)) u10000))
    )
    ;; Verify business is registered
    (asserts! (is-some (map-get? businesses { business-id: tx-sender })) ERR_NOT_AUTHORIZED)
    
    ;; Create delivery entry
    (map-set deliveries
      { delivery-id: delivery-id }
      {
        business-id: tx-sender,
        customer-address: customer-address,
        package-details: package-details,
        delivery-fee: delivery-fee,
        status: "pending",
        driver: none,
        route-id: none,
        estimated-delivery: estimated-delivery,
        actual-delivery: none,
        priority-level: priority-level,
        customer-phone: customer-phone,
        special-instructions: special-instructions
      }
    )
    
    ;; Update business stats
    (match (map-get? businesses { business-id: tx-sender })
      business-data (map-set businesses
        { business-id: tx-sender }
        (merge business-data { 
          total-orders: (+ (get total-orders business-data) u1),
          fee-balance: (+ (get fee-balance business-data) platform-fee)
        })
      )
      false ;; This should not happen as we verified above
    )
    
    ;; Increment delivery ID
    (var-set next-delivery-id (+ delivery-id u1))
    (ok delivery-id)
  )
)

;; Assign delivery to route
(define-public (assign-to-route (delivery-id uint) (route-id uint))
  (let
    (
      (delivery-data (unwrap! (map-get? deliveries { delivery-id: delivery-id }) ERR_DELIVERY_NOT_FOUND))
      (route-data (unwrap! (map-get? routes { route-id: route-id }) ERR_ROUTE_NOT_FOUND))
    )
    ;; Only driver or contract owner can assign
    (asserts! (or (is-eq tx-sender (get driver route-data)) (is-eq tx-sender CONTRACT_OWNER)) ERR_NOT_AUTHORIZED)
    
    ;; Update delivery with route assignment
    (map-set deliveries
      { delivery-id: delivery-id }
      (merge delivery-data {
        route-id: (some route-id),
        driver: (some (get driver route-data)),
        status: "assigned"
      })
    )
    
    ;; Update route with new delivery
    (map-set routes
      { route-id: route-id }
      (merge route-data {
        delivery-ids: (unwrap! (as-max-len? (append (get delivery-ids route-data) delivery-id) u20) ERR_INVALID_STATUS),
        total-deliveries: (+ (get total-deliveries route-data) u1)
      })
    )
    
    (ok true)
  )
)

;; Create optimized route
(define-public (create-route (driver principal) (estimated-distance uint))
  (let
    (
      (route-id (var-get next-route-id))
      (driver-data (unwrap! (map-get? drivers { driver: driver }) ERR_DRIVER_NOT_FOUND))
    )
    ;; Verify driver is active
    (asserts! (get is-active driver-data) ERR_DRIVER_NOT_FOUND)
    
    ;; Create new route
    (map-set routes
      { route-id: route-id }
      {
        driver: driver,
        delivery-ids: (list),
        route-start-time: stacks-block-height,
        route-end-time: none,
        total-distance: estimated-distance,
        total-deliveries: u0,
        route-status: "planning"
      }
    )
    
    ;; Update driver with current route
    (match (map-get? drivers { driver: driver })
      current-driver-data (map-set drivers
        { driver: driver }
        (merge current-driver-data { current-route: (some route-id) })
      )
      false
    )
    
    (var-set next-route-id (+ route-id u1))
    (ok route-id)
  )
)

;; Update delivery status with driver verification
(define-public (update-delivery-status (delivery-id uint) (new-status (string-ascii 20)))
  (let
    (
      (delivery-data (unwrap! (map-get? deliveries { delivery-id: delivery-id }) ERR_DELIVERY_NOT_FOUND))
    )
    ;; Verify authorization (business owner, assigned driver, or contract owner)
    (asserts! (or 
      (is-eq tx-sender (get business-id delivery-data))
      (is-eq (some tx-sender) (get driver delivery-data))
      (is-eq tx-sender CONTRACT_OWNER)
    ) ERR_NOT_AUTHORIZED)
    
    ;; Update status and set actual delivery time if completed
    (map-set deliveries
      { delivery-id: delivery-id }
      (merge delivery-data {
        status: new-status,
        actual-delivery: (if (is-eq new-status "delivered") (some stacks-block-height) (get actual-delivery delivery-data))
      })
    )
    
    ;; Update driver stats if delivery completed
    (if (is-eq new-status "delivered")
      (match (get driver delivery-data)
        driver-principal (match (map-get? drivers { driver: driver-principal })
          driver-data (map-set drivers
            { driver: driver-principal }
            (merge driver-data {
              successful-deliveries: (+ (get successful-deliveries driver-data) u1)
            })
          )
          false
        )
        true
      )
      true
    )
    
    (ok true)
  )
)

;; Start route execution
(define-public (start-route (route-id uint))
  (let
    (
      (route-data (unwrap! (map-get? routes { route-id: route-id }) ERR_ROUTE_NOT_FOUND))
    )
    ;; Only assigned driver can start route
    (asserts! (is-eq tx-sender (get driver route-data)) ERR_NOT_AUTHORIZED)
    
    ;; Update route status to active
    (map-set routes
      { route-id: route-id }
      (merge route-data {
        route-status: "active",
        route-start-time: stacks-block-height
      })
    )
    
    (ok true)
  )
)

;; Complete route
(define-public (complete-route (route-id uint))
  (let
    (
      (route-data (unwrap! (map-get? routes { route-id: route-id }) ERR_ROUTE_NOT_FOUND))
    )
    ;; Only assigned driver can complete route
    (asserts! (is-eq tx-sender (get driver route-data)) ERR_NOT_AUTHORIZED)
    
    ;; Update route as completed
    (map-set routes
      { route-id: route-id }
      (merge route-data {
        route-status: "completed",
        route-end-time: (some stacks-block-height)
      })
    )
    
    ;; Update driver stats
    (match (map-get? drivers { driver: tx-sender })
      driver-data (map-set drivers
        { driver: tx-sender }
        (merge driver-data {
          total-deliveries: (+ (get total-deliveries driver-data) (get total-deliveries route-data)),
          current-route: none
        })
      )
      false
    )
    
    (ok true)
  )
)

;; Set customer notification preferences
(define-public (set-customer-preferences 
    (customer-phone (string-ascii 15))
    (sms-notifications bool)
    (estimated-time-updates bool)
    (delivery-confirmation bool)
  )
  (begin
    (map-set customer-preferences
      { customer-phone: customer-phone }
      {
        sms-notifications: sms-notifications,
        estimated-time-updates: estimated-time-updates,
        delivery-confirmation: delivery-confirmation
      }
    )
    (ok true)
  )
)

;; Admin function to update platform fee rate
(define-public (update-platform-fee-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (<= new-rate u1000) ERR_INVALID_STATUS) ;; Max 10%
    (var-set platform-fee-rate new-rate)
    (ok true)
  )
)

;; Emergency functions

;; Cancel delivery (business or contract owner only)
(define-public (cancel-delivery (delivery-id uint))
  (let
    (
      (delivery-data (unwrap! (map-get? deliveries { delivery-id: delivery-id }) ERR_DELIVERY_NOT_FOUND))
    )
    (asserts! (or 
      (is-eq tx-sender (get business-id delivery-data))
      (is-eq tx-sender CONTRACT_OWNER)
    ) ERR_NOT_AUTHORIZED)
    
    (map-set deliveries
      { delivery-id: delivery-id }
      (merge delivery-data { status: "cancelled" })
    )
    
    (ok true)
  )
)

;; Deactivate driver (admin only)
(define-public (deactivate-driver (driver principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    
    (match (map-get? drivers { driver: driver })
      driver-data (map-set drivers
        { driver: driver }
        (merge driver-data { is-active: false, current-route: none })
      )
      false
    )
    
    (ok true)
  )
)


;; title: delivery-tracker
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

