;; Waste Tracker Contract for Circular Economy Platform
;; Tracks waste from generation through recycling with token rewards

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u5001))
(define-constant ERR_WASTE_NOT_FOUND (err u5002))
(define-constant ERR_INVALID_WEIGHT (err u5003))
(define-constant ERR_ALREADY_PROCESSED (err u5004))
(define-constant ERR_INVALID_TYPE (err u5005))

;; Data variables
(define-data-var next-waste-id uint u1)
(define-data-var recycling-reward uint u10000) ;; 0.01 tokens per kg
(define-data-var total-waste-tracked uint u0)
(define-data-var total-recycled uint u0)
(define-data-var co2-saved uint u0)

;; Waste types
(define-constant PLASTIC u1)
(define-constant PAPER u2)
(define-constant GLASS u3)
(define-constant METAL u4)
(define-constant ORGANIC u5)

;; Waste tracking
(define-map waste-records
  uint
  {
    generator: principal,
    waste-type: uint,
    weight-kg: uint,
    location: (string-ascii 100),
    timestamp: uint,
    recycled: bool,
    recycler: (optional principal),
    co2-impact: uint,
    reward-paid: uint
  }
)

;; User profiles
(define-map user-profiles
  principal
  {
    total-generated: uint,
    total-recycled: uint,
    co2-saved: uint,
    tokens-earned: uint,
    reputation: uint
  }
)

;; Recycling centers
(define-map recycling-centers
  principal
  {
    name: (string-ascii 100),
    location: (string-ascii 100),
    waste-types: (list 5 uint),
    total-processed: uint,
    active: bool
  }
)

;; Register waste generation
(define-public (generate-waste (waste-type uint) (weight-kg uint) (location (string-ascii 100)))
  (let
    (
      (waste-id (var-get next-waste-id))
      (co2-impact (calculate-co2-impact waste-type weight-kg))
      (user-data (default-to {total-generated: u0, total-recycled: u0, co2-saved: u0, tokens-earned: u0, reputation: u50} 
                             (map-get? user-profiles tx-sender)))
    )
    (asserts! (and (>= waste-type u1) (<= waste-type u5)) ERR_INVALID_TYPE)
    (asserts! (> weight-kg u0) ERR_INVALID_WEIGHT)
    
    ;; Record waste generation
    (map-set waste-records waste-id
      {
        generator: tx-sender,
        waste-type: waste-type,
        weight-kg: weight-kg,
        location: location,
        timestamp: block-height,
        recycled: false,
        recycler: none,
        co2-impact: co2-impact,
        reward-paid: u0
      }
    )
    
    ;; Update user profile
    (map-set user-profiles tx-sender
      (merge user-data {
        total-generated: (+ (get total-generated user-data) weight-kg)
      })
    )
    
    ;; Update counters
    (var-set next-waste-id (+ waste-id u1))
    (var-set total-waste-tracked (+ (var-get total-waste-tracked) weight-kg))
    
    (ok waste-id)
  )
)

;; Process waste for recycling
(define-public (recycle-waste (waste-id uint))
  (let
    (
      (waste-data (unwrap! (map-get? waste-records waste-id) ERR_WASTE_NOT_FOUND))
      (recycler-data (map-get? recycling-centers tx-sender))
      (reward (calculate-recycling-reward (get waste-type waste-data) (get weight-kg waste-data)))
      (generator (get generator waste-data))
      (user-data (default-to {total-generated: u0, total-recycled: u0, co2-saved: u0, tokens-earned: u0, reputation: u50}
                             (map-get? user-profiles generator)))
    )
    (asserts! (is-some recycler-data) ERR_NOT_AUTHORIZED)
    (asserts! (not (get recycled waste-data)) ERR_ALREADY_PROCESSED)
    
    ;; Mark as recycled
    (map-set waste-records waste-id
      (merge waste-data {
        recycled: true,
        recycler: (some tx-sender),
        reward-paid: reward
      })
    )
    
    ;; Pay reward to generator
    (try! (as-contract (stx-transfer? reward tx-sender generator)))
    
    ;; Update user profile
    (map-set user-profiles generator
      (merge user-data {
        total-recycled: (+ (get total-recycled user-data) (get weight-kg waste-data)),
        co2-saved: (+ (get co2-saved user-data) (get co2-impact waste-data)),
        tokens-earned: (+ (get tokens-earned user-data) reward),
        reputation: (+ (get reputation user-data) u5)
      })
    )
    
    ;; Update global stats
    (var-set total-recycled (+ (var-get total-recycled) (get weight-kg waste-data)))
    (var-set co2-saved (+ (var-get co2-saved) (get co2-impact waste-data)))
    
    (ok reward)
  )
)

;; Register recycling center
(define-public (register-recycling-center (name (string-ascii 100)) (location (string-ascii 100)) (waste-types (list 5 uint)))
  (begin
    (map-set recycling-centers tx-sender
      {
        name: name,
        location: location,
        waste-types: waste-types,
        total-processed: u0,
        active: true
      }
    )
    (ok true)
  )
)

;; Calculate CO2 impact (simplified)
(define-private (calculate-co2-impact (waste-type uint) (weight-kg uint))
  (let
    (
      (co2-per-kg (if (is-eq waste-type PLASTIC) u2500  ;; 2.5 kg CO2 per kg plastic
                    (if (is-eq waste-type PAPER) u1000   ;; 1.0 kg CO2 per kg paper  
                      (if (is-eq waste-type GLASS) u500  ;; 0.5 kg CO2 per kg glass
                        (if (is-eq waste-type METAL) u3000 ;; 3.0 kg CO2 per kg metal
                          u800))))) ;; 0.8 kg CO2 per kg organic
    )
    (/ (* weight-kg co2-per-kg) u1000) ;; Convert to grams
  )
)

;; Calculate recycling reward
(define-private (calculate-recycling-reward (waste-type uint) (weight-kg uint))
  (let
    (
      (base-reward (var-get recycling-reward))
      (multiplier (if (is-eq waste-type PLASTIC) u3  ;; Higher reward for plastic
                    (if (is-eq waste-type METAL) u2
                      u1)))
    )
    (* (* base-reward weight-kg) multiplier)
  )
)

;; Read-only functions
(define-read-only (get-waste-record (waste-id uint))
  (map-get? waste-records waste-id)
)

(define-read-only (get-user-profile (user principal))
  (map-get? user-profiles user)
)

(define-read-only (get-recycling-center (center principal))
  (map-get? recycling-centers center)
)

(define-read-only (get-platform-stats)
  {
    total-waste-tracked: (var-get total-waste-tracked),
    total-recycled: (var-get total-recycled),
    co2-saved: (var-get co2-saved),
    recycling-reward: (var-get recycling-reward)
  }
)

;; Admin functions
(define-public (update-recycling-reward (new-reward uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (var-set recycling-reward new-reward)
    (ok true)
  )
)

(define-public (fund-rewards (amount uint))
  (begin
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (ok true)
  )
)


;; title: waste-tracker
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

