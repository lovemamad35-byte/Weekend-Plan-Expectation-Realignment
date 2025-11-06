;; Errand Black Hole Mapping
;; Charts how one quick errand consumes the solar system of free time

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-invalid-duration (err u201))
(define-constant err-invalid-importance (err u202))
(define-constant err-not-found (err u203))
(define-constant err-already-completed (err u204))
(define-constant err-invalid-chain (err u205))

;; Maximum values
(define-constant max-duration u1440) ;; 24 hours in minutes
(define-constant max-importance u10)
(define-constant max-chain-length u20)

;; Data Variables
(define-data-var total-errands uint u0)
(define-data-var total-time-lost uint u0)
(define-data-var average-expansion-rate uint u300) ;; 300% average expansion
(define-data-var black-hole-intensity uint u5)

;; Data Maps
(define-map errands
  { user: principal, errand-id: uint }
  {
    description: (string-ascii 256),
    estimated-duration: uint,
    actual-duration: uint,
    importance: uint,
    timestamp: uint,
    status: (string-ascii 20),
    expansion-coefficient: uint
  }
)

(define-map user-errand-counter
  { user: principal }
  { count: uint }
)

(define-map errand-chains
  { user: principal, errand-chain-id: uint }
  {
    chain-length: uint,
    total-estimated: uint,
    total-actual: uint,
    trigger-errand-id: uint,
    completed: bool
  }
)

(define-map user-chain-counter
  { user: principal }
  { count: uint }
)

(define-map time-distortion-records
  { user: principal }
  {
    total-errands: uint,
    total-estimated-time: uint,
    total-actual-time: uint,
    worst-expansion: uint,
    average-personal-expansion: uint
  }
)

;; Private Functions

(define-private (calculate-expansion-coefficient (estimated uint) (importance uint))
  (let
    (
      (base-expansion (var-get average-expansion-rate))
      (importance-multiplier (/ (* importance u20) u10))
      (duration-factor (if (< estimated u30) u150 u100))
    )
    (/ (* (+ base-expansion importance-multiplier) duration-factor) u100)
  )
)

(define-private (predict-actual-duration (estimated uint) (expansion-coeff uint))
  (/ (* estimated expansion-coeff) u100)
)

(define-private (get-user-errand-count (user principal))
  (default-to u0
    (get count (map-get? user-errand-counter { user: user }))
  )
)

(define-private (get-user-chain-count (user principal))
  (default-to u0
    (get count (map-get? user-chain-counter { user: user }))
  )
)

(define-private (update-time-distortion-record (user principal) (estimated uint) (actual uint) (expansion uint))
  (let
    (
      (current-record (default-to
        { total-errands: u0, total-estimated-time: u0, total-actual-time: u0, worst-expansion: u0, average-personal-expansion: u100 }
        (map-get? time-distortion-records { user: user })
      ))
      (new-total-errands (+ (get total-errands current-record) u1))
      (new-total-estimated (+ (get total-estimated-time current-record) estimated))
      (new-total-actual (+ (get total-actual-time current-record) actual))
      (new-worst (if (> expansion (get worst-expansion current-record)) expansion (get worst-expansion current-record)))
      (new-avg (if (> new-total-estimated u0) (/ (* new-total-actual u100) new-total-estimated) u100))
    )
    (map-set time-distortion-records
      { user: user }
      {
        total-errands: new-total-errands,
        total-estimated-time: new-total-estimated,
        total-actual-time: new-total-actual,
        worst-expansion: new-worst,
        average-personal-expansion: new-avg
      }
    )
  )
)

;; Public Functions

(define-public (plan-errand (description (string-ascii 256)) (estimated-duration uint) (importance uint))
  (let
    (
      (errand-count (get-user-errand-count tx-sender))
      (expansion-coeff (calculate-expansion-coefficient estimated-duration importance))
    )
    (asserts! (> (len description) u0) err-invalid-duration)
    (asserts! (and (> estimated-duration u0) (<= estimated-duration max-duration)) err-invalid-duration)
    (asserts! (and (> importance u0) (<= importance max-importance)) err-invalid-importance)
    
    ;; Create errand
    (map-set errands
      { user: tx-sender, errand-id: errand-count }
      {
        description: description,
        estimated-duration: estimated-duration,
        actual-duration: u0,
        importance: importance,
        timestamp: burn-block-height,
        status: "planned",
        expansion-coefficient: expansion-coeff
      }
    )
    
    ;; Update counter
    (map-set user-errand-counter
      { user: tx-sender }
      { count: (+ errand-count u1) }
    )
    
    ;; Update global stats
    (var-set total-errands (+ (var-get total-errands) u1))
    
    (ok { errand-id: errand-count, predicted-duration: (predict-actual-duration estimated-duration expansion-coeff) })
  )
)

(define-public (complete-errand (errand-id uint) (actual-duration uint))
  (let
    (
      (errand (unwrap! (map-get? errands { user: tx-sender, errand-id: errand-id }) err-not-found))
      (estimated (get estimated-duration errand))
      (expansion-rate (if (> estimated u0) (/ (* actual-duration u100) estimated) u100))
    )
    (asserts! (is-eq (get status errand) "planned") err-already-completed)
    (asserts! (and (> actual-duration u0) (<= actual-duration max-duration)) err-invalid-duration)
    
    ;; Update errand
    (map-set errands
      { user: tx-sender, errand-id: errand-id }
      (merge errand {
        actual-duration: actual-duration,
        status: "completed"
      })
    )
    
    ;; Update time distortion record
    (update-time-distortion-record tx-sender estimated actual-duration expansion-rate)
    
    ;; Update global time lost
    (if (> actual-duration estimated)
      (var-set total-time-lost (+ (var-get total-time-lost) (- actual-duration estimated)))
      true
    )
    
    (ok { expansion-rate: expansion-rate, time-lost: (if (> actual-duration estimated) (- actual-duration estimated) u0) })
  )
)

(define-public (start-errand-chain (trigger-errand-id uint))
  (let
    (
      (errand (unwrap! (map-get? errands { user: tx-sender, errand-id: trigger-errand-id }) err-not-found))
      (chain-count (get-user-chain-count tx-sender))
    )
    (map-set errand-chains
      { user: tx-sender, errand-chain-id: chain-count }
      {
        chain-length: u1,
        total-estimated: (get estimated-duration errand),
        total-actual: u0,
        trigger-errand-id: trigger-errand-id,
        completed: false
      }
    )
    
    (map-set user-chain-counter
      { user: tx-sender }
      { count: (+ chain-count u1) }
    )
    
    (ok chain-count)
  )
)

(define-public (add-to-chain (errand-chain-id uint) (errand-id uint))
  (let
    (
      (chain (unwrap! (map-get? errand-chains { user: tx-sender, errand-chain-id: errand-chain-id }) err-not-found))
      (errand (unwrap! (map-get? errands { user: tx-sender, errand-id: errand-id }) err-not-found))
      (new-length (+ (get chain-length chain) u1))
    )
    (asserts! (not (get completed chain)) err-already-completed)
    (asserts! (<= new-length max-chain-length) err-invalid-chain)
    
    (ok (map-set errand-chains
      { user: tx-sender, errand-chain-id: errand-chain-id }
      (merge chain {
        chain-length: new-length,
        total-estimated: (+ (get total-estimated chain) (get estimated-duration errand))
      })
    ))
  )
)

(define-public (complete-chain (errand-chain-id uint) (total-actual-time uint))
  (let
    (
      (chain (unwrap! (map-get? errand-chains { user: tx-sender, errand-chain-id: errand-chain-id }) err-not-found))
    )
    (asserts! (not (get completed chain)) err-already-completed)
    
    (ok (map-set errand-chains
      { user: tx-sender, errand-chain-id: errand-chain-id }
      (merge chain {
        total-actual: total-actual-time,
        completed: true
      })
    ))
  )
)

(define-public (set-black-hole-intensity (new-intensity uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-intensity u10) err-invalid-importance)
    (ok (var-set black-hole-intensity new-intensity))
  )
)

;; Read-only Functions

(define-read-only (get-errand (user principal) (errand-id uint))
  (map-get? errands { user: user, errand-id: errand-id })
)

(define-read-only (get-errand-chain (user principal) (errand-chain-id uint))
  (map-get? errand-chains { user: user, errand-chain-id: errand-chain-id })
)

(define-read-only (get-time-distortion-record (user principal))
  (map-get? time-distortion-records { user: user })
)

(define-read-only (get-user-errand-stats (user principal))
  (ok {
    total-errands: (get-user-errand-count user),
    total-chains: (get-user-chain-count user),
    distortion-record: (map-get? time-distortion-records { user: user })
  })
)

(define-read-only (get-global-stats)
  (ok {
    total-errands: (var-get total-errands),
    total-time-lost: (var-get total-time-lost),
    average-expansion-rate: (var-get average-expansion-rate),
    black-hole-intensity: (var-get black-hole-intensity)
  })
)

(define-read-only (predict-errand-duration (estimated uint) (importance uint))
  (let
    (
      (expansion-coeff (calculate-expansion-coefficient estimated importance))
    )
    (ok (predict-actual-duration estimated expansion-coeff))
  )
)

(define-read-only (analyze-expansion (estimated uint) (actual uint))
  (ok {
    expansion-rate: (if (> estimated u0) (/ (* actual u100) estimated) u100),
    time-lost: (if (> actual estimated) (- actual estimated) u0),
    efficiency: (if (> actual u0) (/ (* estimated u100) actual) u0)
  })
)

;; title: errand-black-hole-mapping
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

