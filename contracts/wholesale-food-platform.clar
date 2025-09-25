;; Wholesale Food Platform Smart Contract
;; Manages order processing, inventory management, delivery coordination, and payment processing for food distributors

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_INSUFFICIENT_INVENTORY (err u102))
(define-constant ERR_INVALID_ORDER (err u103))
(define-constant ERR_ORDER_ALREADY_PROCESSED (err u104))
(define-constant ERR_PAYMENT_FAILED (err u105))

;; Data Variables
(define-data-var next-product-id uint u1)
(define-data-var next-order-id uint u1)
(define-data-var next-delivery-id uint u1)
(define-data-var next-supplier-id uint u1)
(define-data-var platform-revenue uint u0)

;; Data Maps
(define-map products uint {
  name: (string-ascii 100),
  category: (string-ascii 50),
  supplier-id: uint,
  unit-price: uint,
  stock-quantity: uint,
  unit-type: (string-ascii 20),
  expiry-days: uint,
  min-order-quantity: uint,
  active: bool
})

(define-map suppliers uint {
  business-name: (string-ascii 100),
  contact-person: (string-ascii 50),
  address: (string-ascii 200),
  phone: (string-ascii 20),
  email: (string-ascii 100),
  rating: uint,
  total-sales: uint,
  active: bool
})

(define-map orders uint {
  customer: principal,
  supplier-id: uint,
  product-id: uint,
  quantity: uint,
  unit-price: uint,
  total-amount: uint,
  order-date: uint,
  status: (string-ascii 20),
  delivery-address: (string-ascii 200),
  special-instructions: (string-ascii 300)
})

(define-map deliveries uint {
  order-id: uint,
  driver-name: (string-ascii 50),
  vehicle-info: (string-ascii 100),
  pickup-time: uint,
  estimated-delivery: uint,
  actual-delivery: (optional uint),
  status: (string-ascii 20),
  tracking-notes: (string-ascii 500)
})

(define-map payments uint {
  order-id: uint,
  customer: principal,
  amount: uint,
  payment-method: (string-ascii 20),
  transaction-date: uint,
  status: (string-ascii 20),
  reference-id: (string-ascii 50)
})

(define-map customer-profiles principal {
  business-name: (string-ascii 100),
  contact-person: (string-ascii 50),
  delivery-address: (string-ascii 200),
  credit-limit: uint,
  payment-terms: uint,
  total-orders: uint,
  customer-since: uint
})

;; Private Functions
(define-private (calculate-delivery-fee (distance uint) (order-value uint))
  (let ((base-fee u50)
        (distance-fee (* distance u5))
        (value-discount (if (> order-value u500) u20 u0)))
    (- (+ base-fee distance-fee) value-discount)
  )
)

(define-private (is-supplier-active (supplier-id uint))
  (match (map-get? suppliers supplier-id)
    supplier (get active supplier)
    false
  )
)

(define-private (update-supplier-stats (supplier-id uint) (sale-amount uint))
  (match (map-get? suppliers supplier-id)
    supplier (map-set suppliers supplier-id (merge supplier {
      total-sales: (+ (get total-sales supplier) sale-amount)
    }))
    false
  )
)

;; Public Functions
(define-public (register-supplier (business-name (string-ascii 100)) (contact-person (string-ascii 50)) (address (string-ascii 200)) (phone (string-ascii 20)) (email (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (let ((supplier-id (var-get next-supplier-id)))
      (map-set suppliers supplier-id {
        business-name: business-name,
        contact-person: contact-person,
        address: address,
        phone: phone,
        email: email,
        rating: u100,
        total-sales: u0,
        active: true
      })
      (var-set next-supplier-id (+ supplier-id u1))
      (ok supplier-id)
    )
  )
)

(define-public (add-product (name (string-ascii 100)) (category (string-ascii 50)) (supplier-id uint) (unit-price uint) (stock-quantity uint) (unit-type (string-ascii 20)) (expiry-days uint) (min-order-quantity uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (is-supplier-active supplier-id) ERR_NOT_FOUND)
    (let ((product-id (var-get next-product-id)))
      (map-set products product-id {
        name: name,
        category: category,
        supplier-id: supplier-id,
        unit-price: unit-price,
        stock-quantity: stock-quantity,
        unit-type: unit-type,
        expiry-days: expiry-days,
        min-order-quantity: min-order-quantity,
        active: true
      })
      (var-set next-product-id (+ product-id u1))
      (ok product-id)
    )
  )
)

(define-public (register-customer (business-name (string-ascii 100)) (contact-person (string-ascii 50)) (delivery-address (string-ascii 200)) (credit-limit uint))
  (begin
    (map-set customer-profiles tx-sender {
      business-name: business-name,
      contact-person: contact-person,
      delivery-address: delivery-address,
      credit-limit: credit-limit,
      payment-terms: u30,
      total-orders: u0,
      customer-since: u1
    })
    (ok true)
  )
)

(define-public (place-order (product-id uint) (quantity uint) (delivery-address (string-ascii 200)) (special-instructions (string-ascii 300)))
  (let (
    (product (unwrap! (map-get? products product-id) ERR_NOT_FOUND))
    (customer (unwrap! (map-get? customer-profiles tx-sender) ERR_NOT_AUTHORIZED))
    (order-id (var-get next-order-id))
    (total-amount (* quantity (get unit-price product)))
  )
  (asserts! (>= quantity (get min-order-quantity product)) ERR_INVALID_ORDER)
  (asserts! (>= (get stock-quantity product) quantity) ERR_INSUFFICIENT_INVENTORY)
  (asserts! (get active product) ERR_NOT_FOUND)
  (map-set orders order-id {
    customer: tx-sender,
    supplier-id: (get supplier-id product),
    product-id: product-id,
    quantity: quantity,
    unit-price: (get unit-price product),
    total-amount: total-amount,
    order-date: u1,
    status: "pending",
    delivery-address: delivery-address,
    special-instructions: special-instructions
  })
  (map-set products product-id (merge product {
    stock-quantity: (- (get stock-quantity product) quantity)
  }))
  (map-set customer-profiles tx-sender (merge customer {
    total-orders: (+ (get total-orders customer) u1)
  }))
  (var-set next-order-id (+ order-id u1))
  (ok order-id)
  )
)

(define-public (process-payment (order-id uint) (payment-method (string-ascii 20)) (reference-id (string-ascii 50)))
  (let (
    (order (unwrap! (map-get? orders order-id) ERR_NOT_FOUND))
    (payment-id order-id)
  )
  (asserts! (is-eq tx-sender (get customer order)) ERR_NOT_AUTHORIZED)
  (asserts! (is-eq (get status order) "pending") ERR_ORDER_ALREADY_PROCESSED)
  (map-set payments payment-id {
    order-id: order-id,
    customer: tx-sender,
    amount: (get total-amount order),
    payment-method: payment-method,
    transaction-date: u1,
    status: "completed",
    reference-id: reference-id
  })
  (map-set orders order-id (merge order {
    status: "paid"
  }))
  (update-supplier-stats (get supplier-id order) (get total-amount order))
  (var-set platform-revenue (+ (var-get platform-revenue) (/ (get total-amount order) u100)))
  (ok true)
  )
)

(define-public (schedule-delivery (order-id uint) (driver-name (string-ascii 50)) (vehicle-info (string-ascii 100)) (estimated-delivery uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (let (
      (order (unwrap! (map-get? orders order-id) ERR_NOT_FOUND))
      (delivery-id (var-get next-delivery-id))
    )
    (asserts! (is-eq (get status order) "paid") ERR_INVALID_ORDER)
    (map-set deliveries delivery-id {
      order-id: order-id,
      driver-name: driver-name,
      vehicle-info: vehicle-info,
      pickup-time: u1,
      estimated-delivery: estimated-delivery,
      actual-delivery: none,
      status: "scheduled",
      tracking-notes: ""
    })
    (map-set orders order-id (merge order {
      status: "scheduled"
    }))
    (var-set next-delivery-id (+ delivery-id u1))
    (ok delivery-id)
    )
  )
)

(define-public (update-delivery-status (delivery-id uint) (new-status (string-ascii 20)) (tracking-notes (string-ascii 500)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (let ((delivery (unwrap! (map-get? deliveries delivery-id) ERR_NOT_FOUND)))
      (map-set deliveries delivery-id (merge delivery {
        status: new-status,
        tracking-notes: tracking-notes,
        actual-delivery: (if (is-eq new-status "delivered") (some u1) none)
      }))
      (if (is-eq new-status "delivered")
        (map-set orders (get order-id delivery) 
          (merge (unwrap! (map-get? orders (get order-id delivery)) ERR_NOT_FOUND) {
            status: "delivered"
          }))
        true
      )
      (ok true)
    )
  )
)

(define-public (update-inventory (product-id uint) (new-quantity uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (let ((product (unwrap! (map-get? products product-id) ERR_NOT_FOUND)))
      (map-set products product-id (merge product {
        stock-quantity: new-quantity
      }))
      (ok true)
    )
  )
)

(define-public (cancel-order (order-id uint))
  (let ((order (unwrap! (map-get? orders order-id) ERR_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get customer order)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status order) "pending") ERR_ORDER_ALREADY_PROCESSED)
    (let ((product (unwrap! (map-get? products (get product-id order)) ERR_NOT_FOUND)))
      (map-set products (get product-id order) (merge product {
        stock-quantity: (+ (get stock-quantity product) (get quantity order))
      }))
      (map-set orders order-id (merge order {
        status: "cancelled"
      }))
      (ok true)
    )
  )
)

;; Read-Only Functions
(define-read-only (get-product (product-id uint))
  (map-get? products product-id)
)

(define-read-only (get-supplier (supplier-id uint))
  (map-get? suppliers supplier-id)
)

(define-read-only (get-order (order-id uint))
  (map-get? orders order-id)
)

(define-read-only (get-delivery (delivery-id uint))
  (map-get? deliveries delivery-id)
)

(define-read-only (get-payment (payment-id uint))
  (map-get? payments payment-id)
)

(define-read-only (get-customer-profile (customer principal))
  (map-get? customer-profiles customer)
)

(define-read-only (get-platform-revenue)
  (var-get platform-revenue)
)

(define-read-only (calculate-order-total (product-id uint) (quantity uint))
  (match (map-get? products product-id)
    product (* quantity (get unit-price product))
    u0
  )
)
