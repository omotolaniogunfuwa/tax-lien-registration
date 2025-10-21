;; Tax Lien Manager Contract
;; Manages tax liens with automated auction processing and transparent bidding systems

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_AUCTION_EXPIRED (err u103))
(define-constant ERR_AUCTION_NOT_STARTED (err u104))
(define-constant ERR_BID_TOO_LOW (err u105))
(define-constant ERR_ALREADY_PAID (err u106))
(define-constant ERR_INSUFFICIENT_BALANCE (err u107))
(define-constant ERR_INVALID_PROPERTY (err u108))
(define-constant ERR_AUCTION_ACTIVE (err u109))
(define-constant ERR_NOT_WINNING_BIDDER (err u110))

;; Data Variables
(define-data-var lien-counter uint u0)
(define-data-var auction-counter uint u0)

;; Data Maps
(define-map liens 
  uint 
  {
    property-id: (string-ascii 50),
    owner: principal,
    tax-amount: uint,
    penalty-amount: uint,
    interest-rate: uint,
    created-at: uint,
    status: (string-ascii 20),
    government-agency: principal
  }
)

(define-map auctions 
  uint 
  {
    lien-id: uint,
    min-bid: uint,
    current-bid: uint,
    highest-bidder: (optional principal),
    start-block: uint,
    end-block: uint,
    status: (string-ascii 20),
    deposits: uint
  }
)

(define-map certificates 
  uint 
  {
    auction-id: uint,
    owner: principal,
    purchase-price: uint,
    interest-rate: uint,
    issued-at: uint,
    redeemed: bool
  }
)

(define-map bidders-deposits 
  { auction-id: uint, bidder: principal } 
  uint
)

(define-map property-liens 
  (string-ascii 50) 
  uint
)

(define-map government-agencies 
  principal 
  {
    name: (string-ascii 100),
    jurisdiction: (string-ascii 50),
    authorized: bool
  }
)

(define-map payments 
  uint 
  {
    lien-id: uint,
    payer: principal,
    amount: uint,
    payment-type: (string-ascii 20),
    timestamp: uint
  }
)

;; Private Functions
(define-private (calculate-total-owed (lien-id uint))
  (match (map-get? liens lien-id)
    lien-data
    (let (
      (tax-amount (get tax-amount lien-data))
      (penalty-amount (get penalty-amount lien-data))
      (blocks-elapsed (- burn-block-height (get created-at lien-data)))
      (interest-amount (/ (* tax-amount (get interest-rate lien-data) blocks-elapsed) u10000))
    )
      (+ tax-amount penalty-amount interest-amount)
    )
    u0
  )
)

(define-private (is-government-authorized (agency principal))
  (match (map-get? government-agencies agency)
    agency-data (get authorized agency-data)
    false
  )
)

(define-private (validate-property-id (property-id (string-ascii 50)))
  (> (len property-id) u0)
)

(define-private (calculate-redemption-amount (lien-id uint))
  (calculate-total-owed lien-id)
)

;; Public Functions

;; Register Government Agency
(define-public (register-government-agency (agency principal) (name (string-ascii 100)) (jurisdiction (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (ok (map-set government-agencies agency {
      name: name,
      jurisdiction: jurisdiction,
      authorized: true
    }))
  )
)

;; Register Tax Lien
(define-public (register-lien 
  (property-id (string-ascii 50)) 
  (owner principal) 
  (tax-amount uint) 
  (penalty-amount uint) 
  (interest-rate uint))
  (let (
    (lien-id (+ (var-get lien-counter) u1))
  )
    (asserts! (is-government-authorized tx-sender) ERR_UNAUTHORIZED)
    (asserts! (validate-property-id property-id) ERR_INVALID_PROPERTY)
    (asserts! (> tax-amount u0) ERR_INVALID_AMOUNT)
    (asserts! (<= interest-rate u2000) ERR_INVALID_AMOUNT) ;; Max 20% annual interest
    
    (map-set liens lien-id {
      property-id: property-id,
      owner: owner,
      tax-amount: tax-amount,
      penalty-amount: penalty-amount,
      interest-rate: interest-rate,
      created-at: burn-block-height,
      status: "active",
      government-agency: tx-sender
    })
    
    (map-set property-liens property-id lien-id)
    (var-set lien-counter lien-id)
    
    (ok lien-id)
  )
)

;; Create Auction for Lien
(define-public (create-auction (lien-id uint) (min-bid uint) (duration-blocks uint))
  (let (
    (auction-id (+ (var-get auction-counter) u1))
  )
    (match (map-get? liens lien-id)
      lien-data
      (begin
        (asserts! (is-government-authorized tx-sender) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get status lien-data) "active") ERR_INVALID_PROPERTY)
        (asserts! (> min-bid u0) ERR_INVALID_AMOUNT)
        (asserts! (and (> duration-blocks u0) (<= duration-blocks u2016)) ERR_INVALID_AMOUNT) ;; Max ~2 weeks
        
        (map-set auctions auction-id {
          lien-id: lien-id,
          min-bid: min-bid,
          current-bid: u0,
          highest-bidder: none,
          start-block: burn-block-height,
          end-block: (+ burn-block-height duration-blocks),
          status: "active",
          deposits: u0
        })
        
        (var-set auction-counter auction-id)
        (ok auction-id)
      )
      ERR_NOT_FOUND
    )
  )
)

;; Place Bid in Auction
(define-public (place-bid (auction-id uint) (bid-amount uint))
  (let (
    (deposit-key { auction-id: auction-id, bidder: tx-sender })
  )
    (match (map-get? auctions auction-id)
      auction-data
      (begin
        (asserts! (is-eq (get status auction-data) "active") ERR_AUCTION_EXPIRED)
        (asserts! (<= burn-block-height (get end-block auction-data)) ERR_AUCTION_EXPIRED)
        (asserts! (>= burn-block-height (get start-block auction-data)) ERR_AUCTION_NOT_STARTED)
        (asserts! (>= bid-amount (get min-bid auction-data)) ERR_BID_TOO_LOW)
        (asserts! (> bid-amount (get current-bid auction-data)) ERR_BID_TOO_LOW)
        
        ;; Transfer bid amount as deposit
        (try! (stx-transfer? bid-amount tx-sender (as-contract tx-sender)))
        
        ;; Return previous highest bidder's deposit if exists
        (match (get highest-bidder auction-data)
          previous-bidder
          (begin
            (try! (as-contract (stx-transfer? (get current-bid auction-data) tx-sender previous-bidder)))
            true
          )
          true
        )
        
        ;; Update auction with new bid
        (map-set auctions auction-id {
          lien-id: (get lien-id auction-data),
          min-bid: (get min-bid auction-data),
          current-bid: bid-amount,
          highest-bidder: (some tx-sender),
          start-block: (get start-block auction-data),
          end-block: (get end-block auction-data),
          status: "active",
          deposits: (+ (get deposits auction-data) bid-amount)
        })
        
        (map-set bidders-deposits deposit-key bid-amount)
        (ok bid-amount)
      )
      ERR_NOT_FOUND
    )
  )
)

;; Resolve Auction and Issue Certificate
(define-public (resolve-auction (auction-id uint))
  (match (map-get? auctions auction-id)
    auction-data
    (begin
      (asserts! (is-government-authorized tx-sender) ERR_UNAUTHORIZED)
      (asserts! (> burn-block-height (get end-block auction-data)) ERR_AUCTION_ACTIVE)
      (asserts! (is-eq (get status auction-data) "active") ERR_AUCTION_EXPIRED)
      
      (match (get highest-bidder auction-data)
        winner
        (let (
          (certificate-id auction-id)
          (lien-id (get lien-id auction-data))
        )
          ;; Update auction status
          (map-set auctions auction-id
            (merge auction-data { status: "completed" })
          )
          
          ;; Issue certificate to winner
          (map-set certificates certificate-id {
            auction-id: auction-id,
            owner: winner,
            purchase-price: (get current-bid auction-data),
            interest-rate: u1800, ;; 18% annual return
            issued-at: burn-block-height,
            redeemed: false
          })
          
          ;; Update lien status
          (match (map-get? liens lien-id)
            lien-data
            (map-set liens lien-id 
              (merge lien-data { status: "sold" })
            )
            false
          )
          
          (ok certificate-id)
        )
        ;; No bidders - auction failed
        (begin
          (map-set auctions auction-id 
            (merge auction-data { status: "failed" })
          )
          (ok u0)
        )
      )
    )
    ERR_NOT_FOUND
  )
)

;; Pay Lien (Property Owner Redemption)
(define-public (pay-lien (lien-id uint))
  (match (map-get? liens lien-id)
    lien-data
    (let (
      (total-amount (calculate-redemption-amount lien-id))
    )
      (asserts! (not (is-eq (get status lien-data) "paid")) ERR_ALREADY_PAID)
      (asserts! (> total-amount u0) ERR_INVALID_AMOUNT)
      
      ;; Transfer payment to government agency
      (try! (stx-transfer? total-amount tx-sender (get government-agency lien-data)))
      
      ;; Update lien status
      (map-set liens lien-id 
        (merge lien-data { status: "paid" })
      )
      
      ;; Record payment
      (map-set payments lien-id {
        lien-id: lien-id,
        payer: tx-sender,
        amount: total-amount,
        payment-type: "full-payment",
        timestamp: burn-block-height
      })
      
      (ok total-amount)
    )
    ERR_NOT_FOUND
  )
)

;; Redeem Certificate (Property Owner pays certificate holder)
(define-public (redeem-certificate (certificate-id uint))
  (match (map-get? certificates certificate-id)
    cert-data
    (let (
      (redemption-amount (+ (get purchase-price cert-data) 
                           (/ (* (get purchase-price cert-data) (get interest-rate cert-data) 
                                (- burn-block-height (get issued-at cert-data))) u10000)))
    )
      (asserts! (not (get redeemed cert-data)) ERR_ALREADY_PAID)
      
      ;; Transfer redemption amount to certificate owner
      (try! (stx-transfer? redemption-amount tx-sender (get owner cert-data)))
      
      ;; Mark certificate as redeemed
      (map-set certificates certificate-id 
        (merge cert-data { redeemed: true })
      )
      
      (ok redemption-amount)
    )
    ERR_NOT_FOUND
  )
)

;; Read-only Functions

(define-read-only (get-lien-info (lien-id uint))
  (map-get? liens lien-id)
)

(define-read-only (get-auction-details (auction-id uint))
  (map-get? auctions auction-id)
)

(define-read-only (get-certificate-info (certificate-id uint))
  (map-get? certificates certificate-id)
)

(define-read-only (get-property-lien (property-id (string-ascii 50)))
  (map-get? property-liens property-id)
)

(define-read-only (get-total-owed (lien-id uint))
  (calculate-total-owed lien-id)
)

(define-read-only (get-auction-time-remaining (auction-id uint))
  (match (map-get? auctions auction-id)
    auction-data
    (if (<= burn-block-height (get end-block auction-data))
      (some (- (get end-block auction-data) burn-block-height))
      (some u0)
    )
    none
  )
)

(define-read-only (get-government-agency-info (agency principal))
  (map-get? government-agencies agency)
)

(define-read-only (get-bidder-deposit (auction-id uint) (bidder principal))
  (map-get? bidders-deposits { auction-id: auction-id, bidder: bidder })
)
