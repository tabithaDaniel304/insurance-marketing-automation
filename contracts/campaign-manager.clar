;; Insurance Marketing Automation Contract
;; Campaign management, lead nurturing, conversion tracking, and analytics

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-status (err u102))

(define-data-var campaign-nonce uint u0)
(define-data-var lead-nonce uint u0)

(define-map campaigns
  { campaign-id: uint }
  {
    name: (string-ascii 100),
    status: (string-ascii 20),
    budget: uint,
    started-at: uint,
    ended-at: (optional uint)
  }
)

(define-map leads
  { lead-id: uint }
  {
    campaign-id: uint,
    contact: principal,
    source: (string-ascii 50),
    stage: (string-ascii 30),
    created-at: uint
  }
)

(define-map conversions
  { lead-id: uint }
  {
    converted: bool,
    conversion-value: uint,
    converted-at: uint
  }
)

(define-map campaign-analytics
  { campaign-id: uint }
  {
    total-leads: uint,
    total-conversions: uint,
    total-revenue: uint,
    last-updated: uint
  }
)

(define-read-only (get-campaign (campaign-id uint))
  (map-get? campaigns { campaign-id: campaign-id })
)

(define-read-only (get-lead (lead-id uint))
  (map-get? leads { lead-id: lead-id })
)

(define-read-only (get-conversion (lead-id uint))
  (map-get? conversions { lead-id: lead-id })
)

(define-read-only (get-analytics (campaign-id uint))
  (map-get? campaign-analytics { campaign-id: campaign-id })
)

(define-public (create-campaign (name (string-ascii 100)) (budget uint))
  (let
    (
      (new-id (+ (var-get campaign-nonce) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set campaigns
      { campaign-id: new-id }
      {
        name: name,
        status: "active",
        budget: budget,
        started-at: stacks-block-height,
        ended-at: none
      }
    )
    (map-set campaign-analytics
      { campaign-id: new-id }
      {
        total-leads: u0,
        total-conversions: u0,
        total-revenue: u0,
        last-updated: stacks-block-height
      }
    )
    (var-set campaign-nonce new-id)
    (ok new-id)
  )
)

(define-public (add-lead (campaign-id uint) (contact principal) (source (string-ascii 50)))
  (let
    (
      (new-id (+ (var-get lead-nonce) u1))
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
      (analytics (unwrap! (map-get? campaign-analytics { campaign-id: campaign-id }) err-not-found))
    )
    (map-set leads
      { lead-id: new-id }
      {
        campaign-id: campaign-id,
        contact: contact,
        source: source,
        stage: "prospect",
        created-at: stacks-block-height
      }
    )
    (map-set campaign-analytics
      { campaign-id: campaign-id }
      (merge analytics {
        total-leads: (+ (get total-leads analytics) u1),
        last-updated: stacks-block-height
      })
    )
    (var-set lead-nonce new-id)
    (ok new-id)
  )
)

(define-public (update-lead-stage (lead-id uint) (new-stage (string-ascii 30)))
  (let
    (
      (lead (unwrap! (map-get? leads { lead-id: lead-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set leads
      { lead-id: lead-id }
      (merge lead { stage: new-stage })
    )
    (ok true)
  )
)

(define-public (record-conversion (lead-id uint) (conversion-value uint))
  (let
    (
      (lead (unwrap! (map-get? leads { lead-id: lead-id }) err-not-found))
      (campaign-id (get campaign-id lead))
      (analytics (unwrap! (map-get? campaign-analytics { campaign-id: campaign-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set conversions
      { lead-id: lead-id }
      {
        converted: true,
        conversion-value: conversion-value,
        converted-at: stacks-block-height
      }
    )
    (map-set campaign-analytics
      { campaign-id: campaign-id }
      (merge analytics {
        total-conversions: (+ (get total-conversions analytics) u1),
        total-revenue: (+ (get total-revenue analytics) conversion-value),
        last-updated: stacks-block-height
      })
    )
    (map-set leads
      { lead-id: lead-id }
      (merge lead { stage: "converted" })
    )
    (ok true)
  )
)

(define-public (end-campaign (campaign-id uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set campaigns
      { campaign-id: campaign-id }
      (merge campaign {
        status: "ended",
        ended-at: (some stacks-block-height)
      })
    )
    (ok true)
  )
)

