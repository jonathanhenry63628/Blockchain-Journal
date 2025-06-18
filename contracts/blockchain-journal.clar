(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ENTRY-NOT-FOUND (err u101))
(define-constant ERR-ENTRY-TOO-LONG (err u102))
(define-constant ERR-ALREADY-EXISTS (err u103))
(define-constant ERR-INVALID-DATE (err u104))

(define-constant MAX-ENTRY-LENGTH u500)

(define-map journal-entries
  { author: principal, date: uint }
  { 
    content: (string-ascii 500),
    timestamp: uint,
    stacks-block-height: uint
  }
)

(define-map user-entry-count principal uint)

(define-map daily-entry-exists { author: principal, date: uint } bool)

(define-data-var total-entries uint u0)

(define-read-only (get-entry (author principal) (date uint))
  (map-get? journal-entries { author: author, date: date })
)

(define-read-only (get-user-entry-count (author principal))
  (default-to u0 (map-get? user-entry-count author))
)

(define-read-only (get-total-entries)
  (var-get total-entries)
)

(define-read-only (has-entry-for-date (author principal) (date uint))
  (default-to false (map-get? daily-entry-exists { author: author, date: date }))
)

(define-read-only (get-entry-content (author principal) (date uint))
  (match (get-entry author date)
    entry (some (get content entry))
    none
  )
)

(define-read-only (get-entry-timestamp (author principal) (date uint))
  (match (get-entry author date)
    entry (some (get timestamp entry))
    none
  )
)

(define-read-only (get-entry-stacks-block-height (author principal) (date uint))
  (match (get-entry author date)
    entry (some (get stacks-block-height entry))
    none
  )
)

(define-private (is-valid-date (date uint))
  (and (>= date u20200101) (<= date u21001231))
)

(define-private (increment-user-count (author principal))
  (let ((current-count (get-user-entry-count author)))
    (map-set user-entry-count author (+ current-count u1))
  )
)

(define-public (create-entry (date uint) (content (string-ascii 500)))
  (let (
    (author tx-sender)
    (entry-key { author: author, date: date })
  )
    (asserts! (is-valid-date date) ERR-INVALID-DATE)
    (asserts! (<= (len content) MAX-ENTRY-LENGTH) ERR-ENTRY-TOO-LONG)
    (asserts! (> (len content) u0) ERR-ENTRY-TOO-LONG)
    (asserts! (not (has-entry-for-date author date)) ERR-ALREADY-EXISTS)
    
    (map-set journal-entries 
      entry-key
      {
        content: content,
        timestamp: stacks-block-height,
        stacks-block-height: stacks-block-height
      }
    )
    
    (map-set daily-entry-exists entry-key true)
    (increment-user-count author)
    (var-set total-entries (+ (var-get total-entries) u1))
    
    (ok true)
  )
)

(define-public (update-entry (date uint) (new-content (string-ascii 500)))
  (let (
    (author tx-sender)
    (entry-key { author: author, date: date })
  )
    (asserts! (is-valid-date date) ERR-INVALID-DATE)
    (asserts! (<= (len new-content) MAX-ENTRY-LENGTH) ERR-ENTRY-TOO-LONG)
    (asserts! (> (len new-content) u0) ERR-ENTRY-TOO-LONG)
    (asserts! (has-entry-for-date author date) ERR-ENTRY-NOT-FOUND)
    
    (match (get-entry author date)
      existing-entry
      (begin
        (map-set journal-entries 
          entry-key
          {
            content: new-content,
            timestamp: stacks-block-height,
            stacks-block-height: stacks-block-height
          }
        )
        (ok true)
      )
      ERR-ENTRY-NOT-FOUND
    )
  )
)

(define-public (delete-entry (date uint))
  (let (
    (author tx-sender)
    (entry-key { author: author, date: date })
  )
    (asserts! (has-entry-for-date author date) ERR-ENTRY-NOT-FOUND)
    
    (map-delete journal-entries entry-key)
    (map-delete daily-entry-exists entry-key)
    
    (let ((current-count (get-user-entry-count author)))
      (if (> current-count u0)
        (map-set user-entry-count author (- current-count u1))
        true
      )
    )
    
    (let ((current-total (var-get total-entries)))
      (if (> current-total u0)
        (var-set total-entries (- current-total u1))
        true
      )
    )
    
    (ok true)
  )
)

(define-read-only (get-entries-in-range (author principal) (start-date uint) (end-date uint))
  (let (
    (entries (list))
  )
    (if (and (is-valid-date start-date) (is-valid-date end-date) (<= start-date end-date))
      (ok entries)
      ERR-INVALID-DATE
    )
  )
)

(define-read-only (get-user-stats (author principal))
  (let (
    (entry-count (get-user-entry-count author))
  )
    {
      total-entries: entry-count,
      author: author
    }
  )
)

(define-read-only (get-global-stats)
  {
    total-entries: (var-get total-entries),
    current-block: stacks-block-height
  }
)