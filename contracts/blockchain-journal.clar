(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ENTRY-NOT-FOUND (err u101))
(define-constant ERR-ENTRY-TOO-LONG (err u102))
(define-constant ERR-ALREADY-EXISTS (err u103))
(define-constant ERR-INVALID-DATE (err u104))
(define-constant ERR-PERMISSION-DENIED (err u105))
(define-constant ERR-INVALID-TAG (err u106))

(define-constant MAX-ENTRY-LENGTH u500)
(define-constant MAX-TAG-LENGTH u20)
(define-constant MAX-TAGS-PER-ENTRY u10)

(define-map journal-entries
  { author: principal, date: uint }
  { 
    content: (string-ascii 500),
    timestamp: uint,
    stacks-block-height: uint,
    is-private: bool,
    tags: (list 10 (string-ascii 20))
  }
)

(define-map user-entry-count principal uint)

(define-map daily-entry-exists { author: principal, date: uint } bool)

(define-map entry-permissions { author: principal, date: uint, viewer: principal } bool)

(define-map user-tags { author: principal, tag: (string-ascii 20) } bool)

(define-map user-streaks principal {
  current-streak: uint,
  longest-streak: uint, 
  last-entry-date: uint,
  total-days: uint
})

(define-data-var total-entries uint u0)

(define-read-only (get-entry (author principal) (date uint))
  (let (
    (entry-data (map-get? journal-entries { author: author, date: date }))
  )
    (match entry-data
      entry
      (if (or 
            (is-eq tx-sender author)
            (not (get is-private entry))
            (can-view-entry author date tx-sender))
        (some entry)
        none)
      none
    )
  )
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

(define-read-only (can-view-entry (author principal) (date uint) (viewer principal))
  (default-to false (map-get? entry-permissions { author: author, date: date, viewer: viewer }))
)

(define-read-only (is-valid-tag (tag (string-ascii 20)))
  (and 
    (> (len tag) u0)
    (<= (len tag) MAX-TAG-LENGTH)
  )
)

(define-read-only (get-entry-tags (author principal) (date uint))
  (match (get-entry author date)
    entry (some (get tags entry))
    none
  )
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

(define-private (validate-tags (tags (list 10 (string-ascii 20))))
  (if (<= (len tags) MAX-TAGS-PER-ENTRY)
    (fold check-tag-validity tags true)
    false
  )
)

(define-private (check-tag-validity (tag (string-ascii 20)) (prev-valid bool))
  (and prev-valid (is-valid-tag tag))
)

(define-private (store-user-tags (author principal) (tags (list 10 (string-ascii 20))))
  (fold store-single-tag tags true)
)

(define-private (store-single-tag (tag (string-ascii 20)) (prev bool))
  (begin
    (map-set user-tags { author: tx-sender, tag: tag } true)
    prev
  )
)

(define-public (create-entry (date uint) (content (string-ascii 500)) (is-private bool) (tags (list 10 (string-ascii 20))))
  (let (
    (author tx-sender)
    (entry-key { author: author, date: date })
  )
    (asserts! (is-valid-date date) ERR-INVALID-DATE)
    (asserts! (<= (len content) MAX-ENTRY-LENGTH) ERR-ENTRY-TOO-LONG)
    (asserts! (> (len content) u0) ERR-ENTRY-TOO-LONG)
    (asserts! (not (has-entry-for-date author date)) ERR-ALREADY-EXISTS)
    (asserts! (validate-tags tags) ERR-INVALID-TAG)
    
    (map-set journal-entries 
      entry-key
      {
        content: content,
        timestamp: stacks-block-height,
        stacks-block-height: stacks-block-height,
        is-private: is-private,
        tags: tags
      }
    )
    
    (map-set daily-entry-exists entry-key true)
    (store-user-tags author tags)
    (increment-user-count author)
    (var-set total-entries (+ (var-get total-entries) u1))
    (update-streak author date)
    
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
    
    (match (map-get? journal-entries entry-key)
      existing-entry
      (begin
        (map-set journal-entries 
          entry-key
          {
            content: new-content,
            timestamp: stacks-block-height,
            stacks-block-height: stacks-block-height,
            is-private: (get is-private existing-entry),
            tags: (get tags existing-entry)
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
    
    (let (
      (streak-data (get-user-streak author))
      (current-streak (get current-streak streak-data))
      (longest-streak (get longest-streak streak-data))
      (total-days (get total-days streak-data))
    )
      (if (> total-days u0)
        (map-set user-streaks author {
          current-streak: u0,
          longest-streak: longest-streak,
          last-entry-date: u0,
          total-days: (- total-days u1)
        })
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

(define-public (grant-view-permission (date uint) (viewer principal))
  (let (
    (author tx-sender)
    (entry-key { author: author, date: date })
    (permission-key { author: author, date: date, viewer: viewer })
  )
    (asserts! (has-entry-for-date author date) ERR-ENTRY-NOT-FOUND)
    (asserts! (not (is-eq author viewer)) ERR-NOT-AUTHORIZED)
    
    (map-set entry-permissions permission-key true)
    (ok true)
  )
)

(define-public (revoke-view-permission (date uint) (viewer principal))
  (let (
    (author tx-sender)
    (permission-key { author: author, date: date, viewer: viewer })
  )
    (asserts! (has-entry-for-date author date) ERR-ENTRY-NOT-FOUND)
    (asserts! (not (is-eq author viewer)) ERR-NOT-AUTHORIZED)
    
    (map-delete entry-permissions permission-key)
    (ok true)
  )
)

(define-public (toggle-entry-privacy (date uint))
  (let (
    (author tx-sender)
    (entry-key { author: author, date: date })
  )
    (asserts! (has-entry-for-date author date) ERR-ENTRY-NOT-FOUND)
    
    (match (map-get? journal-entries entry-key)
      existing-entry
      (begin
        (map-set journal-entries 
          entry-key
          {
            content: (get content existing-entry),
            timestamp: (get timestamp existing-entry),
            stacks-block-height: (get stacks-block-height existing-entry),
            is-private: (not (get is-private existing-entry)),
            tags: (get tags existing-entry)
          }
        )
        (ok (not (get is-private existing-entry)))
      )
      ERR-ENTRY-NOT-FOUND
    )
  )
)

(define-public (update-entry-tags (date uint) (new-tags (list 10 (string-ascii 20))))
  (let (
    (author tx-sender)
    (entry-key { author: author, date: date })
  )
    (asserts! (has-entry-for-date author date) ERR-ENTRY-NOT-FOUND)
    (asserts! (validate-tags new-tags) ERR-INVALID-TAG)
    
    (match (map-get? journal-entries entry-key)
      existing-entry
      (begin
        (map-set journal-entries 
          entry-key
          {
            content: (get content existing-entry),
            timestamp: (get timestamp existing-entry),
            stacks-block-height: (get stacks-block-height existing-entry),
            is-private: (get is-private existing-entry),
            tags: new-tags
          }
        )
        (store-user-tags author new-tags)
        (ok true)
      )
      ERR-ENTRY-NOT-FOUND
    )
  )
)

(define-read-only (get-user-tags (author principal))
  (let ((user-tag-list (list)))
    user-tag-list
  )
)

(define-read-only (has-tag (author principal) (tag (string-ascii 20)))
  (default-to false (map-get? user-tags { author: author, tag: tag }))
)

(define-read-only (get-user-streak (author principal))
  (default-to 
    { current-streak: u0, longest-streak: u0, last-entry-date: u0, total-days: u0 }
    (map-get? user-streaks author)
  )
)

(define-read-only (is-consecutive-day (last-date uint) (current-date uint))
  (is-eq (+ last-date u1) current-date)
)

(define-private (update-streak (author principal) (entry-date uint))
  (let (
    (current-streak-data (get-user-streak author))
    (last-date (get last-entry-date current-streak-data))
    (current-streak (get current-streak current-streak-data))
    (longest-streak (get longest-streak current-streak-data))
    (total-days (get total-days current-streak-data))
  )
    (let (
      (new-current-streak 
        (if (is-eq last-date u0)
          u1
          (if (is-consecutive-day last-date entry-date)
            (+ current-streak u1)
            u1
          )
        )
      )
      (new-longest-streak 
        (if (> new-current-streak longest-streak)
          new-current-streak
          longest-streak
        )
      )
      (new-total-days (+ total-days u1))
    )
      (map-set user-streaks author {
        current-streak: new-current-streak,
        longest-streak: new-longest-streak,
        last-entry-date: entry-date,
        total-days: new-total-days
      })
    )
  )
)

(define-read-only (get-streak-achievements (author principal))
  (let (
    (streak-data (get-user-streak author))
    (current-streak (get current-streak streak-data))
    (longest-streak (get longest-streak streak-data))
    (total-days (get total-days streak-data))
  )
    {
      current-streak: current-streak,
      longest-streak: longest-streak,
      total-days: total-days,
      is-fire-streak: (>= current-streak u7),
      is-champion: (>= longest-streak u30),
      is-veteran: (>= total-days u100)
    }
  )
)