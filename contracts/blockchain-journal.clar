(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ENTRY-NOT-FOUND (err u101))
(define-constant ERR-ENTRY-TOO-LONG (err u102))
(define-constant ERR-ALREADY-EXISTS (err u103))
(define-constant ERR-INVALID-DATE (err u104))
(define-constant ERR-PERMISSION-DENIED (err u105))
(define-constant ERR-INVALID-TAG (err u106))
(define-constant ERR-INVALID-MOOD (err u107))
(define-constant ERR-ALREADY-BOOKMARKED (err u108))
(define-constant ERR-NOT-BOOKMARKED (err u109))

(define-constant MAX-ENTRY-LENGTH u500)
(define-constant MAX-TAG-LENGTH u20)
(define-constant MAX-TAGS-PER-ENTRY u10)

(define-constant MOOD-HAPPY u1)
(define-constant MOOD-SAD u2)
(define-constant MOOD-ANXIOUS u3)
(define-constant MOOD-CALM u4)
(define-constant MOOD-ENERGETIC u5)
(define-constant MOOD-TIRED u6)
(define-constant MOOD-ANGRY u7)
(define-constant MOOD-GRATEFUL u8)
(define-constant MOOD-NEUTRAL u9)

(define-map journal-entries
  { author: principal, date: uint }
  { 
    content: (string-ascii 500),
    timestamp: uint,
    stacks-block-height: uint,
    is-private: bool,
    tags: (list 10 (string-ascii 20)),
    mood: uint,
    energy-level: uint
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

(define-map mood-statistics principal {
  total-happy: uint,
  total-sad: uint,
  total-anxious: uint,
  total-calm: uint,
  total-energetic: uint,
  total-tired: uint,
  total-angry: uint,
  total-grateful: uint,
  total-neutral: uint
})

(define-map entry-bookmarks { viewer: principal, author: principal, date: uint } bool)
(define-map entry-bookmark-counts { author: principal, date: uint } uint)
(define-map user-bookmark-count principal uint)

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

(define-read-only (is-valid-mood (mood uint))
  (and (>= mood u1) (<= mood u9))
)

(define-read-only (is-valid-energy-level (energy uint))
  (and (>= energy u1) (<= energy u10))
)

(define-read-only (get-entry-tags (author principal) (date uint))
  (match (get-entry author date)
    entry (some (get tags entry))
    none
  )
)

(define-read-only (get-entry-mood (author principal) (date uint))
  (match (get-entry author date)
    entry (some (get mood entry))
    none
  )
)

(define-read-only (get-entry-energy (author principal) (date uint))
  (match (get-entry author date)
    entry (some (get energy-level entry))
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

(define-private (update-mood-stats (author principal) (mood uint))
  (let (
    (current-stats (default-to 
      { total-happy: u0, total-sad: u0, total-anxious: u0, total-calm: u0, 
        total-energetic: u0, total-tired: u0, total-angry: u0, total-grateful: u0, total-neutral: u0 }
      (map-get? mood-statistics author)
    ))
  )
    (map-set mood-statistics author
      (if (is-eq mood MOOD-HAPPY)
        (merge current-stats { total-happy: (+ (get total-happy current-stats) u1) })
        (if (is-eq mood MOOD-SAD)
          (merge current-stats { total-sad: (+ (get total-sad current-stats) u1) })
          (if (is-eq mood MOOD-ANXIOUS)
            (merge current-stats { total-anxious: (+ (get total-anxious current-stats) u1) })
            (if (is-eq mood MOOD-CALM)
              (merge current-stats { total-calm: (+ (get total-calm current-stats) u1) })
              (if (is-eq mood MOOD-ENERGETIC)
                (merge current-stats { total-energetic: (+ (get total-energetic current-stats) u1) })
                (if (is-eq mood MOOD-TIRED)
                  (merge current-stats { total-tired: (+ (get total-tired current-stats) u1) })
                  (if (is-eq mood MOOD-ANGRY)
                    (merge current-stats { total-angry: (+ (get total-angry current-stats) u1) })
                    (if (is-eq mood MOOD-GRATEFUL)
                      (merge current-stats { total-grateful: (+ (get total-grateful current-stats) u1) })
                      (merge current-stats { total-neutral: (+ (get total-neutral current-stats) u1) })
                    )
                  )
                )
              )
            )
          )
        )
      )
    )
  )
)

(define-public (create-entry (date uint) (content (string-ascii 500)) (is-private bool) (tags (list 10 (string-ascii 20))) (mood uint) (energy-level uint))
  (let (
    (author tx-sender)
    (entry-key { author: author, date: date })
  )
    (asserts! (is-valid-date date) ERR-INVALID-DATE)
    (asserts! (<= (len content) MAX-ENTRY-LENGTH) ERR-ENTRY-TOO-LONG)
    (asserts! (> (len content) u0) ERR-ENTRY-TOO-LONG)
    (asserts! (not (has-entry-for-date author date)) ERR-ALREADY-EXISTS)
    (asserts! (validate-tags tags) ERR-INVALID-TAG)
    (asserts! (is-valid-mood mood) ERR-INVALID-MOOD)
    (asserts! (is-valid-energy-level energy-level) ERR-INVALID-MOOD)
    
    (map-set journal-entries 
      entry-key
      {
        content: content,
        timestamp: stacks-block-height,
        stacks-block-height: stacks-block-height,
        is-private: is-private,
        tags: tags,
        mood: mood,
        energy-level: energy-level
      }
    )
    
    (map-set daily-entry-exists entry-key true)
    (store-user-tags author tags)
    (increment-user-count author)
    (var-set total-entries (+ (var-get total-entries) u1))
    (update-streak author date)
    (update-mood-stats author mood)
    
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
            tags: (get tags existing-entry),
            mood: (get mood existing-entry),
            energy-level: (get energy-level existing-entry)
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

(define-read-only (get-bookmark-count (author principal) (date uint))
  (default-to u0 (map-get? entry-bookmark-counts { author: author, date: date }))
)

(define-read-only (get-user-bookmark-count (viewer principal))
  (default-to u0 (map-get? user-bookmark-count viewer))
)

(define-read-only (has-bookmark (viewer principal) (author principal) (date uint))
  (default-to false (map-get? entry-bookmarks { viewer: viewer, author: author, date: date }))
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
            tags: (get tags existing-entry),
            mood: (get mood existing-entry),
            energy-level: (get energy-level existing-entry)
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
            tags: new-tags,
            mood: (get mood existing-entry),
            energy-level: (get energy-level existing-entry)
          }
        )
        (store-user-tags author new-tags)
        (ok true)
      )
      ERR-ENTRY-NOT-FOUND
    )
  )
)

(define-public (bookmark-entry (author principal) (date uint))
  (let (
    (viewer tx-sender)
    (entry-key { author: author, date: date })
    (bookmark-key { viewer: viewer, author: author, date: date })
  )
    (asserts! (has-entry-for-date author date) ERR-ENTRY-NOT-FOUND)
    (let ((entry (unwrap! (map-get? journal-entries entry-key) ERR-ENTRY-NOT-FOUND)))
      (asserts! (or (is-eq viewer author) (not (get is-private entry)) (can-view-entry author date viewer)) ERR-PERMISSION-DENIED)
    )
    (asserts! (not (has-bookmark viewer author date)) ERR-ALREADY-BOOKMARKED)
    (map-set entry-bookmarks bookmark-key true)
    (let ((current-entry-count (get-bookmark-count author date)))
      (map-set entry-bookmark-counts entry-key (+ current-entry-count u1))
    )
    (let ((current-user-count (get-user-bookmark-count viewer)))
      (map-set user-bookmark-count viewer (+ current-user-count u1))
    )
    (ok true)
  )
)

(define-public (unbookmark-entry (author principal) (date uint))
  (let (
    (viewer tx-sender)
    (entry-key { author: author, date: date })
    (bookmark-key { viewer: viewer, author: author, date: date })
  )
    (asserts! (has-bookmark viewer author date) ERR-NOT-BOOKMARKED)
    (map-delete entry-bookmarks bookmark-key)
    (let ((current-entry-count (get-bookmark-count author date)))
      (if (> current-entry-count u0)
        (map-set entry-bookmark-counts entry-key (- current-entry-count u1))
        true
      )
    )
    (let ((current-user-count (get-user-bookmark-count viewer)))
      (if (> current-user-count u0)
        (map-set user-bookmark-count viewer (- current-user-count u1))
        true
      )
    )
    (ok true)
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

(define-public (update-entry-mood (date uint) (new-mood uint) (new-energy uint))
  (let (
    (author tx-sender)
    (entry-key { author: author, date: date })
  )
    (asserts! (has-entry-for-date author date) ERR-ENTRY-NOT-FOUND)
    (asserts! (is-valid-mood new-mood) ERR-INVALID-MOOD)
    (asserts! (is-valid-energy-level new-energy) ERR-INVALID-MOOD)
    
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
            tags: (get tags existing-entry),
            mood: new-mood,
            energy-level: new-energy
          }
        )
        (ok true)
      )
      ERR-ENTRY-NOT-FOUND
    )
  )
)

(define-read-only (get-mood-analytics (author principal))
  (default-to 
    { total-happy: u0, total-sad: u0, total-anxious: u0, total-calm: u0, 
      total-energetic: u0, total-tired: u0, total-angry: u0, total-grateful: u0, total-neutral: u0 }
    (map-get? mood-statistics author)
  )
)

(define-read-only (get-dominant-mood (author principal))
  (let (
    (stats (get-mood-analytics author))
    (happy-count (get total-happy stats))
    (sad-count (get total-sad stats))
    (anxious-count (get total-anxious stats))
    (calm-count (get total-calm stats))
    (energetic-count (get total-energetic stats))
    (tired-count (get total-tired stats))
    (angry-count (get total-angry stats))
    (grateful-count (get total-grateful stats))
    (neutral-count (get total-neutral stats))
  )
    (let (
      (max-count (fold find-max (list happy-count sad-count anxious-count calm-count energetic-count tired-count angry-count grateful-count neutral-count) u0))
    )
      (if (is-eq max-count happy-count) MOOD-HAPPY
        (if (is-eq max-count sad-count) MOOD-SAD
          (if (is-eq max-count anxious-count) MOOD-ANXIOUS
            (if (is-eq max-count calm-count) MOOD-CALM
              (if (is-eq max-count energetic-count) MOOD-ENERGETIC
                (if (is-eq max-count tired-count) MOOD-TIRED
                  (if (is-eq max-count angry-count) MOOD-ANGRY
                    (if (is-eq max-count grateful-count) MOOD-GRATEFUL
                      MOOD-NEUTRAL
                    )
                  )
                )
              )
            )
          )
        )
      )
    )
  )
)

(define-private (find-max (val uint) (current-max uint))
  (if (> val current-max) val current-max)
)
