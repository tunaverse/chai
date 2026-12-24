;;; Nothing else knows how sessions are kept on the disk, so that it can change.
;;; FROM is a storage, to read what was last committed, or the changes that
;;; call-with-changes gives, to read what this batch has changed as well.
(library (chai engine storage)
  (export
    open-storage close-storage! storage-trouble? migrate!
    call-with-changes call-with-one-change

    stored-session-exists? stored-session-list stored-session stored-children unfinished-sessions
    insert-session! describe-session! copy-branch! delete-stored-session!

    stored-n stored-id stored-parent stored-type stored-version stored-time stored-body
    stored-mark
    stored-records stored-session-facts stored-path stored-record stored-record-at stored-request
    last-joint-number stored-last-number insert-record! insert-imported-record!

    request-that-took result-of-call record-of-turn shared-number changed-after? tree-rows

    files-used-only-by file-used? give-back-pages!
    stored-meta set-stored-meta!)
  (import (chezscheme) (sqlite) (chai engine errors) (chai engine system) (chai engine records))

  (define-record-type storage (nongenerative) (sealed #t)
    (fields path writer mutex (mutable readers) (mutable closed?)))

  (define first-schema "
    CREATE TABLE meta(key TEXT PRIMARY KEY, value TEXT NOT NULL) STRICT, WITHOUT ROWID;
    CREATE TABLE session(
      id TEXT PRIMARY KEY,
      created INTEGER NOT NULL,
      active INTEGER NOT NULL,
      parent TEXT,
      about TEXT NOT NULL) STRICT, WITHOUT ROWID;
    CREATE INDEX session_active ON session(active, id);
    CREATE INDEX session_parent ON session(parent) WHERE parent IS NOT NULL;
    CREATE TABLE record(
      session TEXT NOT NULL,
      n INTEGER NOT NULL,
      id TEXT NOT NULL,
      parent TEXT,
      type TEXT NOT NULL,
      version INTEGER NOT NULL,
      unknown TEXT NOT NULL CHECK(unknown IN ('ignore', 'stop')),
      time INTEGER NOT NULL,
      request TEXT,
      body TEXT NOT NULL) STRICT;
    CREATE UNIQUE INDEX record_n ON record(session, n);
    CREATE UNIQUE INDEX record_id ON record(session, id);
    CREATE UNIQUE INDEX record_request ON record(session, request) WHERE request IS NOT NULL;
    CREATE TABLE file_use(
      name TEXT NOT NULL,
      session TEXT NOT NULL,
      record TEXT NOT NULL,
      PRIMARY KEY(name, session, record)) STRICT, WITHOUT ROWID;
    CREATE INDEX file_use_session ON file_use(session);
    INSERT INTO meta VALUES ('made', unixepoch());")

  ;; Each takes the database from the version that is its place here to the
  ;; next.
  (define migrations
    (list (lambda (connection) (sqlite-execute-script connection first-schema))))

  (define (schema-version connection) (sqlite-value connection "PRAGMA user_version"))

  (define (check-version connection newest)
    (let ([version (schema-version connection)])
      (when (> version newest)
        (errorf 'open-storage "the database is version ~a, newer than this program's ~a" version
          newest))
      (when (and (= version 0) (> (sqlite-value connection "SELECT count(*) FROM sqlite_schema") 0))
        (error 'open-storage "the database holds something else"))
      version))

  ;; Nothing is written when there is nothing to do, as the disk may be full.
  (define (migrate! connection steps)
    (when (< (check-version connection (length steps)) (length steps))
      (sqlite-call-with-transaction connection
        (lambda ()
          (let ([version (check-version connection (length steps))])
            (for-each (lambda (step) (step connection)) (list-tail steps version))
            (sqlite-execute-script connection (format "PRAGMA user_version = ~a" (length steps)))))
        'immediate)))

  (define (open-connection path)
    (let ([connection (sqlite-open path)])
      (sqlite-set-busy-timeout! connection 5000)
      connection))

  (define (open-storage path)
    (let ([connection (open-connection path)])
      (guard (c [#t
                 (sqlite-close connection)
                 (if (and (sqlite-error? c)
                          (or (not (storage-trouble? c)) (= (primary-code c) corrupt)))
                     (errorf 'open-storage "~a cannot be read, and is left as it is: ~a" path
                       (condition-text c))
                     (raise c))])
        ;; This must come before the first table, and before the journal mode,
        ;; which writes the file's first page.
        (when (= (check-version connection (length migrations)) 0)
          (sqlite-execute connection "PRAGMA auto_vacuum = INCREMENTAL"))
        (sqlite-value connection "PRAGMA journal_mode = WAL")
        (sqlite-execute connection "PRAGMA synchronous = FULL")
        (sqlite-value connection "PRAGMA secure_delete = ON")
        (migrate! connection migrations))
      (make-storage path connection (make-mutex) '() #f)))

  (define (close-storage! storage)
    (for-each sqlite-close
      (with-mutex (storage-mutex storage)
        (let ([idle (storage-readers storage)])
          (storage-closed?-set! storage #t)
          (storage-readers-set! storage '())
          (cons (storage-writer storage) idle)))))

  (define (take-reader! storage)
    (or (with-mutex (storage-mutex storage)
          (when (storage-closed? storage) (refuse 'closed "Chai is closed"))
          (let ([idle (storage-readers storage)])
            (and (pair? idle) (begin (storage-readers-set! storage (cdr idle)) (car idle)))))
        (open-connection (storage-path storage))))

  (define (return-reader! storage connection)
    (unless (with-mutex (storage-mutex storage)
              (and (not (storage-closed? storage))
                   (begin (storage-readers-set! storage (cons connection (storage-readers storage)))
                          #t)))
      (sqlite-close connection)))

  ;; A connection reads one snapshot for as long as any of its queries is
  ;; unfinished, so two threads that shared one could miss a committed record.
  (define (rows from sql . arguments)
    (guard (c [(and (sqlite-error? c) (= (primary-code c) wrong))
               (refuse 'unreadable (format "a record cannot be read: ~a" (condition-text c)))])
      (rows-of from sql arguments)))
  (define (rows-of from sql arguments)
    (if (storage? from)
        (let ([connection (take-reader! from)])
          (guard (c [#t (sqlite-close connection) (raise c)])
            (let ([found (apply sqlite-rows connection sql arguments)])
              (return-reader! from connection)
              found)))
        (apply sqlite-rows from sql arguments)))

  (define (first-row from sql . arguments)
    (let ([found (apply rows from sql arguments)]) (and (pair? found) (car found))))
  (define (first-value from sql . arguments)
    (let ([row (apply first-row from sql arguments)]) (and row (vector-ref row 0))))

  ;; What a query that is known to work gives when JSON in a record is not.
  (define wrong 1)
  (define busy 5) (define read-only 8) (define failed-disk 10) (define corrupt 11) (define full 13)
  (define cannot-open 14)

  ;; The disk's state, which may pass, not the fault of what was saved.
  (define (storage-trouble? c)
    (and (sqlite-error? c)
         (memv (primary-code c) (list busy read-only failed-disk corrupt full cannot-open))
         #t))
  (define (primary-code c) (fxlogand (sqlite-error-code c) 255))

  (define (call-with-changes storage procedure)
    (let ([connection (storage-writer storage)])
      (sqlite-call-with-transaction connection (lambda () (procedure connection)) 'immediate)))

  (define (call-with-one-change changes thunk) (sqlite-call-with-transaction changes thunk))

  (define (stored-session-exists? from session)
    (and (first-row from "SELECT 1 FROM session WHERE id = ?" session) #t))

  ;; Each #(ID CREATED ACTIVE PARENT ABOUT), the last active first, after the one
  ;; that was active at ACTIVE and has the id ID, unless ACTIVE is #f; and only
  ;; those that have the text SEARCH in their name, their folder or what was
  ;; said, unless it is #f. Its parts are read only where the record's text,
  ;; in which JSON writes some characters otherwise, has its longest plain part.
  (define (stored-session-list from limit active id search)
    (rows from
      "SELECT id, created, active, parent, about FROM session s
       WHERE (?2 IS NULL OR (active, id) < (?2, ?3))
         AND (?4 IS NULL OR json_extract(about, '$.name') LIKE ?4 ESCAPE '\\'
           OR json_extract(about, '$.folder') LIKE ?4 ESCAPE '\\'
           OR EXISTS (SELECT 1 FROM record r
                JOIN json_each(CASE WHEN r.body LIKE ?5 ESCAPE '\\' AND json_valid(r.body) THEN r.body ELSE '{}' END,
                  CASE r.type WHEN 'message' THEN '$.reply.parts' ELSE '$.parts' END) p
                WHERE r.session = s.id AND r.type IN ('user-message', 'message')
                  AND json_extract(p.value, '$.text') LIKE ?4 ESCAPE '\\'))
       ORDER BY active DESC, id DESC LIMIT ?1"
      limit active id (and search (like search)) (and search (like (longest-plain search)))))

  (define (like text)
    (call-with-string-output-port
      (lambda (out)
        (put-char out #\%)
        (string-for-each
          (lambda (c)
            (when (memv c '(#\% #\_ #\\)) (put-char out #\\))
            (put-char out c))
          text)
        (put-char out #\%))))

  (define (longest-plain text)
    (define n (string-length text))
    (define (plain? c) (or (char-alphabetic? c) (char-numeric? c) (char=? c #\space)))
    (let loop ([i 0] [from 0] [best ""])
      (define (better) (if (> (- i from) (string-length best)) (substring text from i) best))
      (cond
        [(= i n) (better)]
        [(plain? (string-ref text i)) (loop (+ i 1) from best)]
        [else (loop (+ i 1) (+ i 1) (better))])))

  (define (stored-session from session)
    (first-row from "SELECT id, created, active, parent, about FROM session WHERE id = ?" session))

  (define (stored-children from session)
    (map (lambda (row) (vector-ref row 0))
      (rows from "SELECT id FROM session WHERE parent = ?" session)))

  ;; Without reading the rest of a session whose last record leaves nothing
  ;; to do. A label or a notice can come at any moment, so it says nothing of that. One
  ;; whose last record is no JSON is among them, as nothing is known of it.
  (define (unfinished-sessions from)
    (map (lambda (row) (vector-ref row 0))
      (rows from
        "SELECT s.id FROM session s
         JOIN record r ON r.session = s.id AND r.n =
           (SELECT n FROM record WHERE session = s.id AND type NOT IN ('label', 'notice', 'usage')
              ORDER BY n DESC LIMIT 1)
         WHERE NOT (r.type = 'created'
           OR (r.type IN ('turn-ended', 'moved', 'forked')
             AND CASE WHEN json_valid(r.body)
               THEN json_extract(r.body, '$.waiting') || json_extract(r.body, '$.running') END IS '[][]'))")))

  (define (insert-session! changes session time)
    (sqlite-execute changes "INSERT INTO session(id, created, active, about) VALUES (?1, ?2, ?2, '{}')"
      session time))

  ;; For the list of sessions, which would otherwise read all of each.
  (define (describe-session! changes session time parent about)
    (sqlite-execute changes
      "UPDATE session SET active = ?2, parent = ?3, about = ?4 WHERE id = ?1" session time parent
      about))

  ;; Copies to the session TO the branch that ends at the record AT, what its
  ;; requests took, its labels, and the settings and tools of today. The ids
  ;; stay, the numbers begin again. Messages that no request took are not
  ;; copied, so neither is what names them: the one whose place another took,
  ;; and those that an answer gave back.
  (define (copy-branch! changes from at to)
    (sqlite-execute changes
      "WITH RECURSIVE path(n, parent) AS (
         SELECT n, parent FROM record WHERE session = ?2 AND id = ?3
         UNION ALL
         SELECT r.n, r.parent FROM path p JOIN record r ON r.session = ?2 AND r.id = p.parent),
       taken(id) AS (
         SELECT t.value FROM path JOIN record r ON r.session = ?2 AND r.n = path.n
           JOIN json_each(r.body, '$.takes') t WHERE r.type = 'model-started'),
       copied AS (
         SELECT * FROM record WHERE session = ?2
           AND (n IN (SELECT n FROM path) OR type IN ('settings', 'tools-offered')
             OR (type = 'user-message' AND id IN (SELECT id FROM taken))))
       INSERT INTO record
         SELECT ?1, row_number() OVER (ORDER BY n), id, parent, type, version, unknown, time, NULL,
           CASE WHEN type IN ('user-message', 'answer') THEN json_remove(body, '$.replaces', '$.messages')
             ELSE body END FROM (
           SELECT * FROM copied
           UNION ALL
           SELECT * FROM record WHERE session = ?2 AND type = 'label'
             AND json_extract(body, '$.on') IN (SELECT id FROM copied))"
      to from at)
    (sqlite-execute changes
      "INSERT INTO file_use SELECT name, ?1, record FROM file_use
       WHERE session = ?2 AND record IN (SELECT id FROM record WHERE session = ?1)"
      to from))

  (define (delete-stored-session! changes session)
    (for-each (lambda (sql) (sqlite-execute changes sql session))
      '("DELETE FROM file_use WHERE session = ?" "DELETE FROM record WHERE session = ?"
        "DELETE FROM session WHERE id = ?")))

  (define-syntax define-columns
    (syntax-rules ()
      [(_ [name place] ...) (begin (define (name row) (vector-ref row place)) ...)]))
  (define-columns [stored-n 0] [stored-id 1] [stored-parent 2] [stored-type 3] [stored-version 4]
    [stored-time 5] [stored-body 6] [stored-mark 7])
  (define columns "r.n, r.id, r.parent, r.type, r.version, r.time, r.body, r.unknown")

  (define (stored-records from session after limit)
    (rows from
      (string-append "SELECT " columns " FROM record r WHERE session = ? AND n > ? ORDER BY n LIMIT ?")
      session after limit))

  ;; Those before number TO, of whose bodies only what matters on every
  ;; branch is left, as parsing the rest is most of the work of reading a
  ;; long session.
  (define (stored-session-facts from session to)
    (rows from
      "SELECT n, id, parent, type, version, time,
         CASE WHEN type IN ('tool-started', 'instruction', 'tools-changed', 'effort-changed',
                            'hidden', 'vendor-data-cut', 'plugin-data') THEN '{}'
              WHEN NOT json_valid(body) THEN body
              WHEN type IN ('message', 'message-abandoned')
                THEN json_object('reply', json_object('usage', json_extract(body, '$.reply.usage'),
                                                      'cost', json_extract(body, '$.reply.cost')))
              WHEN type IN ('context-opened', 'moved')
                THEN json_object('usage', json_extract(body, '$.usage'), 'cost', json_extract(body, '$.cost'))
              WHEN type = 'tool-result'
                THEN json_object('call', json_extract(body, '$.call'), 'name', json_extract(body, '$.name'),
                                 'outcome', json_extract(body, '$.outcome'),
                                 'work', json_extract(body, '$.work'), 'child', json_extract(body, '$.child'),
                                 'spent', json_extract(body, '$.spent'))
              WHEN type = 'work-told'
                THEN json_object('work', json_extract(body, '$.work'), 'news', json_extract(body, '$.news'))
              WHEN type = 'work-ended'
                THEN json_object('work', json_extract(body, '$.work'), 'outcome', json_extract(body, '$.outcome'),
                                 'spent', json_extract(body, '$.spent'))
              ELSE body END,
         unknown
       FROM record WHERE session = ? AND n < ? ORDER BY n"
      session to))

  ;; The LIMIT last records, or all when it is -1, of the path to the record
  ;; ID, the first of them first.
  (define (stored-path from session id limit)
    (rows from
      (string-append
        "WITH RECURSIVE path(n, parent) AS (
           SELECT n, parent FROM record WHERE session = ?1 AND id = ?2
           UNION ALL
           SELECT r.n, r.parent FROM path p JOIN record r ON r.session = ?1 AND r.id = p.parent
           LIMIT ?3)
         SELECT " columns " FROM path JOIN record r ON r.session = ?1 AND r.n = path.n ORDER BY r.n")
      session id limit))

  (define (stored-record from session id)
    (first-row from (string-append "SELECT " columns " FROM record r WHERE session = ? AND id = ?")
      session id))
  (define (stored-record-at from session n)
    (first-row from (string-append "SELECT " columns " FROM record r WHERE session = ? AND n = ?")
      session n))
  (define (stored-request from session request)
    (first-row from (string-append "SELECT " columns " FROM record r WHERE session = ? AND request = ?")
      session request))

  (define (last-joint-number from session)
    (or (first-value from
          "SELECT max(n) FROM record WHERE session = ? AND type IN ('moved', 'forked')" session)
        1))

  (define (stored-last-number from session)
    (or (first-value from "SELECT max(n) FROM record WHERE session = ?" session) 0))

  (define (insert-record! changes session n id parent type mark time request body files)
    (insert-row! changes session n id parent type (type-version type) mark time request body files))
  ;; Its type can be one that only a later program knows.
  (define (insert-imported-record! changes session n id parent type version mark time body files)
    (insert-row! changes session n id parent type version mark time #f body files))
  (define (insert-row! changes session n id parent type version mark time request body files)
    (sqlite-execute changes
      "INSERT INTO record(session, n, id, parent, type, version, unknown, time, request, body)
       VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
      session n id parent type version mark time request body)
    (for-each
      (lambda (name)
        (sqlite-execute changes "INSERT OR IGNORE INTO file_use VALUES (?, ?, ?)" name session id))
      files))

  ;; The first request after record N that showed the model a message.
  (define (request-that-took from session message n)
    (first-row from
      (string-append "SELECT " columns " FROM record r
         WHERE session = ?1 AND n > ?2 AND type = 'model-started'
           AND EXISTS (SELECT 1 FROM json_each(r.body, '$.takes') WHERE value = ?3)
         ORDER BY n LIMIT 1")
      session n message))

  (define (result-of-call from session call n)
    (first-row from
      (string-append "SELECT " columns " FROM record r
         WHERE session = ? AND n > ? AND type = 'tool-result' AND json_extract(body, '$.call') = ?
         ORDER BY n LIMIT 1")
      session n call))

  (define (record-of-turn from session turn)
    (first-row from
      (string-append "SELECT " columns " FROM record r
         WHERE session = ? AND type IN ('cancel', 'taken-back') AND json_extract(body, '$.turn') = ?
         ORDER BY n DESC LIMIT 1")
      session turn))

  (define (shared-number from session a b)
    (or (first-value from
          "WITH RECURSIVE a(n, parent) AS (
             SELECT n, parent FROM record WHERE session = ?1 AND id = ?2
             UNION ALL
             SELECT r.n, r.parent FROM a p JOIN record r ON r.session = ?1 AND r.id = p.parent),
           b(n, parent) AS (
             SELECT n, parent FROM record WHERE session = ?1 AND id = ?3
             UNION ALL
             SELECT r.n, r.parent FROM b p JOIN record r ON r.session = ?1 AND r.id = p.parent)
           SELECT max(a.n) FROM a JOIN b ON a.n = b.n"
          session a b)
        0))

  ;; Whether a tool may have changed something after the record ID, or after
  ;; the beginning when it is #f. A fork lacks what was done on the branches
  ;; it did not copy; there, that the model was told of it is the sign.
  (define (changed-after? from session id)
    (and (first-row from
           "SELECT 1 FROM record
            WHERE session = ?1
              AND n > coalesce((SELECT n FROM record WHERE session = ?1 AND id = ?2), 0)
              AND (type IN ('tool-started', 'work-begun')
                OR (type IN ('moved', 'forked') AND json_extract(body, '$.told') IS NOT NULL
                  AND n <= (SELECT max(n) FROM record WHERE session = ?1 AND type = 'forked')))
            LIMIT 1"
           session id)
         #t))

  ;; Each #(ID PARENT TYPE TIME TEXT MORE) of the first THROUGH records. TEXT
  ;; and MORE are, by type: what was said; what was said and the tools called;
  ;; the messages taken; the tool and the outcome; why it was opened; the
  ;; summary; the record and its label; else a name or a text of it, and what
  ;; the request or the turn was for.
  (define (tree-rows from session through)
    (rows from
      "SELECT id, parent, type, time,
         CASE type
           WHEN 'user-message' THEN substr(coalesce(json_extract(body, '$.typed'), (
             SELECT json_extract(value, '$.text') FROM json_each(body, '$.parts')
             WHERE json_extract(value, '$.type') = 'text' LIMIT 1)), 1, 200)
           WHEN 'message' THEN (
             SELECT substr(json_extract(value, '$.text'), 1, 200) FROM json_each(body, '$.reply.parts')
             WHERE json_extract(value, '$.type') = 'text' LIMIT 1)
           WHEN 'message-abandoned' THEN CASE WHEN json_extract(body, '$.failure.kind') = 'cancelled' THEN (
             SELECT substr(json_extract(value, '$.text'), 1, 200) FROM json_each(body, '$.reply.parts')
             WHERE json_extract(value, '$.type') = 'text' LIMIT 1) END
           WHEN 'work-told' THEN (
             SELECT substr(json_extract(value, '$.text'), 1, 200) FROM json_each(body, '$.parts') LIMIT 1)
           WHEN 'model-started' THEN json_extract(body, '$.takes')
           WHEN 'tool-result' THEN json_extract(body, '$.name')
           WHEN 'context-opened' THEN json_extract(body, '$.why')
           WHEN 'moved' THEN substr(json_extract(body, '$.summary'), 1, 200)
           WHEN 'label' THEN json_extract(body, '$.on')
           WHEN 'instruction' THEN substr(json_extract(body, '$.text'), 1, 200)
           WHEN 'effort-changed' THEN json_extract(body, '$.effort')
           WHEN 'turn-ended' THEN json_extract(body, '$.reason')
           WHEN 'plugin-data' THEN json_extract(body, '$.name')
           WHEN 'settings' THEN json_extract(body, '$.settings')
           WHEN 'tools-changed' THEN json_object(
             'added', (SELECT json_group_array(json_extract(value, '$.name')) FROM json_each(body, '$.added')),
             'removed', json_extract(body, '$.removed')) END,
         CASE type
           WHEN 'message' THEN (
             SELECT json_group_array(json_object('name', json_extract(value, '$.name'),
                                                 'arguments', substr(json_extract(value, '$.arguments'), 1, 200)))
             FROM json_each(body, '$.reply.parts') WHERE json_extract(value, '$.type') = 'tool-call')
           WHEN 'tool-result' THEN json_extract(body, '$.outcome')
           WHEN 'label' THEN json_extract(body, '$.text')
           ELSE json_extract(body, '$.purpose') END
       FROM record
       WHERE session = ? AND n <= ? AND (parent IS NOT NULL OR type IN ('user-message', 'settings', 'label'))
       ORDER BY n"
      session through))

  (define (files-used-only-by from session)
    (map (lambda (row) (vector-ref row 0))
      (rows from
        "SELECT DISTINCT name FROM file_use u WHERE session = ?1
           AND NOT EXISTS (SELECT 1 FROM file_use o WHERE o.name = u.name AND o.session <> ?1)"
        session)))
  (define (file-used? from name)
    (and (first-row from "SELECT 1 FROM file_use WHERE name = ? LIMIT 1" name) #t))

  (define pages-at-once 2000)

  ;; Some of what deleted sessions took goes back to the disk. #f when there
  ;; is no more.
  (define (give-back-pages! storage)
    (let ([connection (storage-writer storage)])
      (and (> (sqlite-value connection "PRAGMA freelist_count") 0)
           (begin
             (sqlite-rows connection (format "PRAGMA incremental_vacuum(~a)" pages-at-once))
             ;; The file itself shrinks only when its journal is written into
             ;; it. Waiting for readers here would hold up everyone's saves.
             (sqlite-checkpoint connection 'passive)
             #t))))

  (define (stored-meta from key) (first-value from "SELECT value FROM meta WHERE key = ?" key))
  (define (set-stored-meta! changes key value)
    (sqlite-execute changes "INSERT OR REPLACE INTO meta VALUES (?, ?)" key value)))
