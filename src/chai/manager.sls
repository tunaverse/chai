(library (chai manager)
  (export load-plugin use-plugin update-plugins! plugin-store plugin-trial)
  (import (except (chezscheme) process) (process) (digest) (host) (chai engine system) (chai engine registry)
    (only (chai engine core) engine-folder) (only (chai engine errors) condition-text))

  ;; #f stands for the folder of the engine that loads the plugin.
  (define plugin-store (make-thread-parameter #f))
  ;; (ADDRESS . COMMIT) of an update that is being tried, or #f.
  (define plugin-trial (make-thread-parameter #f))
  (define (store) (or (plugin-store) (engine-folder (engine-here 'load-plugin))))

  ;;; ---------------------------------------------------------------- Git

  (define not-for-us '("GIT_DIR" "GIT_WORK_TREE" "GIT_INDEX_FILE" "GIT_OBJECT_DIRECTORY" "GIT_NAMESPACE"))

  ;; Nobody is there to type a password.
  (define (git . arguments)
    (let* ([environment (remp (lambda (v) (member (car v) not-for-us)) (environment-variables))]
           [result
            (guard (c [(system-error? c) (error 'use-plugin "git, which this needs, cannot be started")])
              (run-process "git" arguments #f
                (process-options [stdin 'null] [environment (cons '("GIT_TERMINAL_PROMPT" . "0") environment)])))])
      (values (exit-status-success? (process-result-status result)) (first-line (process-result-stdout result))
        (first-line (process-result-stderr result)))))
  (define (first-line bytes)
    (let ([line (call-with-port (open-bytevector-input-port bytes (make-transcoder (utf-8-codec) 'none 'replace)) get-line)])
      (if (eof-object? line) "" line)))

  (define (must-git url . arguments)
    (let-values ([(done? out trouble) (apply git arguments)])
      (unless done? (error 'use-plugin (format "~a: ~a" url trouble)))
      out))
  (define (commit-of repository name)
    (let-values ([(there? out trouble) (git "-C" repository "rev-parse" "--quiet" "--verify" (string-append name "^{commit}"))])
      (and there? out)))
  (define (contains-commit? repository newer older)
    (let-values ([(yes? out trouble) (git "-C" repository "merge-base" "--is-ancestor" older newer)])
      yes?))

  (define (repository-in place) (path-join place "repository"))

  ;; What is cut short is never taken for the whole.
  (define (made! path make!)
    (unless (file-exists? path)
      (let ([new (string-append path ".new")])
        (remove-tree! new)
        (make! new)
        (rename-file new path))))

  ;; Of Chai and of chai update, only one at a time.
  (define (call-with-place place thunk)
    (ensure-folder! place)
    (let ([lock (let loop () (or (lock-file! (path-join place "lock")) (begin (pause! 50) (loop))))])
      (dynamic-wind void thunk (lambda () (close-port lock)))))

  ;; Where the address has its main branch, whatever that is called by now. The
  ;; copy's own HEAD names the one that there was when it was made.
  (define newest "refs/remotes/origin/HEAD")
  ;; The commit of a plugin that no line names one for. It moves when an update
  ;; finds that the plugin loads with the newest.
  (define used "refs/chai/used")

  (define (fetch! url repository)
    (must-git url "-C" repository "fetch" "--quiet" "--prune" "origin" "+refs/heads/*:refs/heads/*" "+refs/tags/*:refs/tags/*"
      (string-append "+HEAD:" newest)))

  (define (cloned url place)
    (define repository (repository-in place))
    (made! repository
      (lambda (new)
        (must-git url "clone" "--quiet" "--bare" "--" url new)
        (fetch! url new)))
    repository)

  (define (files-of url place commit)
    (define repository (cloned url place))
    (let* ([id (or (commit-of repository commit)
                   (begin (fetch! url repository) (commit-of repository commit))
                   (error 'use-plugin (format "~a has no commit ~a" url commit)))]
           [files (path-join place id)])
      (made! files
        (lambda (new)
          (must-git url "clone" "--quiet" "--no-checkout" repository new)
          (must-git url "-C" new "remote" "set-url" "origin" url)
          (must-git url "-C" new "checkout" "--quiet" "--detach" id)
          (must-git url "-C" new "submodule" "--quiet" "update" "--init" "--recursive")))
      files))

  (define (used-commit url place)
    (define repository (cloned url place))
    (or (commit-of repository used)
        (let ([id (or (commit-of repository newest) (error 'use-plugin (format "~a has no commit on its main branch" url)))])
          (must-git url "-C" repository "update-ref" used id)
          id)))

  (define (hash-of text) (format "~(~16,'0x~)" (bytevector-u64-ref (digest sha256 (string->utf8 text)) 0 'big)))

  (define (commit? x)
    (define (digit? c) (or (char<=? #\0 c #\9) (char<=? #\a c #\f)))
    (and (string? x) (<= 7 (string-length x) 40) (for-all digit? (string->list x))))

  ;;; ---------------------------------------------------------------- libraries

  ;; What Chez has loaded stays, and one process cannot have two versions of a
  ;; library, so what plugins bring is one table for all of it.
  (define mutex (make-mutex))
  (define-syntax with-table
    (syntax-rules () [(_ body ...) (with-mutex mutex body ...)]))
  ;; The src folder of each plugin that is on, once for each time it was
  ;; loaded, as two projects can load one plugin.
  (define source-folders '())
  ;; ID -> #(ADDRESS COMMIT FOLDERS), of the libraries that manifests name.
  (define libraries (make-eq-hashtable))
  ;; NAME -> the folder that it is to be had from.
  (define owners (make-hashtable equal-hash equal?))

  ;; Chez finds only a library whose file's path says its name, and a
  ;; repository has scripts that declare others.
  (define (library-names folder)
    (define extensions (map car (library-extensions)))
    (define (declared path)
      (guard (c [#t #f])
        (let ([form (call-with-input-file path read)])
          (and (pair? form) (eq? (car form) 'library) (pair? (cdr form)) (list? (cadr form))
               (filter symbol? (cadr form))))))
    (define (named-as-its-path? name relative)
      (and (pair? name)
           (let ([path (fold-left (lambda (path part) (string-append path "/" (symbol->string part)))
                         (symbol->string (car name)) (cdr name))])
             (exists (lambda (extension) (string=? relative (string-append path extension))) extensions))))
    (let walk ([folder folder] [prefix ""] [found '()])
      (fold-left
        (lambda (found entry)
          (let ([path (path-join folder entry)] [relative (string-append prefix entry)])
            (cond
              [(file-directory? path)
               (if (file-symbolic-link? path) found (walk path (string-append relative "/") found))]
              [(let ([name (declared path)]) (and name (named-as-its-path? name relative) name))
               => (lambda (name) (cons name found))]
              [else found])))
        found (if (file-directory? folder) (directory-list folder) '()))))

  ;; Chez takes the first of two libraries of one name without a word. The
  ;; caller holds the table.
  (define (claim! folder)
    (let ([names (library-names folder)])
      (for-each
        (lambda (name)
          (let ([owner (hashtable-ref owners name #f)])
            (cond
              [(and owner (not (string=? owner folder)))
               (error 'load-plugin (format "there is a library ~s in ~a, and in ~a too" name folder owner))]
              [(and (not owner) (member name (library-list)))
               (error 'load-plugin (format "there is a library ~s already, and ~a has another" name folder))])))
        names)
      (for-each (lambda (name) (hashtable-set! owners name folder)) names)))
  ;; One that was loaded is in the process for good.
  (define (unclaim! folder)
    (for-each
      (lambda (name)
        (unless (member name (library-list)) (hashtable-delete! owners name)))
      (filter (lambda (name) (equal? (hashtable-ref owners name #f) folder))
        (vector->list (hashtable-keys owners)))))
  (define (loaded? folders)
    (exists (lambda (folder) (exists (lambda (name) (member name (library-list))) (library-names folder))) folders))

  (define (add-source! folder)
    (with-table
      (claim! folder)
      (set! source-folders (cons folder source-folders))))
  (define (remove-source! folder)
    (with-table
      (set! source-folders (let loop ([rest source-folders]) (if (string=? (car rest) folder) (cdr rest) (cons (car rest) (loop (cdr rest))))))
      (unless (member folder source-folders) (unclaim! folder))))

  ;; The form is that of a line in tuna.manifest, so that one line serves both.
  (define (library-line file form)
    (define (refuse why) (error 'load-plugin (format "~a: ~a" file why)))
    (unless (and (list? form) (>= (length form) 2) (eq? (car form) 'library) (symbol? (cadr form))
                 (for-all (lambda (c) (and (list? c) (pair? c) (memq (car c) '(git commit library-directories build)))) (cddr form)))
      (refuse (format "~s is not a line (library NAME (git ADDRESS) (commit COMMIT))" form)))
    (let ([id (cadr form)])
      (define (clause name) (cond [(assq name (cddr form)) => cdr] [else #f]))
      (define (one name valid?)
        (let ([c (clause name)])
          (unless (and c (= (length c) 1) (valid? (car c))) (refuse (format "the library ~a needs a ~a" id name)))
          (car c)))
      (define (root r)
        (let ([r (if (and (pair? r) (string? (car r))) (car r) r)])
          (unless (string? r) (refuse (format "the library ~a has a library-directories that is none" id)))
          r))
      (when (pair? (or (clause 'build) '()))
        (refuse (format "the library ~a needs a C build, which Chai cannot do yet" id)))
      (cons* id (one 'git string?) (one 'commit commit?) (map root (or (clause 'library-directories) '("."))))))

  (define (read-manifest file)
    (call-with-input-file file
      (lambda (in)
        (let loop ([found '()])
          (let ([form (read in)])
            (if (eof-object? form) (reverse found) (loop (cons (library-line file form) found))))))))

  ;; Of two commits of one library the one that contains the other serves both,
  ;; unless what was loaded is the older.
  (define (bring-library! line)
    (define id (car line))
    (define url (cadr line))
    (define commit (caddr line))
    (define roots (cdddr line))
    (define place (path-join (store) "libraries" (format "~a-~a" id (hash-of url))))
    (define files (call-with-place place (lambda () (files-of url place commit))))
    (define commit-id (path-last files))
    (define folders
      (map (lambda (root) (if (string=? root ".") files (path-join files root))) roots))
    (define (refuse have why . arguments)
      (error 'load-plugin
        (format "the library ~a is here at commit ~a, ~a" id (substring (vector-ref have 1) 0 10) (apply format why arguments))))
    (with-table
      (let ([have (hashtable-ref libraries id #f)])
        (define (take!)
          (for-each claim! folders)
          (hashtable-set! libraries id (vector url commit-id folders)))
        (cond
          [(not have) (take!)]
          [(not (string=? (vector-ref have 0) url)) (refuse have "from ~a, and this takes it from ~a" (vector-ref have 0) url)]
          [(string=? (vector-ref have 1) commit-id) (void)]
          [else
           (let ([repository (repository-in place)] [theirs (vector-ref have 1)])
             (cond
               [(contains-commit? repository theirs commit-id) (void)]
               [(not (contains-commit? repository commit-id theirs))
                (refuse have "and neither that nor ~a contains the other" (substring commit-id 0 10))]
               [(loaded? (vector-ref have 2))
                (refuse have "which does not contain ~a. List the plugin that needs that one first" (substring commit-id 0 10))]
               [else
                (for-each unclaim! (vector-ref have 2))
                (hashtable-delete! libraries id)
                (take!)]))]))))

  (define (library-folders)
    (with-table
      (apply append source-folders (map (lambda (l) (vector-ref l 2)) (vector->list (hashtable-values libraries))))))

  ;; A kill during a compile must not leave an object that is newer than its
  ;; source and cannot be loaded.
  (define (compile-whole source object)
    (let ([new (string-append object "." (random-id))])
      (compile-library source new)
      (rename-file new object)))

  ;; What a plugin brought is found, and compiled once for each folder of the
  ;; store.
  (define (with-libraries thunk)
    (let ([folders (library-folders)])
      (if (null? folders)
          (thunk)
          (let ([compiled (path-join (store) "compiled")])
            (parameterize ([library-directories
                            (append (map (lambda (f) (cons f (path-join compiled (hash-of f)))) folders) (library-directories))]
                           [compile-imported-libraries #t]
                           [compile-file-message #f]
                           [compile-library-handler compile-whole])
              (thunk))))))

  ;;; ---------------------------------------------------------------- loading

  (define (plain path)
    (plain-path (if (absolute-path? path) path (path-join (current-directory) path))))

  (define (within? path folder)
    (let ([path (or (host-real-path path) path)] [folder (or (host-real-path folder) folder)])
      (let ([n (string-length folder)])
        (and (>= (string-length path) n) (string=? (substring path 0 n) folder)
             (or (= (string-length path) n) (char=? (string-ref path n) #\/))))))

  (define (load-folder! folder)
    (define manifest (path-join folder "chai.manifest"))
    (define source (path-join folder "src"))
    (define brings? (or (file-exists? manifest) (file-directory? source)))
    (define project (project-folder-here))
    ;; Chez reads a library itself, so nobody would be asked about it.
    (when (and brings? project (within? folder project))
      (error 'load-plugin
        "a plugin in a project's own folder can bring no libraries. It can be taken from a repository, with a commit"))
    (when (file-exists? manifest) (for-each bring-library! (read-manifest manifest)))
    (when (file-directory? source)
      (add-source! source)
      (undone-with-plugin! 'load-plugin (lambda () (remove-source! source))))
    (parameterize ([source-directories (cons folder (source-directories))])
      (with-libraries (lambda () (load-code (path-join folder "plugin.ss"))))))

  ;; A plugin is one file, or a folder with plugin.ss, which can have libraries
  ;; in src and name others in chai.manifest. Its name is that of its file or
  ;; folder.
  (define-syntax load-plugin
    (lambda (x)
      ;; Whether the user wrote WORD. As a literal of syntax-rules it would not
      ;; be known in a file that is loaded, whose names are of its own
      ;; environment.
      (define (word? id word) (and (identifier? id) (eq? (syntax->datum id) word)))
      (syntax-case x ()
        [(_ path) #'(load-plugin-at! path #f)]
        [(_ path [w]) (word? #'w 'required) #'(load-plugin-at! path #t)])))
  (define (load-plugin-at! path required?)
    (unless (string? path) (assertion-violationf 'load-plugin "~s is not a path" path))
    (let* ([file (path-root (path-last path))] [folder (path-last (path-parent path))]
           [whole? (string=? (path-last path) "plugin.ss")])
      (run-plugin! (if (and (string=? file "plugin") (not (string=? folder ""))) folder file) path required?
        (lambda ()
          (if whole?
              (with-source-path 'load-plugin path (lambda (found) (load-folder! (path-parent (plain found)))))
              (with-libraries (lambda () (load-code path))))))))

  ;; Loads the plugin of the repository at URL. Without a commit it is what its
  ;; main branch had when it was first fetched, or at the last update that it
  ;; loaded with.
  (define-syntax use-plugin
    (lambda (x)
      ;; As in load-plugin.
      (define (word? id word) (and (identifier? id) (eq? (syntax->datum id) word)))
      (syntax-case x ()
        [(_ url) #'(use-fetched-plugin! url #f #f)]
        [(_ url [r]) (word? #'r 'required) #'(use-fetched-plugin! url #f #t)]
        [(_ url [c id]) (word? #'c 'commit) #'(use-fetched-plugin! url id #f)]
        [(_ url [c id] [r]) (and (word? #'c 'commit) (word? #'r 'required)) #'(use-fetched-plugin! url id #t)])))

  (define (last-part url)
    (let* ([plain? (lambda (c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (memv c '(#\- #\_))))]
           [name (path-root (path-last (let ([n (string-length url)]) (if (char=? (string-ref url (- n 1)) #\/) (substring url 0 (- n 1)) url))))])
      (list->string (filter plain? (string->list name)))))
  (define (place-of folder url) (path-join folder "plugins" (format "~a-~a" (last-part url) (hash-of url))))

  (define (use-fetched-plugin! url commit required?)
    (unless (and (string? url) (> (string-length url) 1)) (assertion-violationf 'use-plugin "~s is not an address" url))
    (run-plugin! (last-part url) url required?
      (lambda ()
        (unless (or (not commit) (commit? commit)) (assertion-violationf 'use-plugin "~s is not a commit" commit))
        ;; What a project's user said yes to is its text, which must say which
        ;; code is meant.
        (when (and (project-folder-here) (not (and commit (= (string-length commit) 40))))
          (error 'use-plugin "a project must name the commit of a plugin that it uses, whole: (use-plugin ADDRESS [commit \"...\"])"))
        (let* ([place (place-of (store) url)]
               [trial (and (plugin-trial) (not commit) (string=? (car (plugin-trial)) url) (cdr (plugin-trial)))]
               [files (call-with-place place (lambda () (files-of url place (or commit trial (used-commit url place)))))])
          (unless (file-exists? (path-join files "plugin.ss")) (error 'use-plugin (format "~a has no file plugin.ss" url)))
          (load-folder! files)))))

  ;;; ---------------------------------------------------------------- updates

  ;; Fetches what is new of each plugin that was used without a commit. TRY
  ;; gets the address of one and a commit, and gives (FROM . WHY) of each
  ;; plugin that does not load when that one is at that commit. Gives a list of
  ;; the address, the commit before and the one now, and why the newest is not
  ;; used, or #f.
  (define (update-plugins! folder try)
    (define all (path-join folder "plugins"))
    (define (short commit) (substring commit 0 10))
    ;; Why NEW is not to be taken in the place of BEFORE, or #f.
    (define (trouble url before new)
      (let ([with-new (try url new)])
        (cond
          [(null? with-new) #f]
          [(assoc url with-new) => cdr]
          [else
           (let* ([with-old (try url before)]
                  [more (remp (lambda (failed) (assoc (car failed) with-old)) with-new)])
             (and (pair? more) (format "~a would not load: ~a" (caar more) (cdar more))))])))
    (define (update place)
      (define repository (repository-in place))
      (define url (must-git place "-C" repository "config" "remote.origin.url"))
      (define before (commit-of repository used))
      (and before
           (guard (c [(error? c) (list url before before (condition-text c))])
             (call-with-place place (lambda () (fetch! url repository)))
             (let ([new (commit-of repository newest)])
               (cond
                 [(string=? new before) (list url before before #f)]
                 [(trouble url before new)
                  => (lambda (why) (list url before before (format "~a did not load, and the old one is kept: ~a" (short new) why)))]
                 [else
                  (call-with-place place (lambda () (must-git url "-C" repository "update-ref" used new)))
                  (list url before new #f)])))))
    (if (file-directory? all)
        (filter values
          (map update
            (filter (lambda (place) (file-exists? (repository-in place)))
              (map (lambda (name) (path-join all name)) (sort string<? (directory-list all))))))
        '()))
  )
