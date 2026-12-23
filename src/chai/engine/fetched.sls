;;; Plugins that are Git repositories. Each is a folder in plugins, beside the
;;; sessions, with a copy of the repository and a folder for each commit that
;;; was used.
(library (chai engine fetched)
  (export use-plugin load-fetched-plugin! update-plugins!)
  (import (except (chezscheme) process) (process) (digest) (chai engine system) (chai engine registry)
    (only (chai engine core) engine-folder))

  ;; Loads plugin.ss of the repository at URL, as load-plugin does a file. Without a
  ;; commit it is what its main branch had when it was fetched or updated last.
  (define-syntax use-plugin
    (lambda (x)
      ;; As in load-plugin.
      (define (word? id word) (and (identifier? id) (eq? (syntax->datum id) word)))
      (syntax-case x ()
        [(_ url) #'(load-fetched-plugin! url #f #f)]
        [(_ url [r]) (word? #'r 'required) #'(load-fetched-plugin! url #f #t)]
        [(_ url [c id]) (word? #'c 'commit) #'(load-fetched-plugin! url id #f)]
        [(_ url [c id] [r]) (and (word? #'c 'commit) (word? #'r 'required)) #'(load-fetched-plugin! url id #t)])))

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

  (define (fetch! url repository)
    (must-git url "-C" repository "fetch" "--quiet" "--prune" "origin" "+refs/heads/*:refs/heads/*" "+refs/tags/*:refs/tags/*"
      (string-append "+HEAD:" newest)))

  ;; The folder with the files of COMMIT, or of the main branch when it is #f.
  (define (files-of url place commit)
    (define repository (repository-in place))
    (made! repository
      (lambda (new)
        (must-git url "clone" "--quiet" "--bare" "--" url new)
        (fetch! url new)))
    (let* ([name (or commit newest)]
           [id (or (commit-of repository name)
                   (begin (fetch! url repository) (commit-of repository name))
                   (error 'use-plugin (format "~a has no commit ~a" url (or commit "on its main branch"))))]
           [files (path-join place id)])
      (made! files
        (lambda (new)
          (must-git url "clone" "--quiet" "--no-checkout" repository new)
          (must-git url "-C" new "remote" "set-url" "origin" url)
          (must-git url "-C" new "checkout" "--quiet" "--detach" id)
          (must-git url "-C" new "submodule" "--quiet" "update" "--init" "--recursive")))
      files))

  (define (last-part url)
    (let* ([plain? (lambda (c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (memv c '(#\- #\_))))]
           [name (path-root (path-last (let ([n (string-length url)]) (if (char=? (string-ref url (- n 1)) #\/) (substring url 0 (- n 1)) url))))])
      (list->string (filter plain? (string->list name)))))
  (define (place-of folder url)
    (path-join folder "plugins"
      (format "~a-~(~16,'0x~)" (last-part url) (bytevector-u64-ref (digest sha256 (string->utf8 url)) 0 'big))))

  (define (commit? x)
    (define (digit? c) (or (char<=? #\0 c #\9) (char<=? #\a c #\f)))
    (and (string? x) (<= 7 (string-length x) 40) (for-all digit? (string->list x))))

  ;; It has the last part of its address for a name.
  (define (load-fetched-plugin! url commit required?)
    (unless (and (string? url) (> (string-length url) 1)) (assertion-violationf 'use-plugin "~s is not an address" url))
    (run-plugin! (last-part url) url required?
      (lambda ()
        (unless (or (not commit) (commit? commit)) (assertion-violationf 'use-plugin "~s is not a commit" commit))
        (let* ([place (place-of (engine-folder (engine-here 'use-plugin)) url)]
               [files (call-with-place place (lambda () (files-of url place commit)))] [plugin (path-join files "plugin.ss")])
          (unless (file-exists? plugin) (error 'use-plugin (format "~a has no file plugin.ss" url)))
          (parameterize ([source-directories (list files)]) (load-code plugin))))))

  ;; Fetches what is new of each plugin that was used in FOLDER. Gives a list
  ;; of the address, the commit before and the one now, or a condition.
  (define (update-plugins! folder)
    (define all (path-join folder "plugins"))
    (define (update place)
      (define repository (repository-in place))
      (define url (must-git place "-C" repository "config" "remote.origin.url"))
      (define before (commit-of repository newest))
      (list url before
        (guard (c [(error? c) c])
          (call-with-place place (lambda () (fetch! url repository)))
          (commit-of repository newest))))
    (if (file-directory? all)
        (map update
          (filter (lambda (place) (file-exists? (repository-in place)))
            (map (lambda (name) (path-join all name)) (sort string<? (directory-list all)))))
        '())))
