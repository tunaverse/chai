(library (chai places)
  (export data-folder settings-folder socket-path log-path set-variable skills-folders)
  (import (chezscheme) (host) (only (chai engine system) absolute-path?))

  (define (set-variable name)
    (let ([value (getenv name)]) (and value (not (string=? value "")) value)))

  (define (home)
    (or (set-variable "HOME") (host-user-home) (error 'chai "you have no home folder")))

  ;; The specification of these variables has a relative path ignored.
  (define (folder-from variable default)
    (let ([given (set-variable variable)])
      (string-append (if (and given (absolute-path? given)) given (string-append (home) default))
        "/chai")))

  (define (data-folder) (folder-from "XDG_DATA_HOME" "/.local/share"))
  (define (settings-folder) (folder-from "XDG_CONFIG_HOME" "/.config"))
  (define (log-path) (string-append (data-folder) "/log"))
  (define (skills-folders)
    (list (string-append (settings-folder) "/skills") (string-append (home) "/.agents/skills")))

  ;; Short, as a socket's path can have only about a hundred bytes. Where the
  ;; system gives a user no such folder of his own, one in /tmp could be
  ;; another user's, made to be found there.
  (define (socket-path)
    (let ([given (set-variable "XDG_RUNTIME_DIR")])
      (string-append
        (if (and given (absolute-path? given)) (string-append given "/chai") (own-temporary-folder))
        "/socket")))

  (define own-user (begin (load-shared-object #f) (foreign-procedure "geteuid" () unsigned-32)))

  (define (own-temporary-folder)
    (let ([path (format "/tmp/chai-~a" (own-user))])
      (unless (file-exists? path) (guard (c [(file-exists? path) (void)]) (mkdir path #o700)))
      (let ([owner-and-mode (host-path-owner-and-mode path)])
        (unless (and owner-and-mode (= (car owner-and-mode) (own-user))
                     (= (fxlogand (cdr owner-and-mode) s-ifmt) s-ifdir)
                     (= (fxlogand (cdr owner-and-mode) #o077) 0))
          (error 'chai "this folder must be yours alone" path)))
      path)))
