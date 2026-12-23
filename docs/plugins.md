# Writing plugins

A plugin is Scheme that registers things with Chai: tools, hooks, listeners, settings, methods, providers, agents, sections of the prompt. Chai's own features are plugins too, in [plugins](../plugins).

`~/.config/chai/init.ss` names the plugins, and `chai restart` reads it again. A plugin is a file, or a folder with `plugin.ss`, and its name is that of the file or folder. What it registers is its own:

- A plugin that raises while it loads is left out whole, and every session names it. The others go on. With `[required]` on its line, no turn runs until it loads.
- Two plugins cannot register one name, and two cannot have one name. The later one fails.
- `(without-plugin "search")` in `init.ss` turns off a plugin of a line above, Chai's own included. Another of its name can then take its place.

A plugin sees Chez, `(ai)` and `(chai plugin)` without importing them. It can import what the program holds, such as `(json)`, `(process)`, `(net)`, `(libcurl)`, `(sqlite)`, `(digest)` and `(host)`; `(chai places)` for `(settings-folder)` and `(home)`; and the libraries of the plugins listed above it, Chai's own among them.

## A tool

`~/.config/chai/weather.ss`:

```scheme weather.ss
(import (process))
(define (weather call)
  (let ([r (run-process "echo" (list "sunny in" (call-argument call "place")))])
    (done (utf8->string (process-result-stdout r)))))
(register-tool!
  (make-agent-tool "weather" "The weather now at a place."
    '(("type" . "object") ("properties" ("place" ("type" . "string"))) ("required" . #("place")))
    weather #f #f '(reads-only (touches (action . fetch) (names "place")))))
```

The last argument says what a call touches, so that rules such as `(fetch "Oslo" deny)` work for it. A tool that says nothing counts as one that changes things.

## A hook and a setting

A hook can change or refuse what is about to happen. A setting of your own can be set for all sessions, for one, or by an agent's file.

```scheme guard.ss
(register-setting! 'protected '(session agent)
  (lambda (value) (and (vector? value) (for-all string? (vector->list value)))))
(register-hook! 'call "protected"
  (lambda (call judged)
    (let ([path (call-argument call "path")]
          [protected (session-setting (call-session call) 'protected)])
      (and path protected (member path (vector->list protected))
           (not (call-trait call 'reads-only))
           (deny (string-append path " is protected"))))))
(set-default-settings! '((protected . ("Makefile"))))
```

## Data of a session

`save-branch-data!` saves data with the conversation, so that it survives a restart and follows a move in the tree.

```scheme todo.ss
(define (write-list call)
  (let ([items (call-argument call "items")])
    (if (vector? items)
        (begin
          (save-branch-data! (call-session call) "todo" items)
          (done (format "~a items" (vector-length items))))
        (failed "items must be a list"))))
(register-tool!
  (make-agent-tool "todo" "Writes the list of what is to be done, whole."
    '(("type" . "object")
      ("properties" ("items" ("type" . "array")
        ("items" ("type" . "object") ("properties" ("text" ("type" . "string")) ("done" ("type" . "boolean"))))))
      ("required" . #("items")))
    write-list #f #f '(reads-only)))
(register-hook! 'turn-end "todo"
  (lambda (session)
    (let* ([list (or (branch-data session "todo") '#())]
           [open (filter (lambda (i) (not (eq? (json-ref i "done") #t))) (vector->list list))])
      (and (pair? open) (not (equal? list (branch-data session "todo told")))
           (begin
             (save-branch-data! session "todo told" list)
             (format "Your list still has ~a open items. Do them, or say why not." (length open)))))))
```

## Work that no model called

`start-work!` has a tool do something for the user or for your plugin. It is found again after a crash, as a model's work is. `register-method!` gives clients something to call.

```scheme checks.ss
(register-method! "checks/run"
  (lambda (params)
    (list (cons "work"
            (start-work! (session-named (json-ref params "session")) "bash"
              '(("command" . "make test"))
              '((end . starts-turn)))))))
```

The end of the work starts a turn here. `joins-next` tells the model with its next request, and `shown`, which holds when `end` is left out, tells only you.

## Libraries of your own

A folder plugin's `src` holds its libraries. Plugins listed after it can import them too.

`wording/src/wording.sls`:

```scheme wording/src/wording.sls
(library (wording)
  (export loud)
  (import (chezscheme))
  (define (loud text) (string-append (string-upcase text) "!")))
```

`wording/plugin.ss`:

```scheme wording/plugin.ss
(import (wording))
(register-tool!
  (make-agent-tool "shout" "Says a text loudly." '(("type" . "object") ("properties" ("text" ("type" . "string"))))
    (lambda (call) (done (loud (call-argument call "text"))))
    #f #f '(reads-only)))
```

A second plugin that uses them, listed below the first:

```scheme cheer.ss
(import (wording))
(register-prompt-section! "cheer" (lambda (session) (loud "be kind")))
```

A library's name must be one that neither Chai nor another plugin has. Compiled code is kept in Chai's data folder.

## Libraries from elsewhere

`chai.manifest`, beside `plugin.ss`, names each library by its Git address and commit, as `tuna.manifest` does for Tuna. It names every library that the plugin imports, and every one that those import.

```scheme shouting/chai.manifest
(library chez-shouting
  (git "https://github.com/someone/chez-shouting.git")
  (commit "0000000000000000000000000000000000000000")
  (library-directories ("src" . "build/obj/src")))
```

```scheme shouting/plugin.ss
(import (shouting))
(register-tool!
  (make-agent-tool "yell" "Says a text very loudly." '(("type" . "object") ("properties" ("text" ("type" . "string"))))
    (lambda (call) (done (very-loud (call-argument call "text"))))
    #f #f '(reads-only)))
```

One process holds one version of a library. When two plugins name one library, the newer commit serves both if it contains the older, so list the plugin with the newer one first. Otherwise the later plugin fails and says why. A library that needs a C build is refused.

## Plugins in init.ss

```scheme init.ss
(load-plugin "weather.ss")
(load-plugin "guard.ss" [required])
(load-plugin "wording/plugin.ss")
(load-plugin "cheer.ss")
(use-plugin "https://github.com/someone/chai-todo")
(without-plugin "search")
```

A plugin from Git is `plugin.ss` at the top of its repository, with `src` and `chai.manifest` if it needs them. `(use-plugin ADDRESS [commit "…"])` stays at that commit. Without one, the plugin stays at what it first had until `chai update`, which loads the newest in a process of its own and keeps the old commit if that fails. `chai restart` then uses it.

## In a project

A trusted project's `.chai/init.ss` can load plugins for the sessions there. Each counts as required. A `use-plugin` there must name a whole commit, and a plugin in the project's own folder can bring no libraries: your yes covers the code that you were shown.

## What Chai's own plugins do

`(without-plugin "rules")` leaves nothing that judges calls: an agent such as `plan`, which is to change nothing, could then change files. Turn it off only to put another plugin in its place.

The method `plugins` lists what is loaded, what is off and what failed, and why.
