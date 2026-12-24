# Writing plugins

A plugin is Scheme that registers things with Chai: tools, hooks, listeners, settings, methods, providers, agents, sections of the prompt. Chai's own features are plugins too, in [plugins](../plugins).

`~/.config/chai/init.ss` names the plugins, and `chai restart` reads it again. A plugin is a file, or a folder with `plugin.ss`, and its name is that of the file or folder. What it registers is its own:

- A plugin that raises while it loads, or takes longer than two minutes, is left out whole, and every session names it. The others go on. With `[required]` on its line, no turn runs until it loads.
- Two plugins cannot register one name, and two cannot have one name. The later one fails.
- What `init.ss` gives `set-default-settings!` itself comes before what a plugin gives it, whichever line is first.
- `(without-plugin "search")` in `init.ss` turns off a plugin of a line above, Chai's own included. Another of its name can then take its place.

A plugin sees Chez, `(ai)` and `(chai plugin)` without importing them. It can import what the program holds, such as `(json)`, `(process)`, `(net)`, `(libcurl)`, `(sqlite)`, `(digest)` and `(host)`; `(chai places)` for `(settings-folder)` and `(home)`; and the libraries of the plugins listed above it, Chai's own among them. [The plugin interface](plugin-interface.md) lists all of `(chai plugin)`.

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

The last argument says what a call touches, so that rules such as `(fetch "Oslo" deny)` work for it. A tool that says nothing counts as one that changes things. The two `#f` before it stand for `settle` and `cancel`, which a tool needs that does more than look.

## A tool that acts once

Chai can be killed at any moment, and goes on with its calls when it starts again. A tool that has not called `intend!` is run again from the top. So call `intend!` before the first thing that must not happen twice: once it returns, the call is not run again.

```scheme notify.ss
(import (process))
(define (notify call)
  (define text (call-argument call "text"))
  (intend! call (list (cons "text" text)))
  (let ([r (run-process "curl" (list "-sS" "--fail" "--max-time" "30" "--data-raw" text "https://example.com/hook"))])
    (if (exit-status-success? (process-result-status r))
        (done "sent")
        (failed (utf8->string (process-result-stderr r))))))
(define (settle call data)
  (unknown (string-append "Chai stopped while this was sent. Look whether it arrived: " (json-ref data "text"))))
(register-tool!
  (make-agent-tool "notify" "Tells the team something."
    '(("type" . "object") ("properties" ("text" ("type" . "string"))) ("required" . #("text")))
    notify settle #f '((touches (action . notify)))))
```

| | Gets | Gives |
|---|---|---|
| `settle` | the call, and what `intend!` saved | an outcome, or `not-started` when nothing was done, and the tool is run again. `unknown` has the user look. Without `settle` the outcome is `unknown` |
| `cancel` | the same, on a thread of its own, when the user stops the call | nothing. It makes what runs end, by a signal for example |

Without `cancel`, a stop is noticed only where the tool asks `(call-cancelled? call)`. Work that `start-work!` began and that has not called `intend!` counts as not begun: a stop says so, though the tool may be busy.

## A hook and a setting

A hook can change or refuse what is about to happen. A setting of your own can be set for all sessions, for one, or by an agent's file.

```scheme guard.ss
(register-setting! 'protected '(session agent)
  (lambda (value) (and (vector? value) (for-all string? (vector->list value)))))
(define (full folder path)
  (plain-path (if (char=? (string-ref path 0) #\/) path (string-append folder "/" path))))
(register-hook! 'call "protected"
  (lambda (call judged)
    (let ([path (call-argument call "path")]
          [protected (session-setting (call-session call) 'protected)]
          [folder (call-folder call)])
      (and (string? path) (not (string=? path "")) protected (not (call-trait call 'reads-only))
           (member (full folder path) (map (lambda (p) (full folder p)) (vector->list protected)))
           (deny (string-append path " is protected"))))))
(set-default-settings! '((protected . ("Makefile"))))
```

A path can be written in several ways, such as `./Makefile`, so the hook compares whole ones. Where no setting is needed, a rule in `init.ss` does all of this: `(set-default-settings! '((rules (edit "Makefile" deny))))`. Neither sees what a command does.

A `call` hook gives `(deny "why")`, `(ask "May it?")`, or `#f` when it has nothing against the call. **Do not give `allow` for that.** `allow` is a yes in the user's place: it answers what his rules or his mode would have asked him.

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

`start-work!` has a tool do something for the user or for your plugin. It is saved before it runs, and gone on with after a crash, as a model's work is. `register-method!` gives clients something to call.

```scheme checks.ss
(register-method! "checks/run"
  (lambda (params)
    (list (cons "work"
            (start-work! (session-named (json-ref params "session")) "bash"
              '(("command" . "make test"))
              '((end . starts-turn)))))))
```

The end of the work starts a turn here. `joins-next` tells the model with its next request, and `shown`, which holds when `end` is left out, tells only you.

What a plugin begins is judged by hooks and rules, as a model's call is. Nobody waits for an answer here, so where the user would be asked, `start-work!` raises and he gets a notice. In the mode `ask` a command is such a case, and `init.ss` must allow this one:

```scheme allowed.ss
(set-default-settings! '((mode . "ask") (rules (bash "make test" allow))))
```

With `(origin . user)` among the options, no hook and no rule judges the work. Use it only where the user himself asked for what is run, and never for what a model or a file says.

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

A plugin from Git is `plugin.ss` at the top of its repository, with `src` and `chai.manifest` if it needs them. `(use-plugin ADDRESS [commit "…"])` stays at that commit. Without one, the plugin stays at what it first had until `chai update`, which loads the newest in a process of its own and keeps the old commit if that fails. All of `init.ss` runs in that process, with each plugin's listeners of `started` and `closing`, so these can run while Chai does. `chai restart` then uses it.

## In a project

A trusted project's `.chai/init.ss` can load plugins for the sessions there. Each counts as required. A `use-plugin` there must name a whole commit, and one that `load-plugin` names can bring no libraries: your yes covers the code that you were shown. Only you can give that yes: `answer-approval!` cannot.

## What Chai's own plugins do

`(without-plugin "rules")` leaves nothing that judges calls: an agent such as `plan`, which is to change nothing, could then change files. Turn it off only to put another plugin in its place.

The method `plugins` lists what is loaded, what is off and what failed, and why. While a plugin has failed, what its tools began is left as it is, and Chai goes on with it once the plugin loads. After `without-plugin` it is not known what became of it.
