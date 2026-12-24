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

`(change-agent "chai" [rules '((bash "git push*" ask))])` gives an agent rules, also one that the user defined. His own rules for it stay and count first, so yours hold for what his say nothing about. You can make an agent ask or refuse more, and never less: where he has set a mode, a looser one and rules that allow are left out.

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

## Signing in

`register-account!` names something that the user can sign in to. He does it with `chai sign-in NAME`, or from another client. What must stay secret goes to `save-secret!`, which keeps it in a file that only he can read.

This one is for a vendor that has OAuth with a page on the user's machine:

```scheme login.ss
(import (json) (libcurl))
(define login "https://login.example.com")
(define client (make-http-client (http-options [timeout 30000] [max-redirects 0])))
(define changing (make-mutex))

(define (form fields)
  (define (escaped text)
    (apply string-append (map (lambda (byte) (format "%~2,'0x" byte)) (bytevector->u8-list (string->utf8 text)))))
  (apply string-append (map (lambda (f) (string-append (car f) "=" (escaped (cdr f)) "&")) fields)))

(define (tokens . fields)
  (let ([response (http-request client "POST" (string-append login "/token")
                    '(("content-type" . "application/x-www-form-urlencoded"))
                    (string->utf8 (form (cons '("client_id" . "chai") fields))))])
    (case (http-response-status response)
      [(200)
       (let* ([answer (string->json (utf8->string (http-response-body response)))] [refresh (json-ref answer "refresh_token")])
         (when refresh (save-secret! "example" refresh))
         answer)]
      [(400 401) (error 'example "The login has ended. Sign in again: chai sign-in example")]
      [else (error 'example "The login server is in trouble")])))

(define (renew)
  (with-mutex changing
    (let* ([refresh (or (secret "example") (error 'example "Nobody is signed in: chai sign-in example"))]
           [answer (tokens '("grant_type" . "refresh_token") (cons "refresh_token" refresh))]
           [seconds (json-ref answer "expires_in")])
      (values (json-ref answer "access_token") (and seconds (* 900 seconds))))))

(define (offer!)
  (register-provider! "example" (at-url (openai (renewed-credential renew)) "https://api.example.com/v1")
    '(((name . "gpt-5.6-sol") (window . 272000)))))

(define (sign-in s)
  (define page (sign-in-page! s "http://127.0.0.1/callback"))
  (sign-in-show! s
    (string-append login "/authorize?"
      (form (list '("client_id" . "chai") '("response_type" . "code") (cons "redirect_uri" page) (cons "state" (sign-in-state s))
              (cons "code_challenge" (sign-in-challenge s)) '("code_challenge_method" . "S256")))))
  (let ([code (json-ref (sign-in-answer s) "code")])
    (with-mutex changing
      (let ([answer (tokens '("grant_type" . "authorization_code") (cons "code" code) (cons "redirect_uri" page)
                      (cons "code_verifier" (sign-in-verifier s)))])
        (unless (json-ref answer "refresh_token")
          (error 'example "The login server gave nothing to renew the login with")))))
  (offer!)
  "main")
(define (sign-out account)
  (with-mutex changing (forget-secret! "example"))
  (offer!))
(define (accounts) (if (secret "example") '("main") '()))

(offer!)
(register-account! "example" sign-in sign-out accounts)
```

- `sign-in-answer` gives what came back to the page, or what the user pasted, whichever is first. Chai has checked the `state` of both. A code pasted alone has none, so send the challenge always.
- Many servers give a new refresh token with each renewal, and take the old one no more. So `tokens` saves the new one before anybody uses the access token, and the mutex keeps two renewals, or a renewal and a sign-out, from crossing. `renewed-credential` already has requests that come together wait for one renewal. Other servers give none, and then the old one stays good.
- Give the client a time limit. It has none by itself, and one request without an answer would hold the mutex, and every later turn, until Chai is restarted. `max-redirects` is 0 so that a redirect cannot send the login elsewhere.
- Renew on a thread of its own, as `renewed-credential` does. A hook, a method and `accounts` are given up when they take too long, and a new token could then be lost before it is saved.
- `offer!` runs again after each change, as a credential keeps the key that it has.
- When something fails, the user is told the message of the condition, and never its irritants, as these can be secrets. Put none in the message.

Where the user types a code at the vendor's page, show both, and ask the vendor until he has:

```scheme device.ss
(import (json) (libcurl))
(define client (make-http-client (http-options [timeout 30000] [max-redirects 0])))
(define changing (make-mutex))

;; What the server says, or #f when it is in trouble.
(define (post path . fields)
  (define (escaped text)
    (apply string-append (map (lambda (byte) (format "%~2,'0x" byte)) (bytevector->u8-list (string->utf8 text)))))
  (guard (c [(or (http-error? c) (json-error? c)) #f])
    (let ([response (http-request client "POST" (string-append "https://login.example.com" path)
                      '(("content-type" . "application/x-www-form-urlencoded"))
                      (string->utf8 (apply string-append (map (lambda (f) (string-append (car f) "=" (escaped (cdr f)) "&")) fields))))])
      (and (< (http-response-status response) 500)
           (string->json (utf8->string (http-response-body response)))))))

(define (sign-in s)
  (define account (or (sign-in-account s) "main"))
  (define device (post "/device" '("client_id" . "chai")))
  (define code (or (json-ref device "device_code") (error 'device "The login server is in trouble")))
  (sign-in-show! s (json-ref device "verification_uri") (json-ref device "user_code"))
  (let loop ([wait (* 1000 (or (json-ref device "interval") 5))])
    (sign-in-pause! s wait)
    (let* ([answer (post "/token" '("grant_type" . "urn:ietf:params:oauth:grant-type:device_code") '("client_id" . "chai")
                     (cons "device_code" code))]
           [refresh (json-ref answer "refresh_token")])
      (cond
        [refresh
         (with-mutex changing
           (save-secret! (string-append "device/" account) refresh)
           (save-accounts! (cons account (remove account (accounts)))))
         account]
        [(not answer) (loop (+ wait 5000))]
        [else
         (case (json-ref answer "error")
           [("authorization_pending") (loop wait)]
           [("slow_down") (loop (+ wait 5000))]
           [("access_denied") (error 'device "It was refused at the vendor's page")]
           [("expired_token") (error 'device "The code was not taken in time")]
           [else (error 'device "The login server gave no login")])]))))
(define (accounts) (vector->list (or (shared-data "device accounts") '#())))
(define (save-accounts! accounts) (save-shared-data! "device accounts" (list->vector accounts)))
(define (sign-out account)
  (with-mutex changing
    (forget-secret! (string-append "device/" account))
    (save-accounts! (remove account (accounts)))))
(register-account! "device" sign-in sign-out accounts)
```

Each `chai sign-in device NAME` adds an account here, and the mutex keeps two that end together from losing one. With `slow_down` the server asks for five seconds more before each later request, and a request that failed is no reason to give up, but to wait longer. `sign-in-pause!` raises when the user has given up, where a plain `sleep` would go on asking.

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
