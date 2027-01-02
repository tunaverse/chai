# Writing plugins

A plugin is a file of Scheme. Put yours in `~/.config/chai/lib/`, under its own name, such as `lib/clock.sls`, add the line `(import (clock))` to `~/.config/chai/init.ss`, and run `:restart`. The file starts with `#!chai` and `(plugin NAME)`. Its top-level definitions are its interface, as `NAME:definition`, less those whose names start with `%`.

Chai's own plugins are made the same way. Each of them can be left out of `init.ss`, replaced, or changed from outside:

- `advice-add!` puts a procedure of yours around one of a plugin's: it gets the procedure beneath as `next`, and calls it, changes what goes in or comes out, or does not call it.
- `override-set!` puts a procedure of yours in the place of one of a plugin's.
- A table, such as `tools:all` or `models:vendors`, takes entries of yours.
- A hook, such as `sessions:opened`, calls you.

Code that runs for a long time on the main thread holds up every session. A call to a tool, and the request to a model, each run on a thread of their own.

## A tool

`tools:add!` takes the tool's name, what the model is told of it, its parameters and the procedure that runs a call. Each parameter is `(NAME TYPE DESCRIPTION)`, with `optional` at the end of one that may be left out; the types are `string`, `number`, `integer`, `boolean`, `array` and `object`. Chai refuses a call whose arguments do not fit, and the model is told why.

```scheme
#!chai
(plugin clock)
(import (chai) (tools))

(tools:add! "clock" "Tells the date and the time."
  '(("offset" "number" "Hours east of Greenwich; the user's own when left out" optional))
  (lambda (call)
    (let ([offset (tools:argument call "offset")])
      (date-and-time (if offset (current-date (exact (round (* 3600 offset)))) (current-date))))))
```

`(tools:ask! CALL TEXT CHOICES)` offers answers to pick from. A tool that runs a command outside Chai gives what it has written so far by advising `tools:output`, and ends one whose output passes `tools:most-output` bytes.

What a command of `bash` leaves running when it ends is stopped: its control group, where Chai may make them, as under its service; its session; and whatever else has its output open. A server is run as a background command of its own.

The procedure returns a text, or `(tools:failed TEXT)` when it could not do what was asked. A procedure that raises fails too, with the condition's message. `(tools:make-outcome KIND TEXT IMAGES DATA)` also gives pictures, each `(("type" . "image/png") ("data" . BYTES))`, and data for programs to read, which the model is not shown.

Chai may end while a call runs. The next Chai tells the model that the call may have run, and does not run it again. A tool that can tell what happened gives two more procedures: one that goes on with such a call in place of the first, and one that ends what the call started outside Chai when the user stops it. `(tools:add! name description parameters run resume stop)`; `bash` does this.

A plugin that has something of its own to keep in a session saves it with `(sessions:note! SESSION KEY 'NAME DATA)`, a record that a Chai without the plugin keeps and passes over.

## A skill

A skill is no plugin but instructions that a model reads when a task asks for them: a folder with a file `SKILL.md`, in the form that other agents read too. It begins with its `name`, else the folder's, and a `description`, without which it is not loaded. The folder may hold whatever else the instructions name.

```markdown
---
name: release-notes
description: Write the notes of a release from the commits since the last one. Use when the user asks for release notes.
---

# Release notes

Read `style.md` beside this file first.
```

The model is told the name, description and path of each skill, anew when they change, and reads the file with `read`. The user calls one himself with `/skill:release-notes and whatever else he says`: the model is then given the file's text with his words after it. A skill with `disable-model-invocation: true` is for the user to call, and the model is not told of it.

Skills are looked for in `.agents/skills` in the session's folder and each above it, in `~/.config/chai/skills` and in `~/.agents/skills`, at any depth below them. The option `skills:folders` adds more: a relative one is looked for like `.agents/skills`, another is a folder of the user's own.

```scheme
(options:set! skills:folders '("~/.pi/agent/skills" ".pi/skills"))
```

Of two skills with one name the nearer is taken, and the log says which: one of the session's folder before one above it, and those before the user's own. In one place a folder that `skills:folders` adds comes before `.agents/skills`; among the user's own, `~/.config/chai/skills` is first.

## A prompt

A prompt is a text of yours that `/NAME` sends: a file `NAME.md`. It reads and is filled in as a prompt template of Pi is:

```markdown
---
description: Review the staged changes
argument-hint: "[focus]"
---
Review the staged changes. Look first at ${1:-correctness}.
```

With this in `~/.config/chai/prompts/review.md`, `/review speed` sends the text with `speed` in it. `$1`, `$2` and on are the words after the name, of which quotes group several; `$@` and `$ARGUMENTS` are all of them; `${1:-DEFAULT}` and `${@:-DEFAULT}` give a default; `${@:N}` is all from the Nth on and `${@:N:L}` is L of them. Without a `description`, the first line of the text stands for it.

Prompts are the files directly in `.agents/prompts` in the session's folder and each above it, in `~/.config/chai/prompts` and in `~/.agents/prompts`. The option `skills:prompt-folders` adds more, as `skills:folders` does for skills, and of two prompts with one name the nearer is taken in the same way:

```scheme
(options:set! skills:prompt-folders '(".pi/prompts"))
```

## Instructions

The model is told the text of `AGENTS.md`, or else `CLAUDE.md`, in `~/.config/chai` and in the session's folder and each above it. The option `context-files:files` names further files of your own, which it is told after that of `~/.config/chai` and before those of the folders. A relative one is looked for in `~/.config/chai`. A file that is missing or cannot be read is named in the log once.

```scheme
(options:set! context-files:files '("~/.pi/agent/AGENTS.md"))
```

## The models of agents

An agent is started with `subagent`, whose call may name a `model`, an `effort` and a `folder`, whose instructions and skills the new agent then gets. What the call does not name is the parent's. The model is told which models it may name. Two options of `subagents` limit that: `subagents:models` are those that agents may have, and `subagents:model` is the one of an agent for which none is named. Any other is refused, also the parent's own when it is not listed.

```scheme
(options:set! subagents:models '("anthropic/claude-sonnet-5-5" "anthropic/claude-haiku-5-5"))
(options:set! subagents:model "anthropic/claude-haiku-5-5")
```

## The web

The plugin `web` has the tools `web_search` and `fetch`. What they give is marked as text from the network, which is not the user's word.

`web_search` asks [Exa](https://exa.ai/docs/get-started/exa-mcp), which answers without a key, with a limit that it does not tell; a key has a limit of its own, and is read from the environment variable `EXA_API_KEY` or where the option `web:exa-key` says. A SearXNG server of yours is another choice, and a plugin adds a service of its own to the table `web:engines`.

```scheme
(options:set! web:exa-key '(file "~/.config/chai/exa-key"))
```

```scheme
(options:set! web:engine "searxng")
(options:set! web:searxng-url "http://127.0.0.1:8888")
```

`fetch` asks no address of this computer or its network, also not by way of a redirect, unless the option `web:local` names it, as a host with or without a port. It connects directly, not through a proxy. This keeps the agent's reading of the web from reaching your own services; it does not contain an agent that has a shell.

```scheme
(options:set! web:local '("localhost:8000"))
```

It reads HTML and what is text. Any other file, such as a PDF, is kept in the session's folder of the call, and the model is told where.

## Looking up what a summary left out

The plugin `compaction` has the tool `recall`. It reads the session's own records, also those that a summary has taken out of what the model is shown: the user's messages, the model's replies with their calls, and the results. By words it lists the entries that have them, each with its record's number; by number it gives entries whole. It looks on the branch that the conversation is on, unless it is asked for all. What a tool got from the network is marked so there too. A summary ends by saying so.

## A guard

Every call of every session goes through `tools:run`, so advice on it can refuse one, change it, change what comes out of it, or ask the user first. `(tools:refused TEXT)` is the outcome of a call that did not happen. `tools:ask!` waits for the user's answer as long as it takes, through restarts, and an answer is for one call alone.

```scheme
#!chai
(plugin guard)
(import (chai) (tools))

(define (%mentions? text words)
  (let ([n (string-length words)])
    (let look ([i 0])
      (and (<= (+ i n) (string-length text))
           (or (string=? (substring text i (+ i n)) words) (look (+ i 1)))))))

(define (%ask-to-force next call)
  (if (%mentions? (tools:argument call "command" "") "push --force")
      (let ([answer (tools:ask! call "May the agent push with force? yes, or why not")])
        (if (string=? answer "yes") (next call) (tools:refused (string-append "The user did not allow it: " answer))))
      (next call)))

(advice-add! tools:run %ask-to-force)
```

A guard that raises refuses the call, and Chai says which plugin it was. A guard reads the command as text, so it prevents mistakes; it does not contain an agent that has a shell.

## A loop

Each session that is in memory has one task, which runs `sessions:drive`; one at rest that nobody watches leaves memory after `sessions:seconds-kept` seconds. The `agent-loop` plugin overrides it, and another loop does the same. `sessions:next-step` gives what comes next, worked out from the saved records, so a loop holds nothing that a restart would lose:

| Step | What a loop does |
|---|---|
| `(ask)` | `models:reply!` asks the model and saves what it says |
| `(run call ...)` | `tools:run-calls!` runs calls at one time |
| `(stop call ...)` | `tools:stop-calls!` stops them |
| `(make-room)` | `sessions:make-room!` summarises: what fills the window, or what a move leaves |
| `(end why)` | `sessions:end-turn!` ends the turn |
| `(rest)` | `sessions:wait-for-work` waits |

This one runs one call at a time and makes at most ten requests a turn. To use it, write `(import (careful-loop))` in place of `(use-plugin agent-loop)`.

```scheme
#!chai
(plugin careful-loop)
(import (chai) (sessions) (models) (tools))

(define (%live s)
  (let loop ([requests 0])
    (let ([step (sessions:next-step s)])
      (case (car step)
        [(ask)
         (cond
           [(< requests 10) (models:reply! s (tools:offered)) (loop (+ requests 1))]
           [else (sessions:end-turn! s "it made ten requests") (loop 0)])]
        [(run) (tools:run-calls! s (list (cadr step))) (loop requests)]
        [(stop) (tools:stop-calls! s (cdr step)) (loop requests)]
        [(make-room) (sessions:make-room! s) (loop requests)]
        [(end) (sessions:end-turn! s (cadr step)) (loop 0)]
        [(rest) (sessions:wait-for-work s) (loop 0)]))))

(override-set! sessions:drive %live)
```

## A model vendor

Chai asks models through [chez-ai](https://github.com/jaybonthius/chez-ai). A vendor is an entry in the table `models:providers`: a name, and a procedure of no arguments that gives a chez-ai provider. Its models are named `NAME/ID`, as in the option `models:model` and the client's `:model`. A plugin that imports chez-ai names it, and what it imports, in a `chai.manifest` beside it; a plugin in `lib/` can use what `models` has brought.

A vendor that speaks one of the three common formats takes a few lines. `(anthropic CREDENTIAL)` speaks Messages, `(openai CREDENTIAL)` Responses and `(openai-compatible NAME URL CREDENTIAL)` Chat Completions, and `(at-url PROVIDER URL)` gives the first two another address. A credential is `(key-from-variable NAME)`, `(key-from-file PATH)`, `(key-from-command LINE)` or `(renewed-credential PROCEDURE)`. For a key from one of the first three, `models:add-key-provider!` adds the vendor, as the `anthropic` and `openai` plugins do.

A provider that does everything itself is `(make-provider NAME PROCEDURE)`. Its procedure gets a request and returns a reply, on a thread of its own. This one says back what it is told, and runs what it is told to run. Use it by `(import (parrot))` and `(options:set! models:model "parrot/parrot")` in `init.ss`.

```scheme
#!chai
(plugin parrot)
(import (chai) (models) (tables) (json) (ai) (only (ai request) request-messages request-model))

(define (%field object name) (cdr (assoc name object)))

(define (%answer request)
  (let* ([last (message->json (car (reverse (request-messages request))))]
         [text (%field (vector-ref (%field last "parts") 0) "text")]
         [run? (and (string=? (%field last "role") "user") (> (string-length text) 4) (string=? (substring text 0 4) "run "))])
    (json->message
      `(("role" . "assistant") ("format" . "parrot") ("vendor" . "parrot") ("account" . "none")
        ("model" . ,(request-model request)) ("served-model" . ,(request-model request))
        ("parts" . ,(if run?
                        (vector `(("type" . "tool-call") ("id" . "1") ("name" . "bash")
                                  ("arguments" . ,(json->string `(("command" . ,(substring text 4 (string-length text))))))))
                        (vector `(("type" . "text") ("text" . ,text)))))
        ("stop" . ,(if run? "tool-calls" "end"))))))

(define %provider (make-provider "parrot" %answer))
(tables:set! models:providers "parrot" (lambda () %provider))
```

A provider that wants its text shown as it comes calls the request's `on-event`, which `(ai reply-builder)` does for it. One that does not stop when its request is cancelled is left behind after three seconds, and what it sends then is not shown.

## A command

`chai COMMAND NAME [ARGUMENT]...`, with two words or more, runs a command of the plugin NAME: its module `(NAME command)` defines `run`, which gets COMMAND and the arguments as texts, and whose conditions are told in the terminal. It runs in a process of its own, which reads no more of `init.ss` than where the plugins are, whether or not Chai runs, so it shares with Chai only what both keep in files. This one is `lib/hello/command.sls`, and is run by `chai greet hello you`.

```scheme
#!chai
(plugin (hello command))
(import (chai))

(define (run verb . names)
  (unless (string=? verb "greet") (errorf #f "it is: chai greet hello NAME..."))
  (printf "hello~{ ~a~}\n" names))
```

## A vendor with a sign-in

A vendor is signed in to from a client, such as an editor, when its plugin adds an entry to the table `models:sign-ins`, under the name it has in `models:providers`: `(models:make-sign-in LABEL USAGE ACCOUNTS SIGN-IN SIGN-OUT)`, as the `chatgpt` plugin does. `LABEL` is what the vendor is called, and `USAGE` the address of its page about an account, or `#f`. Chai passes what the user sees and types between the client and the plugin, as [the protocol](protocol.md#signing-in) says; the plugin talks to the vendor and keeps the tokens. All three procedures run on threads of their own.

- `(ACCOUNTS)` gives the accounts, each an alist with `name`, `signed-in` and maybe `as`, who is signed in. A vendor with one account gives one, signed in or not.
- `(SIGN-IN NAME SHOW PASTED REFUSE KEEP)` signs in and returns who that is, or `#f`. `(SHOW PAGE)` tells the user what to do: `PAGE` has `address`, the page for his browser, and may have `code`, to type there, `paste`, what he may bring back from it, such as `"Address"` or `"Code"`, and `note`. `(PASTED)` waits a moment and gives what he pasted, or `#f`. Call it again and again while you wait, also when nothing is to be pasted: it raises when the sign-in is to end. `(REFUSE WHY)` tells him why what he pasted was not taken. Save the account in a thunk given to `(KEEP THUNK)`, so that a sign-in that was cancelled leaves it as it was.
- `(SIGN-OUT NAME)` forgets the account's tokens and returns `#t`, or, when the vendor did not confirm that the sign-in has ended, a text that says where the user can end it himself.

What these raise is shown to the user, so it quotes no token, code or pasted text. A plugin should not ask for a key or a token with `tools:ask!`: its answers are saved with the session.

A request that cannot be made without a sign-in raises `(models:raise-signed-out VENDOR ACCOUNT WHY)`. The turn fails with `WHY`, and its record names the account, so that a client can offer the sign-in. Keys that last a short while come from a renewed credential, whose procedure returns a key and how many milliseconds it lasts; ask for the key before the request, as below, so that what the renewal raises reaches Chai as it is.

This vendor wants a code typed on its page:

```scheme
#!chai
(plugin acme)
(import (chai) (models) (tables) (options) (json) (libcurl)
  (only (ai) anthropic at-url make-provider renewed-credential) (only (ai provider) provider-answer)
  (only (ai credential) credential-key) (only (ai request) request-canceller))

(options:define-option url "https://api.acme.example" string? "Where Acme's API is.")

(define (%token-file) (string-append (getenv "HOME") "/.config/chai/acme-token"))

(define (%sign-in-again why)
  (models:raise-signed-out "acme" "default"
    (format "~a. Sign in to Acme again, or put a new token from it in ~a, which only you may read (chmod 600)."
      why (%token-file))))

(define (%token)
  (unless (file-exists? (%token-file)) (%sign-in-again "there is no sign-in for Acme"))
  (unless (= 0 (fxlogand (get-mode (%token-file)) #o077)) (%sign-in-again "others can read your token for Acme"))
  ;; Spaces and line ends at its end are no part of it. What is left is a secret: an error never shows it.
  (let* ([text (call-with-input-file (%token-file) get-string-all)]
         [token (let loop ([n (if (eof-object? text) 0 (string-length text))])
                  (cond
                    [(= n 0) (%sign-in-again "your token for Acme is empty")]
                    [(char-whitespace? (string-ref text (- n 1))) (loop (- n 1))]
                    [else (substring text 0 n)]))])
    (when (exists (lambda (c) (eq? (char-general-category c) 'Cc)) (string->list token))
      (%sign-in-again "your token for Acme has a control character in it"))
    token))

;; The answer as read from JSON, or #f when Acme says no.
(define (%post path body)
  (let ([response (http-request (make-http-client) "POST" (string-append (url) path)
                    '(("content-type" . "application/json")) (string->utf8 (json->string body)))])
    (and (= (http-response-status response) 200) (string->json (utf8->string (http-response-body response))))))

(define (%field object name) (cdr (assoc name object)))

(define (%renew)
  (let ([got (%post "/token" `(("token" . ,(%token))))])
    (if got
        (values (%field got "key") (* 1000 (%field got "expires-in")))
        (%sign-in-again "your sign-in for Acme has ended"))))

(define %credential (renewed-credential %renew "acme"))

(define (%answer request)
  (credential-key %credential #f (request-canceller request))
  ((provider-answer (at-url (anthropic %credential) (string-append (url) "/v1"))) request))

(define (%accounts) `((("name" . "default") ("signed-in" . ,(file-exists? (%token-file))))))

(define (%write-token! token)
  (delete-file (%token-file))
  (let ([out (open-output-file (%token-file))])
    ;; Before the token is in it.
    (chmod (%token-file) #o600)
    (put-string out token)
    (close-port out)))

(define (%sign-in name show pasted refuse keep)
  (unless (string=? name "default") (error #f "Acme has one account, which is named default"))
  (let ([begun (or (%post "/device" '()) (error #f "Acme did not begin a sign-in"))])
    (show `(("address" . ,(%field begun "address")) ("code" . ,(%field begun "code"))
            ("note" . "Type the code on Acme's page.")))
    (let wait ([ticks 0])
      (pasted)
      (cond
        ;; Acme is asked every two seconds or so.
        [(< ticks 20) (wait (+ ticks 1))]
        [(%post "/device/token" `(("device" . ,(%field begun "device"))))
         => (lambda (got) (keep (lambda () (%write-token! (%field got "token")))) #f)]
        [else (wait 0)]))))

(define (%sign-out name)
  (let ([ended? (and (file-exists? (%token-file)) (%post "/revoke" `(("token" . ,(%token)))))])
    (delete-file (%token-file))
    (if ended? #t "You can end the sign-in in Acme's settings.")))

(tables:set! models:providers "acme" (lambda () (make-provider "acme" %answer)))
(tables:set! models:sign-ins "acme" (models:make-sign-in "Acme" #f %accounts %sign-in %sign-out))
```
