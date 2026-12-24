# The plugin interface

All that `(chai plugin)` exports. A plugin sees it without importing it. [Writing plugins](plugins.md) begins with examples.

JSON is as `(json)` has it: an object is an alist with strings for names, an array is a vector, and `null` is a symbol. `json-ref` reads it.

## Registering

Each `register-…` gives a procedure that withdraws what was registered. All of them work while the plugin loads, and later in anything that Chai calls.

| | |
|---|---|
| `(register-tool! tool)` | a tool of `make-agent-tool` |
| `(make-agent-tool name description parameters start [settle cancel traits])` | `parameters` is a JSON Schema. `start` gets the call and gives an outcome. [Settle and cancel](plugins.md#a-tool-that-acts-once) get the call and what `intend!` saved, and either can be `#f`. `traits` is a list of `reads-only`, `alone` (runs beside no other call), `needs-user`, and `(touches (action . edit) (paths "path"))`: what rules judge, and the arguments that say on what, as `paths`, `commands` or `names` |
| `(register-provider! name provider [models])` | a provider of `(ai)`, or one that `format-provider` of `(ai format)` makes for a server that speaks a known format: `messages-format` is that of Anthropic, `responses-format` that of OpenAI. `models` lists what clients can choose, each `((name . "m") (window . 200000) (efforts low high))`; without it they are those that `(ai)` knows of the provider. `window`, in tokens, says when Chai makes room. A field left out is as `(ai)` has it. An effort is sent only for a model that `(ai)` knows, and `read-models!` tells it of others |
| `(register-account! name sign-in sign-out accounts)` | see [Signing in](#signing-in) |
| `(register-agent! name fields)`, `(define-agent name [field value] …)` | an agent, with the fields of an agent's file, its text as `text`. When the user names it, its `mode` counts before his; when a plugin makes it the default, only if it is no looser |
| `(change-agent! name fields)`, `(change-agent name [field value] …)` | changes an agent, whoever defined it. `#f` takes a field away. Where the user has set a mode, for all agents or for this one, a plugin cannot loosen it: a looser `mode` and rules that allow are left out, whoever names the agent. Rules that the user wrote for the agent stay: a plugin's come before them, and of these the last that matches counts, so a plugin can ask or deny only where he has said nothing. What the user writes in `init.ss`, in his agents' files or in a project that he trusts counts as it is |
| `(register-mode! name fields)` | a mode: `description`, `rules`, `without-tools` |
| `(register-rules! name rules)` | rules that count where the user has none that matches: `(action effect)` or `(action pattern effect)` each, the effect being `allow`, `ask` or `deny` |
| `(register-environment! name procedure)` | what each command runs in, such as a sandbox. The procedure gets the call and a program with its arguments, a list of strings, and gives the list to run instead |
| `(register-setting! name of valid?)` | a setting. `of` lists who can have it: `session`, `agent`, `message`. `valid?` gets a value as it is saved, where a list is a vector, an empty one too |
| `(set-default-settings! settings)` | an alist of settings with their values, for every session. The user's own come before a plugin's |
| `(register-prompt-section! name procedure)` | a part of the prompt. The procedure gets the session, and gives a text or `#f` |
| `(register-hook! point name procedure [seconds])` | see [Hooks](#hooks) |
| `(register-listener! event name procedure [seconds])` | see [Events](#events) |
| `(register-method! name procedure)` | a method for clients. The procedure gets the parameters and gives the result, both JSON, within a minute. Chai's own names are taken |
| `(register-source! name procedure)` | what counts only for the sessions of some folders. The procedure gets a session's folder and gives a list of `registrations`, the nearest first. It is asked at each look-up, so it must be quick. When it raises, sessions there stop |
| `(registrations from folder thunk)` | what `thunk` registers, for a source. `from` says whose it is, and relative paths in its rules begin at `folder` |

## Loading

| | |
|---|---|
| `(load-plugin path [required])` | a file, or a folder by its `plugin.ss`. The brackets are part of the line |
| `(use-plugin address [commit "…"] [required])` | `plugin.ss` of a Git repository |
| `(without-plugin name)` | turns off a plugin that was loaded before. Only in `init.ss` |
| `(load-code path [check])` | runs a file as part of the plugin that calls. `check` gets the path and the bytes of that file, and of each that it loads or includes, before they are run, and raises when they may not be |

## Hooks

A hook gives `#f` to leave things as they are. It has ten seconds, unless `register-hook!` says otherwise. Hooks of one point are asked in the order in which they were registered, and each gets what those before it made of the value.

| Point | Gets | Gives | When it raises, or takes too long |
|---|---|---|---|
| `message` | session, content, origin | the content, or `(deny why)` | the message is not sent |
| `context` | session, sections | sections, `(name . text)` each | the user is told |
| `tools` | session, names of the tools on offer | names | passed over, and logged |
| `request` | session | a text to tell the model; an alist of `tell`, `max-output`, `cache` and `extra`; or `(deny why)`, with which the turn fails | the request fails |
| `call-arguments` | call | the arguments to run it with | the call is denied |
| `call` | call, the verdict so far or `#f` | `(deny why)`, which nothing lifts; `(ask question [details])`; or `allow`, which answers a question of a hook before it in the user's place | the call is denied |
| `answer` | session, the request, the answer with its `origin` | `(deny why)` | the answer is not taken |
| `result` | call, outcome | an outcome | the model is not shown the output |
| `summary` | session, an alist of `why` (`compaction` or `branch`), `words` (what the user wants of it), `earlier` (the summary before) and `items`, oldest first, each with `id`, `kind` and `message` | `((ask SYSTEM TEXT))` for a model, or `((text . SUMMARY))`; for a compaction also `(kept . ID)`, the user's message or the reply from which all stays; or `(deny why)`. The last hook that gives something counts | the user is told, and it is passed over |
| `turn-end` | session | words with which the turn goes on | the same |
| `retry` | session, failure, number of tries | `((wait . MILLISECONDS) (settings …))` | the same |

## Events

A listener gets the session and the body of the record, and what it gives is ignored. Listeners run one after the other, after the thing has happened. What a crash leaves unheard is not told again.

| | |
|---|---|
| Of a session | `session-created` `session-opened` (a client begins to watch it) `session-archived` `session-deleted` `settings-changed` `moved` `forked` |
| Of its turns | `turn-begun` `turn-ended` `call-begun` `call-ended` `work-begun` `work-ended` `subagent-begun` `subagent-ended` |
| Of Chai, with `#f` for the session | `started` `closing` |

## In a call

| | |
|---|---|
| `(call-id call)` `(call-name call)` `(call-session call)` `(call-folder call)` `(call-environment call)` | what it is, and where it runs |
| `(call-arguments call)`, `(call-argument call name)` | all, as an alist; or one, or `#f` |
| `(call-trait call name)` | what its tool says of itself: `(call-trait call 'reads-only)` |
| `(call-work-folder call)` | a folder of its own, until it has its result |
| `(wrapped-command call words)` | the program and arguments to run in place of `words`, once each environment has had its say |
| `(intend! call data [child])` | saves `data`, which is JSON, before the first thing that must not happen twice. `child` is the session that does the work, if one does |
| `(call-lock! call key)` | waits until no other call has the lock `key`, such as a file's path, and keeps it to the end of the call |
| `(call-progress! call text)` | shows more of the output while it runs |
| `(call-cancelled? call)` | whether it is to end. It raises when Chai closes, and the tool must let that through |
| `(call-background! call)` | gives the model a result at once, and goes on as work. Gives the name of the work, or `#f` when it cannot: before `intend!`, for example |
| `(call-in-background? call)` | whether it goes on as work |
| `(ask-user! call question)` | the user's answer. `question` is a string, or a list of fields, each an alist of `name`, `text`, `kind` (`text`, `choice` or `choices`) and `choices`; then the answers are an alist by name. Work in the background cannot ask |
| `(ask-parent! call question)` | the same, of the agent that began this session |
| `(call-tool! call name arguments)` | runs another tool as if the model had called it, with rules and hooks, and gives the outcome |

An outcome is made by `(done content [details])`, `failed`, `not-run` or `unknown`, each called alike. `content` is a string, or a list of texts, images and documents of `(ai)`. `details` is a JSON object for clients. `(ending-turn outcome)` has the turn end with it. `outcome-kind`, `outcome-content`, `outcome-text` and `outcome-details` read one.

A verdict is `allow`, `(allowed-by rule)`, `(deny why)` or `(ask question [details])`. The details are an alist of `action`, `resources` and `patterns`, which are what a yes for the session lets through, `rule`, which asked, and `proposed`, which "always" would write. `verdict-kind`, `verdict-text` and `verdict-details` read one.

## Sessions

| | |
|---|---|
| `(session-id session)` `(session-folder session)` | |
| `(session-named id)` | the session, or `#f` |
| `(session-present? session)` | whether it is there, and not deleted |
| `(session-setting session name)` | a setting as the turn has it; `name` is a symbol |
| `(change-session-settings! session settings)` | |
| `(session-agent session)`, `(session-agents session)` | the definition of its agent, and of all that it could have |
| `(session-mode session)` | the definition of its mode, or `#f` |
| `(session-rules session)` | each source of rules, as `(kind from folder rule …)`; `kind` is `default`, `user`, `source`, `agent`, `session` or `message` |
| `(session-answers session)` | what the user allowed for as long as it lasts |
| `(session-status session)` | its state, as clients get it |
| `(session-records session [limit])` | the records of its branch, or the last of them |
| `(session-last-reply session)` | the text, or `#f` |
| `(session-parent session)`, `(session-children session)` | the session whose call began it, or `#f`; and those that its calls began |
| `(start-session! folder [settings id])` | makes one. With an id that there is, it gives that session |
| `(create-child-session! call [settings name])` | makes one that works for `call`, or finds it when the call is run again. A call that makes several names each |
| `(child-session call [name])` | the same session, there or not |
| `(send-message! session content [options])` | see below |
| `(cancel-session! session)` | ends its turn, and takes back what waits |
| `(wait-for-session session)` | waits until it has nothing to do. Two values: `done`, `cancelled`, `failed`, `refused`, `cut` or `limit`; and why, or `#f` |

The options of `send-message!` are an alist:

| | |
|---|---|
| `mode` | `follow-up`, a turn of its own, or `steer`, which joins the one that goes on. Left out, it is `follow-up` |
| `request` | an id. A message with the same one is sent once |
| `label` | a text for clients |
| `settings` | for the turn that it begins |
| `waits` | `#t`: it starts no turn, and goes with the next |
| `origin` | `schedule`, or `((kind . session) (name . ID))`. Left out, it is the plugin |

## Work

| | |
|---|---|
| `(start-work! session tool arguments [options])` | has a tool work though no model called it, and gives the name of the work |
| `(session-works session)` | what goes on, each with `work`, `tool`, `call`; `session` when one does it; `origin` and `end` when no call began it |
| `(work-output session work [from])` | three values: the text from the place `from` on, where it begins, and whether the work goes on |
| `(message-work! session work text [request])` | sends a message to an agent at work |
| `(stop-work! session [work])` | ends it, or all |
| `(wait-for-work call work [milliseconds])` | waits for the work, or with `#f` for the first that ends. Two values: `ended`, `asks`, `message` (the user said something), `time` or `none`; and the name of the work, or `#f` |

The options of `start-work!` are an alist of `end`, `request` and `origin`. `end` is `starts-turn`, `joins-next` or `shown`, as [Writing plugins](plugins.md#work-that-no-model-called) says. With one `request` the work is begun once. `origin` is `user`, which no hook and no rule judges, `schedule`, or a session as above.

## Data

| | |
|---|---|
| `(save-branch-data! session name value)`, `(branch-data session name)` | goes with the conversation: after a move it is as it was there |
| `(save-session-data! session name value)`, `(session-data session name)` | of the session |
| `(save-shared-data! name value)`, `(shared-data name)` | of all sessions |

Values are JSON. Reading gives `#f` for what there is not.

## Secrets

| | |
|---|---|
| `(save-secret! name value)` | keeps `value`, which is JSON, in a file that only the user can read, and which is not in the database. Once this returns it is on the disk; until then what was there stays whole. The name belongs to all plugins, so begin it with your own, as in `"example/work"` |
| `(secret name)` | the value, or `#f` |
| `(forget-secret! name)` | |

Chai puts a secret in no log, export or environment of a command. An agent that may read any file can read these too.

## Signing in

[An example](plugins.md#signing-in) shows both ways. Of what `register-account!` gets, `accounts` gives a list, for each account its name or an alist of `name`, `description` and `problem`, all texts. `sign-out` gets such a name. `sign-in` gets a sign-in, waits up to 15 minutes for its user, and gives the account's name, or `#f` where there is only one.

| | |
|---|---|
| `(sign-in-account s)` | the name that the user gave the account, or `#f` |
| `(sign-in-show! s address [code])` | has the client show an `https` address. With `code`, a text, the user types that there. Without, he can paste what he gets there |
| `(sign-in-page! s address)` | answers at an address of this machine, such as `http://127.0.0.1/callback`, and gives it with a free port. `http://localhost:1455/callback` asks for that port, and raises when another program has it. At `localhost` it answers on `127.0.0.1` and, where there is one, on `::1` |
| `(sign-in-answer s)` | waits for what comes back to the page or is pasted, and gives its fields, an alist of texts, with `code` among them. It raises when the vendor says that the user refused |
| `(sign-in-pause! s milliseconds)` | waits, and raises once nobody wants the sign-in any more |
| `(sign-in-state s)` | a random text to send as `state`. Chai takes nothing back to the page, and no pasted address, that does not have it |
| `(sign-in-verifier s)`, `(sign-in-challenge s)` | the `code_verifier`, and the `code_challenge` of the method `S256` |

## The user, models and clients

| | |
|---|---|
| `(show-notice! session text [level])` | shows the user a text that the model does not get. `level` is `info`, `warning` or `error` |
| `(ask! session question [options])` | asks the user outside a call, and gives the question's id at once. `question` is a verdict of `ask`, or what `ask-user!` takes. Options: `kind`, for clients; `holds`, so that no model is asked before the answer; `request`, so that it is asked once |
| `(answer-to session id)` | the answer to that, or `#f` |
| `(answer-approval! session id value)` | answers with `allow` or `deny` what waits for the user's yes. Whether a project is trusted cannot be allowed by it |
| `(ask-model session purpose system messages [settings])` | asks a model outside the conversation, and gives the reply of `(ai)`. The session shows what it cost, with `purpose`, a text |
| `(tell-clients! name value)` | an event of the plugin's own for every client |
| `(keep-running!)` | keeps Chai from ending when it has nothing to do, until the procedure that it gives is called |

## Other

| | |
|---|---|
| `(json-ref value name …)` | what is there, by names one within the other, or `#f`. `null` reads as `#f` |
| `(matches? pattern text)` | whether they are the same, where a `*` in the pattern stands for any text |
| `(plain-path path)` | the path without `.`, `..` and doubled slashes, and without following links |
| `(condition-text condition)` | an error for a user to read |
| `(boot-id)` | a text that is another after the machine restarts |
