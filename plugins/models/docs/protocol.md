# The protocol

Programs talk with Chai over a Unix socket, `$XDG_DATA_HOME/chai/socket`, by default `~/.local/share/chai/socket`, which only its user can open. The terminal client `chai` is one of them, and an editor may be another.

## Starting

A client runs `chai start` when it cannot connect. It starts Chai in the background unless it runs, and returns once it answers: with status 0 and nothing printed, or with status 1 and why on standard error. Any number of clients may run it at one time. A client gives `chai start` the flag `--config=FILE` only when its user chose another configuration.

## Messages

Each message, either way, is one JSON object on one line of UTF-8, ended by a newline. A line that is not a JSON object ends the connection.

A request has `do`, `number` and what `do` needs. Its answer is `{"answer": NUMBER, ...}`, with the number sent, or `{"answer": NUMBER, "error": TEXT}`. The requests of one connection are answered in their order. Records, pieces of replies and notices can come between a request and its answer.

`id` is the client's own name for what it asks. The same `id` sent again for the same session does nothing more and is answered as it was, so a client that lost its connection before the answer sends it again. Every other `id` of a session must be new. A record's `key` is the `id` after `client:`.

`session` is a session's name: 1 to 200 bytes of UTF-8 without `/`, spaces or control characters, and not `.` or `..`.

| `do` | Fields | Answer, and what happens |
|---|---|---|
| `hello` | | Nothing more. It is answered by way of the thread that serves every session, so that only a Chai that works answers |
| `list` | | `sessions`: the last active first, each `{"session", "parent": name or null, "busy": true or false, "asks": how many questions wait, "about": {...}}` |
| `create` | `session`, `about` | Makes the session, unless it is there. `about` has `folder`, an absolute path where its commands run, and may have `title` and `tools`, the names of the tools it gets |
| `name` | `session`, `id`, `title` | Gives the session that name, in `list` too |
| `watch` | `session`, `after` (a record's number, 0 when left out) | Sends the records of the session after `after`, and from then on each new one and the pieces of replies, until the connection ends. Watching it again starts over from `after`. Several sessions can be watched at one time |
| `send` | `session`, `id`, `text`, [`images`], [`when`] | A message of the user's. It goes into the session's inbox. See [Messages that wait](#messages-that-wait) |
| `take-back` | `session`, `id`, `message`: the `id` of a `send` | Takes that message out of the inbox. `text` and `images` of it, or `taken`: true when a turn has it already |
| `send-on` | `session`, `id`, [`message`] | Sends on what waits since a stop: that message, or all |
| `stop` | `session`, `id`, `turn`: the turn to end, as in the `asked` record or `state`, or null between turns | `stopped`: false when that turn has passed. `waiting`: the `id` of each message that now waits |
| `state` | `session` | See below |
| `commands` | `session`, or `folder`, an absolute path | `commands`: what the user can call there by `/NAME`. See [Skills and prompts](#skills-and-prompts) |
| `tree` | `session` | `nodes`: pairs of the number of each record that has a place in the conversation and that of the one before it, or null, oldest first |
| `set` | `session`, `id`, [`model`], [`effort`] | Chooses the session's model or effort, from its next request on; `""` takes a choice back. A model is `PROVIDER/ID`, as `models` lists them; `chatgpt/ID@ACCOUNT` also chooses [the ChatGPT account](chatgpt.md) |
| `move` | `session`, `id`, `from`: the `end` of the state that the client saw, `to`: a record's number, [`summary`], [`instructions`] | Goes back, or to another branch. `place`: the number gone to. When `to` is a message, that is before it, and `messages` has the texts that the user sent with it, for him to change, and `images` the pictures of each. Refused while the session works, or when it has gone on since `from`. See [Moves with a summary](#moves-with-a-summary) |
| `label` | `session`, `id`, `on`: a record's number, `text` (none takes the name away) | |
| `fork` | `session`, `at`: a record's number, `new` | Copies the session up to there into `new`, unless that is there. `messages` and `images`, as for `move` |
| `make-room` | `session`, `id`, `words` (what the summary is to keep) | Summarises the session as soon as nothing goes on |
| `answer` | `session`, `question`: the number of its `question` record, `text` | The first answer counts; a later one, and one after its call has ended, is an error |
| `stop-call` | `session`, `call` | Stops one call, also one in the background. `found`: whether it went on |
| `output` | `session`, `call`, `from` (a byte, 0 when left out) | What the call has written so far, from there on: `text`, at most 64 KB, `from`, `to`, where to ask next, and `done`: whether there will be no more. A client that shows a command asks again while `done` is false |
| `free` | | Ends what has held every session up for a second. `was`: the plugin it was in, or null when nothing held them. A session whose own loop is ended goes on in a new one |
| `restart` | `now` (true or false) | Restarts Chai in the same process, which reads the configuration again. Without `now` it waits for the replies that come in, a minute at most. The connection ends |

The answer to `state` has:

| Name | Holds |
|---|---|
| `n` | the number of the last record |
| `end` | that of the record the conversation ends at |
| `turn` | the turn that goes on, or null |
| `step` | what comes next: `rest`, `ask`, `run`, `stop`, `make-room` or `end` |
| `spent` | tokens, on all branches |
| `cost` | dollars, on all branches, of the replies whose price is known |
| `model`, `effort` | what the session asks with, or null |
| `tokens` | as the vendor counted them up to the last reply, or null |
| `inbox` | the numbers of the messages that the model has not been shown |
| `waiting` | those messages: `{"id": the `send`'s or null, "n", "from", "text", "images", "after", "held"}`. `held`: it waits until it is sent on or taken back |
| `moving` | `{"to"}` while a move waits for its summary, or null |
| `pictures` | whether the session's model is shown pictures, or null when that is not known |
| `background` | the calls that go on in the background |
| `labels` | `{"on", "text"}` of each label |
| `questions` | `{"n", "call", "text", "choices"}` of each question that waits for the user. `choices` are answers to pick from, and may be none; the user may always write his own |

The answer to `models` has `models`: for each, `model`, `window`, `max-output`, `efforts`, `prices`, and `images`: whether it takes pictures. A model that takes none is told that there was one.

## Skills and prompts

A `send` whose `text` is `/skill:NAME`, alone or followed by a space or a new line and more, calls that skill, and one that is `/NAME` in the same way calls the prompt `NAME`. The message's record keeps `text` as it was sent, which is what a client shows, and has `expanded`, what the model is shown in its place. With neither of that name the model is shown `text`.

The answer to `commands` has `commands`: the skills and then the prompts, the nearest of each first. For each: `name`, which follows the `/`; `kind`, `skill` or `prompt`; `description`; `path`, the file it comes from; and for a prompt that says what words it takes, `hint`.

## Pictures

`images` is a list of `{"type", "data"}`: `image/png`, `image/jpeg`, `image/gif` or `image/webp`, and the bytes in base64. Chai refuses one that is not what its type says or is larger than every vendor takes. The message's record names each by its content, `{"type", "file"}`, a file in the folder `pictures` beside the socket.

## Messages that wait

A session that works takes a message with `when` `"now"`, the default, into the turn that goes on, with the next request to the model. One with `"after"` waits until that turn has ended and then begins a turn of its own, one message for each turn. A session at rest begins a turn at once.

A stop leaves what waits where it is: those messages are `held` until a `send-on` sends them or a `take-back` takes them. What is sent after the stop is not held.

## Moves with a summary

A `move` with `summary` true, or with `instructions` for it, is not done at once when something is left behind: the answer has `summarising`: true, the session is at work, and a `move-asked` record is saved. Then comes a `moved` record with the `summary`, which the model is shown where the conversation goes on, or a `move-failed` record with `why`, and the session stays where it was: after a `stop` (with `turn` null), when the summary could not be made, or when Chai ended meanwhile. What is sent while the summary is made is for the new place and begins a turn there; when the move fails it is held instead.

A record of a watched session, as it is saved, with `session` added. A vendor's `vendor-data` is left out. A picture's file is in the folder `pictures` beside the socket. [The records](records.md) has each type and its `body`:

```json
{"session": "main", "n": 3, "type": "asked", "key": null, "time": 1767225600000, "body": {"takes": [2], "turn": 3}}
```

A piece of the reply to the request `asked` of a watched session. `at` is how many pieces came before it; a piece with `at` 0 starts the text anew, as after a restart. The `reply` or `failed` record with the same `asked` has the whole text:

```json
{"session": "main", "asked": 3, "at": 0, "live": "Hello "}
```

A notice, to every client, watching or not: what a plugin did wrong, that one holds every session up, that what is done cannot be saved, that the network is away and a request is tried again (for some ten minutes, which a `stop` ends), or that a session asks the user something.

A notice about one session has `session`, and one that tells of a question `asks`, the number of its `question` record, so that a client need not read its text:

```json
{"notice": "main asks: May the agent push with force?", "session": "main", "asks": 12}
```

## After a lost connection

Chai may restart or be killed at any time. A client connects again, sends `watch` with `after` set to the last record it has, and then has every record once. What it asked without an answer it asks again, with the same `id`. A client learns what waits from `state`.
