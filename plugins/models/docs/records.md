# The records

Chai saves everything in one SQLite database, `sessions.db` in `$XDG_DATA_HOME/chai`, by default `~/.local/share/chai`. A session is its list of records; what it is doing is worked out from them alone. A record is saved before anything is done or shown because of it.

## The form

The database has the application id `0x43686169` and, as `user_version`, the number of its form. This is form 1. It is frozen. What may still be added to it is a field that a record may be without and that a Chai which does not know it can pass over, and new keys in the `data` of a `note`, of a result and of a message: a Chai reads a record with a field that it does not know, and leaves the field where it is. Anything else, such as a new type of record, a field that must be there or another meaning of one, takes another number. A plugin adds records of its own as `note`.

Chai refuses a database that another program made, one in a newer form, one that SQLite cannot read and one that fails SQLite's `quick_check`. It says which and why, writes nothing, leaves the reason in the file `refused` and ends; the service does not start it again until you do. A record that does not have the shape of its type, or cannot follow those before it, closes its session alone: Chai says which record it is, leaves the session as it is, and goes on with the others.

```sql
CREATE TABLE record(session TEXT NOT NULL, n INTEGER NOT NULL, type TEXT NOT NULL, key TEXT, time INTEGER NOT NULL,
  copied INTEGER, body TEXT NOT NULL, PRIMARY KEY(session, n)) STRICT, WITHOUT ROWID;
CREATE UNIQUE INDEX record_key ON record(session, key) WHERE key IS NOT NULL;
CREATE TABLE session(id TEXT PRIMARY KEY, parent TEXT, busy INTEGER NOT NULL, expected INTEGER NOT NULL, asks INTEGER NOT NULL,
  active INTEGER NOT NULL, title TEXT) STRICT;
```

`n` counts from 1 in each session; `key` is the name under which a record is saved once: a client's `id` after `client:`, Chai's own after `chai:`, a plugin's after its name; `time` is when it happened, in milliseconds since 1970; `copied`, of a record that a copy of a session took over, is when it was copied; `body` is a JSON object. The table `session` is an index of the records, so that the sessions can be listed without reading them.

## The types

A field in brackets may be left out. A number is a whole number, 0 or more. A call is named by the number of its reply and its place in it, such as `4.1`.

| `type` | `body` | Says that |
|---|---|---|
| `created` | `folder`, [`title`], [`parent`], [`depth`], [`call`], [`tools`], [`copy-of`], [`model`], [`effort`] | the session was made. It is the first record. A subagent has `parent`, `depth` and the `call` that began it |
| `message` | `from`, `text`, [`call`], [`images`], [`after`], [`outcome`], [`data`], [`expanded`] | something came into the inbox: from `user`, `the parent`, an agent or a command in the background, whose `call` it tells of. `expanded`: what the model is shown in place of a `text` of the user's, such as the skill that he called. `after`: it waits for the turn that goes on to end. `outcome`, `data` and `images` are those of the command or agent that ended, as for `ended` |
| `taken-back` | `message` | the user took the message of that record out of the inbox |
| `sent-on` | `messages` | what had waited since a stop is sent on |
| `asked` | `takes`, `turn` | a request to the model was made, which takes the messages with these numbers out of the inbox. `turn` is the number of the request that began the turn |
| `reply` | `asked`, `parts`, `stop`, `vendor`, `model`, and what else is known of the reply, below | the model answered request `asked` |
| `failed` | `asked`, `why`, `kind`, [`too-long`], [`retry-at`], [`sign-in`], and what is known of the reply that broke off | the request had no whole reply. `kind` is `stopped`, `error`, or the vendor's kind of failure, such as `rate-limit`. `sign-in`, `{"vendor", "account"}`, names the account that is to be signed in to before the request can be made |
| `tried` | [`asked`], `why`, `kind`, and what is known of the reply | a try was given up for another. Without `asked` it was a request for a summary |
| `told` | `system`, `tools` | from here on the model is told this beside the conversation: `system`, the parts of the system prompt, context files among them, and `tools`, each the name of a file of `told/` |
| `started` | `call` | a tool is about to run |
| `ended` | `call`, `outcome`, `text`, [`images`], [`data`] | a call has its result. `outcome` is `done`, `failed`, `refused`, `not run`, `unknown` (it may have run), `stopped` or `background`. `images` are `{"type", "file"}`, files of `pictures/`. `data` is what the tool gives beside its text, such as `{"exit-status": 1}` |
| `stop` | | the user or a parent ended the turn |
| `turn-ended` | `why`, `waits` | the turn is over; `why` is `done` when the model said all. `waits`: commands or agents still work, whose news begins another turn |
| `restarted` | | Chai started again while this went on. After several in a row the session is left alone |
| `question` | `call`, `text`, [`choices`] | a call asks the user |
| `answer` | `question`, `text` | he answered the question of that record |
| `label` | `on`, [`text`] | a record was named, or lost its name |
| `room-wanted` | [`words`] | the user asked for a summary; without `words`, none could be made |
| `summary` | `text`, [`from`], `tokens`, and what else is known of the reply that wrote it | from here on the model is shown `text` in place of what came before the record `from`, or of all |
| `setting` | [`model`], [`effort`], [`title`] | the user chose the session's model or effort, or named it; `""` takes a choice back |
| `move-asked` | `to`, `from`, [`instructions`] | the user asked for a move with a summary of the branch left |
| `move-failed` | `to`, `why` | that move did not happen |
| `moved` | `to`, `from`, [`told`], [`summary`] and what is known of the reply that wrote it | the conversation goes on from record `to`, not from `from`; `told` is what the model is told of it, `summary` of the branch left |
| `forked` | `at`, `told` | this session was copied from another at record `at` |
| `note` | `plugin`, `data` | a record of a plugin's own, with any JSON value. A Chai without the plugin keeps it and passes over it |

What is known of a reply is what chez-ai gives, as far as the vendor tells it:

| Name | Holds |
|---|---|
| `format`, `vendor`, `account`, `model`, `served-model` | where it came from; `served-model` is the model that the vendor says answered |
| `parts` | its text, reasoning and calls in the order they came, each `{"type", ...}`. What a vendor signed is in the part's `vendor-data`, unchanged |
| `stop`, `vendor-stop` | why it ended; `stop` is `end`, `tool-calls`, `length`, `refusal`, `cancelled` or `failed` |
| `usage` | tokens as the vendor splits them: `uncached`, `cache-read`, `cache-write`, `output`, `reasoning` |
| `tokens` | all of them |
| `cost`, `price` | dollars; and what a million tokens of each kind cost then |
| `effort` | how hard the model was asked to think, when it was |
| `id`, `failure`, `vendor-data` | the vendor's name of the reply, what broke it, and what it wants back |

A reply that was stopped or broke off has the parts that had come, so that what the user saw is kept.

The conversation is a tree. The records of the types `created`, `asked`, `reply`, `failed`, `started`, `ended`, `turn-ended`, `summary`, `note`, `moved` and `forked` have a place in it: each follows the one before it of these, but `moved` follows the record that its `to` names.

## Other files

| Name in `$XDG_DATA_HOME/chai` | Holds |
|---|---|
| `socket` | [the protocol](protocol.md) |
| `log` | what a Chai that was started in the background said |
| `chatgpt/` | each sign-in to ChatGPT, in a file that only the user can read, and the models of its plan; `host`, the name of this computer to OpenAI |
| `calls/` | each command of `bash`, with its output and end, so that it goes on without Chai, and what `fetch` took from the network. Output, and what was fetched, is removed after 30 days (`bash:days-output-kept`); the records keep what the model was shown |
| `pictures/` | the pictures that records name, each named by its content |
| `told/` | the system prompts, context files and tools that `told` records name, each named by its content |
| `temporaries/` | the temporary files of changes under way, so that one that Chai ended in is removed at the next start |
| `lock`, `start-lock` | that one Chai runs, and that one client starts it |
| `in-advice/` | the plugin that a call is in, so that one that ends Chai can be named |
| `ended-orderly` | that the last end was asked for |
| `unanswered` | how many looks of the service in a row got no answer |
| `refused`, `refused-told` | why Chai will not start, before and after the service has said so |
