# Chai

Chai runs agents in the background: conversations with a language model that uses tools on your machine, saved as they go. It has no window or prompt of its own. Programs talk with it over a socket, in JSON-RPC, one message on a line.

Chai is young. Its data, its protocol and its settings can change without a way to bring old ones along.

It runs on Linux and macOS.

## Building

You need a C compiler, CMake, pkg-config, the headers of OpenSSL 3, zlib, Brotli, Zstandard and ncurses, and [Chez Scheme](https://github.com/cisco/ChezScheme) 10.4.1 with threads, installed with its `make install`, as `scheme`.

```sh
mkdir chai-source && cd chai-source
git clone https://github.com/tunaverse/chai
for library in ai digest host json libcurl net process sqlite test; do
  git clone --recurse-submodules https://github.com/jaybonthius/chez-$library
done
make -C chai deps program
```

This makes `chai/build/bin/chai`, one file that you can put anywhere. `make -C chai test cases` runs the tests, which need Python 3.

## Settings

Chai reads `~/.config/chai/init.ss`, which is Scheme. The smallest names a provider, `anthropic` or `openai`, and a model:

```scheme
(set-default-settings! '((provider . "anthropic") (model . "claude-haiku-5-5") (mode . "ask")))
```

The mode `ask` asks before each change and each command. Without it an agent runs what it likes, as you.

The key comes from the variable `ANTHROPIC_API_KEY` or `OPENAI_API_KEY`, as it is when Chai starts.

## Plugins

Chai's tools, rules, agents, skills and summaries are plugins, in [plugins](plugins), and yours are made the same way: [Writing plugins](docs/plugins.md).

## Commands

| Command | What it does |
|---|---|
| `chai start` | starts Chai, unless it runs, and prints its socket |
| `chai stop` | lets replies finish, then stops; `--now` cuts them |
| `chai restart` | stops and starts it, which reads `init.ss` again; `--now` too |
| `chai list` | the sessions, the last active first |
| `chai export SESSION` | a session's records, one JSON object on a line |
| `chai import FILE` | makes a session of what `export` wrote, and prints its id |
| `chai accounts` | what your plugins can sign in to, and the accounts that are signed in |
| `chai sign-in NAME [ACCOUNT]` | shows the address to open in a browser, and waits until you have signed in there; `ACCOUNT` is your own name for it, where a plugin takes several |
| `chai sign-out NAME [ACCOUNT]` | forgets a login |
| `chai update` | fetches what is new of the plugins that `init.ss` takes from Git without naming a commit, and keeps the old one of any that does not load |
| `chai version` | its version |

`accounts`, `sign-in` and `sign-out` count the plugins of a trusted project when you run them in its folder.

Sessions are in `~/.local/share/chai`. Chai ends by itself after ten minutes with nothing to do.
