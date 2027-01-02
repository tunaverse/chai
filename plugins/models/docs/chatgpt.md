# Your ChatGPT plan

The `chatgpt` plugin asks OpenAI's models with your ChatGPT plan instead of an API key, by [Sign in with ChatGPT](https://developers.openai.com/siwc/token-sharing-open-source), OpenAI's login for programs that run on your computer. Chai registers under its own name. Your plan's limits apply, and [OpenAI's terms](https://openai.com/policies/sign-in-with-chatgpt-terms/).

## Signing in

Sign in from a client that offers it, or in a terminal:

```
chai login chatgpt
```

It prints an address and, where there is a desktop, opens it, through a page in Chai's data folder that only you can read. Sign in there and allow Chai to use your plan. On the same computer the browser comes back by itself. When the browser is on another computer, it ends at a page that does not load, whose address starts with `http://127.0.0.1:`; copy that whole address, paste it where `chai login` waits and press return.

It then lists the plan's models. Choose one for every session in `init.ss`, with `(options:set! models:model "chatgpt/gpt-6.2-sol")`, or for one session with `:model chatgpt/gpt-6.2-sol`.

`chai logout chatgpt` ends the sign-in and forgets its tokens. Signing in again asks OpenAI for the account that was signed in to before. How much of the plan is used, and how much of it Chai may use, is in [ChatGPT's settings](https://chatgpt.com/settings/usage).

## Several accounts

Each account has a name; the one above is `default`.

```
chai login chatgpt work
```

`chatgpt/MODEL@work` asks with that account, as in `:model chatgpt/gpt-6.2-sol@work`, and can be chosen in the middle of a session. `chatgpt/MODEL` takes the account of the option `chatgpt:account`, or, when you never signed in to one of that name and only ever to one, that one:

```scheme
(import (chatgpt))
(options:set! chatgpt:account "work")
```

A session is saved with its account, when you choose the model or else at its first request, and stays with it until you choose another: signing in or out moves no session. When another person is later signed in to under that name, the session asks nobody until you choose `chatgpt/MODEL@work` again. At a limit the turn ends and says which account it was, and when it can be asked again if OpenAI tells; Chai never changes the account by itself. What one account's replies signed is not sent with another account's requests.

`chai logout chatgpt work` signs out of one.

## What is kept

The folder `chatgpt/` of [Chai's data](records.md#other-files) holds one file for each account, which only you can read, with its tokens, its email address and the ID token, which tells OpenAI which account to offer at the next sign-in and is forgotten at a sign-out. No token is saved in a record or a log, or put in the environment of a command. An agent with a shell runs as you, and can read what you can.

When a sign-in has ended for good, such as after 30 days without use or when you disconnect Chai in ChatGPT's settings, the turn fails, and a client can offer to sign in again; it says the command for a terminal too. The account keeps its registration with OpenAI for that; removing its file forgets it, and the next `chai login` registers anew.
