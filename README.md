# friend

A Haskell terminal chat client for OVMS and other OpenAI-compatible servers.

```sh
make
./dist/friend
```

`make` builds directly against GHC's installed package database. The build uses
`aeson`, `async`, `bytestring`, `directory`, `filepath`, `haskeline`, `network`,
`network-uri`, `optparse-applicative`, `process`, `text`, and `time`. These
packages were already installed on the Gentoo development machine. The app needs
system `curl` at runtime. Use `make format` to apply Applejack's
`stylish-haskell` configuration.

The default server is `http://127.0.0.1:8000/v3`. Use `--base-url` or
`OVMS_URL` to change it. Friend selects the first model from `/models`, unless
you set `--model` or `CHAT_MODEL`. Set `OPENAI_API_KEY` for servers that require
authentication. The default ` /no_think` suffix is for Qwen3 and can be cleared
with `--no-think-suffix ''`.

```sh
./dist/friend --base-url http://127.0.0.1:11434/v1 --no-think-suffix ''
```

Type at `mi>` and read responses at `friend>`. See `/help` for commands and
`--help` for startup flags. Ctrl-C cancels a running turn and keeps any reply
already displayed. Friend saves the latest conversation as `last.json` under
`$XDG_DATA_HOME/friend` (normally `~/.local/share/friend`). Use `/load` to restore
it, or `/save FILE` and `/load FILE` to manage named chats.

Web tools and an estimated prompt budget of 8129 tokens are enabled by default.
If a lookup fails, the model receives the failure and can answer from the
available context. Public web lookups use bounded requests and validate each
redirect. Use `--no-web` or `/web off` to disable lookups and `--ctx N` to
change the initial budget.
