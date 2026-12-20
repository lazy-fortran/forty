# forty

<img src="doc/forty.png" alt="Forty, a punch card with a face" width="240" align="right">

Forty is the assistant of the lazy-fortran apps: a punch card, as Fortran
programs once were, with a face. It lives in the corner of an app's window
(fortoffice today) and does what you ask with that app's tools, looking at the
pages it changes.

`forty` is also **one command line and one MCP server for the documents of
every app**: AI agents and scripts read, find, edit, render and export
documents with it, whatever the app, see which documents are open and present
a deck live.

## MCP for AI agents

```sh
forty mcp                           # read, find, edit, render, export, present, open over MCP (stdio)
```

Register it with any MCP client, for example

```json
{ "mcpServers": { "forty": { "command": "forty", "args": ["mcp"] } } }
```

An edit to a file open in an app's window happens in that window, as one undo
step, also while it shows the file as a slide show; `open` lists those files
and `present` starts, steps, moves and ends the show.

## Command line

```sh
forty read   FILE [JSON]            # read a document
forty find   FILE '{"query":"..."}' # find text in it
forty edit   FILE '{"edits":[...]}' # change it
forty render FILE '{"pages":"1"}'   # look at pages as images
forty export FILE '{"out":"..."}'   # export it (PDF)
forty present FILE '{"action":"next"}' # drive its slide show in its window
forty open                          # the documents open in the apps' windows
forty ask "REQUEST" [FILE...]       # Forty does it on a model
forty apps                          # the installed apps and their file types
forty [FILE...]                     # Forty's window, for these files
```

The file's type chooses the app. An app joins by answering `APP tool --list`
(its file types and the tool it has for each verb) and running
`APP tool NAME ARGS-FILE`. `FORTY_APPS` names the apps to ask
(colon-separated), else the known ones on the PATH.

`forty ask` uses an OpenAI-compatible endpoint: `FORTY_ENDPOINT` (default
`http://127.0.0.1:8080/v1`, a local model), `FORTY_MODEL`, `FORTY_KEY`, and
`FORTY_EFFORT`, the reasoning effort (default `high`; empty for the server's
own). With a remote endpoint, the documents' text goes to that service.

## In an app

As a library, forty gives an app the character (`forty_face`) and its model
client with the tool loop (`forty_brain`). The app adds its prompt, its hints
and its tools.

## Build

```sh
fpm build
fpm test
fpm install
```

forty is MIT licensed ([LICENSE](LICENSE)).
