# forty

<img src="doc/forty.png" alt="Forty, a punch card with a face" width="240" align="right">

Forty is the assistant of the lazy-fortran apps: a punch card, as Fortran
programs once were, with a face. It lives in the corner of an app's window
(fortoffice today) and does what you ask with that app's tools on a local
model, looking at the pages it changes.

`forty` is also the command that agents and scripts use to work on the
apps' documents, whatever the app:

    forty [FILE...]                     Forty's window, for these files
    forty apps                          the installed apps and their file types
    forty read   FILE [JSON]            read a document
    forty find   FILE '{"query":"..."}' find text in it
    forty edit   FILE '{"edits":[...]}' change it (a file open in an app's window
                                        changes there, as one undo step)
    forty render FILE '{"pages":"1"}'   look at pages as images
    forty export FILE '{"out":"..."}'   export it (PDF)
    forty mcp                           the same five tools as one MCP server
    forty ask "REQUEST" [FILE...]       Forty does it on a local model

The file's type chooses the app. An app joins by answering
`APP tool --list` (its file types and the tool it has for each verb) and
running `APP tool NAME ARGS-FILE`. `FORTY_APPS` names the apps to ask
(colon-separated), else the known ones on the PATH. `forty ask` uses an
OpenAI-compatible endpoint: `FORTY_ENDPOINT` (default
`http://127.0.0.1:8080/v1`), `FORTY_MODEL`, `FORTY_KEY`, and `FORTY_EFFORT`,
the reasoning effort (default `high`; empty for the server's own).

As a library, forty gives an app the character (`forty_face`) and its
model client with the tool loop (`forty_brain`); the app adds its prompt,
its hints and its tools.

Build with fpm: `fpm build`, `fpm test`, `fpm install`.
